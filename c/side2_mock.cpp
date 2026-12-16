// libgenerix_side2_mock.so: a deterministic stand-in for side2d, for tests.
//
// It listens on a caller-supplied Unix socket and speaks the real binary wire
// format through side2's own shared/protocol.cpp. Tests drive it through the
// gx_mock_* calls below. It answers the read-only requests the companion may
// send, including observer terminal attach and scrollback reads, plus the ones
// a user action may cause (PromptAnswer, BufferResolveHunk, TerminalPaste,
// BufferOpen, TerminalKeyEvent, TerminalInputBytes, TerminalResize, and the
// workspace edits SpaceCreate, SpaceUpdate, SpaceSelect, TabCreate, TabUpdate,
// TabClose, TabSelect, TerminalCreate and TerminalRename), and counts everything else as
// unexpected. Buffers, proposals, edits and the workspace follow side2d's
// store semantics, its validation and keep-spec merging included; terminals
// are a small VT screen with scrollback that echoes input like a shell at its
// prompt.
#include "shared/protocol.hpp"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <cstring>
#include <map>
#include <mutex>
#include <optional>
#include <poll.h>
#include <pthread.h>
#include <set>
#include <signal.h>
#include <sstream>
#include <string>
#include <sys/eventfd.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>
#include <vector>

#define GX_API extern "C" __attribute__((visibility("default")))

namespace {
using namespace side2;

// --- Terminals ---------------------------------------------------------------
// A small screen model: enough VT to produce the frames side2d would. It
// understands printable UTF-8, CR, LF, BS, TAB, SGR colours and attributes,
// cursor addressing (CSI H, A-D), erase (CSI K, CSI 2 J), the cursor shape
// (CSI n SP q) and its visibility (CSI ? 25 h/l). Lines that scroll off the top
// become scrollback.
struct MockTerm {
  uint64_t sid{};
  uint16_t cols{}, rows{};
  std::vector<std::vector<Cell>> screen, history;
  uint16_t cx{}, cy{};
  bool visible{true};
  uint8_t style{1}; // Ghostty: 0 bar, 1 block, 2 underline
  Cell pen;
  Cursor sent{};
  uint64_t generation{1};
  std::set<uint16_t> touched;
  bool full{};
  uint64_t script{};

  void size(uint16_t c, uint16_t r) {
    cols = c;
    rows = r;
    screen.resize(r);
    for (auto &row : screen)
      row.resize(c);
    cx = std::min<uint16_t>(cx, c - 1);
    cy = std::min<uint16_t>(cy, r - 1);
    full = true;
  }
  void line_feed() {
    if (cy + 1 < rows) {
      cy++;
      return;
    }
    history.push_back(std::move(screen.front()));
    screen.erase(screen.begin());
    screen.emplace_back(cols);
    for (uint16_t y = 0; y < rows; y++)
      touched.insert(y);
  }
  void put(uint32_t cp) {
    bool wide = (cp >= 0x1100 && cp <= 0x115F) || (cp >= 0x2E80 && cp <= 0xA4CF) ||
                (cp >= 0xAC00 && cp <= 0xD7A3) || (cp >= 0xFF00 && cp <= 0xFF60) ||
                (cp >= 0x1F300 && cp <= 0x1FAFF);
    if (cp >= 0x300 && cp <= 0x36F) { // a combining mark joins the cell before
      if (cx > 0)
        screen[cy][cx - 1].grapheme.push_back(cp);
      touched.insert(cy);
      return;
    }
    if (cx + (wide ? 2 : 1) > cols) {
      cx = 0;
      line_feed();
    }
    Cell cell = pen;
    cell.grapheme = {cp};
    cell.wide = wide ? 1 : 0;
    screen[cy][cx++] = cell;
    if (wide) {
      Cell spacer = pen;
      spacer.wide = 2;
      screen[cy][cx++] = spacer;
    }
    touched.insert(cy);
  }
  void sgr(const std::vector<int> &ps) {
    for (size_t i = 0; i < ps.size(); i++) {
      int n = ps[i];
      auto extended = [&](Color &out) {
        if (i + 2 < ps.size() && ps[i + 1] == 5) {
          out = {ColorTag::Palette, uint8_t(ps[i + 2])};
          i += 2;
        } else if (i + 4 < ps.size() && ps[i + 1] == 2) {
          out = {ColorTag::RGB, 0, uint8_t(ps[i + 2]), uint8_t(ps[i + 3]),
                 uint8_t(ps[i + 4])};
          i += 4;
        }
      };
      if (n == 0)
        pen = Cell{};
      else if (n == 1)
        pen.attrs |= Bold;
      else if (n == 2)
        pen.attrs |= Faint;
      else if (n == 3)
        pen.attrs |= Italic;
      else if (n == 4)
        pen.underline = 1;
      else if (n == 21)
        pen.underline = 2;
      else if (n == 7)
        pen.attrs |= Inverse;
      else if (n == 9)
        pen.attrs |= Strike;
      else if (n == 22)
        pen.attrs &= ~(Bold | Faint);
      else if (n == 23)
        pen.attrs &= ~Italic;
      else if (n == 24)
        pen.underline = 0;
      else if (n == 27)
        pen.attrs &= ~Inverse;
      else if (n == 29)
        pen.attrs &= ~Strike;
      else if (n >= 30 && n <= 37)
        pen.fg = {ColorTag::Palette, uint8_t(n - 30)};
      else if (n == 38)
        extended(pen.fg);
      else if (n == 39)
        pen.fg = {};
      else if (n >= 40 && n <= 47)
        pen.bg = {ColorTag::Palette, uint8_t(n - 40)};
      else if (n == 48)
        extended(pen.bg);
      else if (n == 49)
        pen.bg = {};
      else if (n >= 90 && n <= 97)
        pen.fg = {ColorTag::Palette, uint8_t(n - 90 + 8)};
      else if (n >= 100 && n <= 107)
        pen.bg = {ColorTag::Palette, uint8_t(n - 100 + 8)};
    }
  }
  void csi(const std::string &body, char final) {
    bool priv = !body.empty() && body[0] == '?';
    bool spaced = !body.empty() && body.back() == ' ';
    std::vector<int> ps;
    std::istringstream in(body.substr(priv ? 1 : 0));
    for (std::string part; std::getline(in, part, ';');)
      ps.push_back(atoi(part.c_str()));
    auto arg = [&](size_t i, int fallback) {
      return i < ps.size() && ps[i] > 0 ? ps[i] : fallback;
    };
    switch (final) {
    case 'm':
      if (ps.empty())
        ps.push_back(0);
      sgr(ps);
      break;
    case 'H':
      cy = uint16_t(std::clamp(arg(0, 1), 1, int(rows)) - 1);
      cx = uint16_t(std::clamp(arg(1, 1), 1, int(cols)) - 1);
      break;
    case 'A':
      cy = uint16_t(std::max(0, cy - arg(0, 1)));
      break;
    case 'B':
      cy = uint16_t(std::min(rows - 1, cy + arg(0, 1)));
      break;
    case 'C':
      cx = uint16_t(std::min(cols - 1, cx + arg(0, 1)));
      break;
    case 'D':
      cx = uint16_t(std::max(0, cx - arg(0, 1)));
      break;
    case 'K':
      for (uint16_t x = cx; x < cols; x++)
        screen[cy][x] = Cell{};
      touched.insert(cy);
      break;
    case 'J':
      for (uint16_t y = 0; y < rows; y++) {
        screen[y].assign(cols, Cell{});
        touched.insert(y);
      }
      break;
    case 'q':
      if (spaced) {
        int n = arg(0, 1);
        style = n >= 5 ? 0 : n >= 3 ? 2 : 1;
      }
      break;
    case 'h':
    case 'l':
      if (priv && arg(0, 0) == 25)
        visible = final == 'h';
      break;
    default:
      break;
    }
  }
  void write(const std::string &s) {
    for (size_t i = 0; i < s.size();) {
      unsigned char b = static_cast<unsigned char>(s[i]);
      if (b == 0x1b && i + 1 < s.size() && s[i + 1] == '[') {
        size_t e = i + 2;
        while (e < s.size() && (s[e] < 0x40 || s[e] > 0x7e))
          e++;
        if (e < s.size())
          csi(s.substr(i + 2, e - i - 2), s[e]);
        i = e + 1;
      } else if (b == '\n') {
        line_feed();
        i++;
      } else if (b == '\r') {
        cx = 0;
        i++;
      } else if (b == '\b') {
        if (cx > 0)
          cx--;
        i++;
      } else if (b == '\t') {
        cx = uint16_t(std::min(cols - 1, (cx / 8 + 1) * 8));
        i++;
      } else if (b < 0x20 || b == 0x7f) {
        i++;
      } else {
        int extra = b < 0x80 ? 0 : b < 0xE0 ? 1 : b < 0xF0 ? 2 : 3;
        uint32_t cp = extra == 0 ? b : b & (0x3F >> extra);
        for (int k = 1; k <= extra && i + k < s.size(); k++)
          cp = cp << 6 | (static_cast<unsigned char>(s[i + k]) & 0x3F);
        put(cp);
        i += size_t(extra) + 1;
      }
    }
  }
  Cursor cursor() const { return {cx, cy, visible, style}; }
  TerminalFrame snapshot() const {
    TerminalFrame f{SessionId{sid}, Generation{generation}, true, cols, rows, 0,
                    cursor(), {}};
    for (uint16_t y = 0; y < rows; y++)
      f.changed.push_back({y, screen[y]});
    return f;
  }
  // What changed since the last frame, the way side2d's capture reports it.
  std::optional<TerminalFrame> capture() {
    if (!full && touched.empty() && cursor().fields() == sent.fields())
      return std::nullopt;
    generation++;
    TerminalFrame f = full ? snapshot()
                           : TerminalFrame{SessionId{sid}, Generation{generation},
                                           false, cols, rows, 0, cursor(), {}};
    if (!full)
      for (auto y : touched)
        f.changed.push_back({y, screen[y]});
    f.generation = Generation{generation};
    touched.clear();
    full = false;
    sent = cursor();
    return f;
  }
};

bool valid_size(uint32_t cols, uint32_t rows) {
  return cols >= 2 && cols <= 512 && rows && rows <= 512 && cols * rows <= 32768;
}

struct Peer {
  int fd{-1};
  int proxy_fd{-1}; // non-negative after FleetBind proxies to another Mock
  bool ready{};
  Bytes incoming;
  Bytes outgoing;
  size_t sent{};
  Bytes proxy_out;
  size_t proxy_sent{};
  explicit Peer(int socket) : fd(socket) {}
  std::set<uint64_t> attached; // terminals whose frames this client gets
  std::set<std::string> watched_transcripts;
};

struct Mock {
  std::string path;
  struct stat bound_socket{};
  uint16_t welcome_version{terminal_rename_server_revision};
  DaemonId daemon;
  int listener{-1}, wake_fd{-1};
  pthread_t thread{};
  std::atomic<bool> stop{false};
  std::mutex mu;
  std::vector<Peer> peers;
  WorkspaceState workspace;
  std::vector<TerminalSummary> terminals;
  std::vector<BufferSummary> buffers;
  std::map<uint64_t, AgentStatusUpdate> agents;
  std::map<uint64_t, PromptOpened> prompts;
  uint64_t next_prompt{}, epoch{}, seq{};
  std::map<uint64_t, std::string> texts;
  std::map<uint64_t, std::vector<ProposalCreated>> pending;
  std::map<uint64_t, std::vector<Diagnostic>> diagnostics;
  std::map<uint64_t, std::vector<Annotation>> notes;
  uint64_t next_proposal{};
  std::map<uint64_t, MockTerm> terms;
  std::map<uint64_t, std::pair<bool, bool>> term_flags;
  std::map<uint64_t, std::string> transcript_paths;
  std::map<std::string, std::string> transcripts;
  std::map<std::string, ImageData> images;
  std::map<std::string, FleetPeerInfo> fleet_peers;
  std::map<std::string, std::string> fleet_target_paths;
  uint64_t next_space{3}, next_tab{4}, next_session{4};
  uint64_t counters[72]{};
  std::string last_client_name, last_answer_key, last_paste, key_log, input_log,
      last_terminal_argv;
};
enum Counter {
  Hellos = 0,
  Clients = 1,
  WorkspaceGets = 2,
  AgentLists = 3,
  PromptReads = 4,
  PromptAnswers = 5,
  Unexpected = 6,
  LastUnexpectedOpcode = 7,
  LastAnswerOption = 8,
  TerminalLists = 9,
  BufferLists = 10,
  HelloVersion = 11,
  BufferGets = 12,
  HighlightReads = 13,
  ProposalLists = 14,
  DiagnosticReads = 15,
  AnnotationReads = 16,
  Resolves = 17,
  Accepts = 18,
  Rejects = 19,
  Pastes = 20,
  LastPasteSession = 21,
  BufferOpens = 22,
  Attaches = 23,
  Detaches = 24,
  LastAttachSession = 25,
  Resizes = 26,
  LastResizeCols = 27,
  LastResizeRows = 28,
  Keys = 29,
  LastKey = 30,
  LastKeyMods = 31,
  Inputs = 32,
  HistoryReads = 33,
  LastHistoryStart = 34,
  FramesSent = 35,
  LastResizeCell = 36, // cell width << 16 | cell height, in pixels
  SpaceCreates = 37,
  SpaceUpdates = 38,
  SpaceSelects = 39,
  TabCreates = 40,
  TabUpdates = 41,
  TabCloses = 42,
  TabSelects = 43,
  TerminalCreates = 44,
  WorkspaceRefusals = 45, // workspace edits answered with an error
  TranscriptFinds = 46,
  TranscriptTails = 47,
  TranscriptWatches = 48,
  TranscriptUnwatches = 49,
  TerminalRenames = 50,
  SpaceDeletes = 51,
  TerminalCloses = 52,
  LastCloseSession = 53,
  LastCloseSignal = 54,
  TerminalClearFlagsCount = 55,
  LastClearFlagsSession = 56,
  ClientNegotiates = 57,
  Pings = 58,
  ImageFetches = 59,
  FleetPeersLists = 60,
  FleetPeerUpserts = 61,
  FleetPeerRemoves = 62,
  FleetPeerReconnects = 63,
  FleetBinds = 64,
};

SplitNode terminal_leaf(uint64_t sid, const char *harness) {
  SplitNode n;
  n.kind = PaneKind::Terminal;
  n.session_id = SessionId{sid};
  n.keep.harness = harness;
  return n;
}

void seed(Mock &m) {
  SpaceState generix;
  generix.space_id = SpaceId{1};
  generix.name = "generix";
  generix.cwd = "/home/dev/generix";
  generix.active_tab_id = TabId{1};
  generix.tab_order = {TabId{1}, TabId{2}};
  generix.labels = {{"host", "local"}};
  SpaceState side;
  side.space_id = SpaceId{2};
  side.name = "side2";
  side.cwd = "/home/dev/side2";
  side.active_tab_id = TabId{3};
  side.tab_order = {TabId{3}};

  TabState agents;
  agents.tab_id = TabId{1};
  agents.space_id = SpaceId{1};
  agents.title = "agents";
  agents.active_leaf = 1;
  SplitNode split;
  split.is_split = true;
  split.vertical = true;
  split.ratio_milli = 500;
  split.first = 1;
  split.second = 2;
  agents.nodes = {split, terminal_leaf(1, "claude"), terminal_leaf(2, "codex")};
  // Fields a companion never models; a layout edit must leave them alone.
  agents.nodes[1].keep.enabled = true;
  agents.nodes[1].keep.template_name = "claude";
  agents.nodes[1].keep.cwd = "/home/dev/generix";
  agents.nodes[1].keep.argv = {"claude", "--resume"};
  agents.nodes[1].keep.external_session_id = "ext-claude-1";
  agents.labels = {{"pane.home.terminal.1", "1"}};
  agents.meta_json = "{\"icon\":\"robot\"}";
  generix.meta_json = "{\"hue\":210}";
  TabState editor;
  editor.tab_id = TabId{2};
  editor.space_id = SpaceId{1};
  editor.title = "session.lisp";
  SplitNode buffer;
  buffer.kind = PaneKind::Editor;
  buffer.buffer_id = BufferId{1};
  editor.nodes = {buffer};
  TabState shell;
  shell.tab_id = TabId{3};
  shell.space_id = SpaceId{2};
  shell.title = "shell";
  shell.nodes = {terminal_leaf(3, "")};

  m.workspace.workspace_rev = 1;
  m.workspace.active_space_id = SpaceId{1};
  m.workspace.spaces = {generix, side};
  m.workspace.tabs = {agents, editor, shell};
  for (uint64_t sid = 1; sid <= 3; sid++)
    m.terminals.push_back({SessionId{sid}, 120, 40, true, -1, Generation{1}});
  m.buffers.push_back(
      {BufferId{1}, "/home/dev/generix/lisp/session.lisp", BufferRev{7}, false});
  m.texts[1] = "(in-package #:generix.session)\n\n"
               ";; Session wiring.\n"
               "(defun session-ready-p (session)\n"
               "  (and session t))\n";
  m.agents[1] = {SessionId{1}, AgentState::Working, "hook",
                 "Editing lisp/session.lisp", "claude", "ext-claude-1", ++m.seq};
  m.agents[2] = {SessionId{2}, AgentState::Idle, "screen", "", "codex",
                 "ext-codex-2", ++m.seq};
  m.agents[3] = {SessionId{3}, AgentState::Unknown, "", "", "", "", ++m.seq};
  for (auto &summary : m.terminals) {
    auto &t = m.terms[summary.session_id.value];
    t.sid = summary.session_id.value;
    t.size(summary.cols, summary.rows);
    t.write("\x1b[32mdev@generix\x1b[0m:\x1b[34m~/generix\x1b[0m$ ");
    summary.generation = t.capture()->generation;
  }
  m.transcript_paths[1] = "/tmp/mock-claude-1.jsonl";
  m.transcripts["/tmp/mock-claude-1.jsonl"] =
      "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":\"Inspect lisp/session.lisp:12\"}}\n"
      "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Checking lisp/session.lisp:12 now.\"},{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"lisp/session.lisp\"}}]}}\n";
  m.transcript_paths[2] = "/tmp/mock-codex-2.jsonl";
  m.transcripts["/tmp/mock-codex-2.jsonl"] =
      "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Run tests\"}}\n"
      "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"All checks green in apps/side2/side2-ui.lisp:100.\"}]}}\n";
}

void wake(Mock &m);

void flush_buf(int fd, Bytes &buf, size_t &sent) {
  while (sent < buf.size()) {
    ssize_t n = send(fd, buf.data() + sent, buf.size() - sent,
                     MSG_DONTWAIT | MSG_NOSIGNAL);
    if (n < 0 && errno == EINTR) continue;
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) return;
    if (n <= 0) {
      shutdown(fd, SHUT_RDWR);
      break;
    }
    sent += size_t(n);
  }
  buf.clear();
  sent = 0;
}

void flush_peer(Peer &p) {
  flush_buf(p.fd, p.outgoing, p.sent);
}

void flush_proxy(Peer &p) {
  if (p.proxy_fd >= 0)
    flush_buf(p.proxy_fd, p.proxy_out, p.proxy_sent);
}

void send_proxy(Mock &m, Peer &p, const uint8_t *data, size_t len) {
  if (p.proxy_fd < 0 || !len)
    return;
  if (p.proxy_sent) {
    p.proxy_out.erase(p.proxy_out.begin(), p.proxy_out.begin() + p.proxy_sent);
    p.proxy_sent = 0;
  }
  p.proxy_out.insert(p.proxy_out.end(), data, data + len);
  flush_proxy(p);
  if (!p.proxy_out.empty())
    wake(m);
}

int connect_unix_nonblock(const std::string &socket_path) {
  if (socket_path.empty())
    return -1;
  sockaddr_un a{};
  a.sun_family = AF_UNIX;
  if (socket_path.size() >= sizeof(a.sun_path))
    return -1;
  memcpy(a.sun_path, socket_path.data(), socket_path.size());
  int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC | SOCK_NONBLOCK, 0);
  if (fd < 0)
    return -1;
  if (connect(fd, reinterpret_cast<sockaddr *>(&a), sizeof a) != 0 &&
      errno != EINPROGRESS) {
    close(fd);
    return -1;
  }
  return fd;
}

void send_all(Mock &m, Peer &p, const Bytes &bytes) {
  if (p.sent) {
    p.outgoing.erase(p.outgoing.begin(), p.outgoing.begin() + p.sent);
    p.sent = 0;
  }
  if (p.outgoing.size() + bytes.size() > (24u << 20)) {
    shutdown(p.fd, SHUT_RDWR);
    return;
  }
  p.outgoing.insert(p.outgoing.end(), bytes.begin(), bytes.end());
  flush_peer(p);
  if (!p.outgoing.empty()) wake(m); // poll may not yet be watching POLLOUT
}
void broadcast(Mock &m, const Message &msg) {
  auto bytes = encode({{}, msg});
  for (auto &p : m.peers)
    if (p.ready)
      send_all(m, p, bytes);
}

MockTerm *find_term(Mock &m, uint64_t sid) {
  auto it = m.terms.find(sid);
  return it == m.terms.end() ? nullptr : &it->second;
}
bool term_alive(Mock &m, uint64_t sid) {
  for (auto &t : m.terminals)
    if (t.session_id.value == sid)
      return t.alive;
  return false;
}
// Send whatever changed on T's screen to the clients attached to it.
void emit_frame(Mock &m, MockTerm &t) {
  auto frame = t.capture();
  if (!frame)
    return;
  for (auto &summary : m.terminals)
    if (summary.session_id.value == t.sid) {
      summary.generation = frame->generation;
      summary.cols = t.cols;
      summary.rows = t.rows;
    }
  auto bytes = encode({{}, *frame});
  for (auto &p : m.peers)
    if (p.ready && p.attached.count(t.sid)) {
      send_all(m, p, bytes);
      m.counters[FramesSent]++;
    }
}
// The echo of a shell sitting at its prompt.
void echo_bytes(MockTerm &t, const std::string &bytes) {
  for (char ch : bytes)
    if (ch == '\r')
      t.write("\r\n$ ");
    else if (ch == 0x7f)
      t.write("\b \b");
    else
      t.write(std::string(1, ch));
}
void echo_key(MockTerm &t, const TerminalKeyEvent &k) {
  if (k.action == 0)
    return;
  if (k.mods & 2) { // ctrl: caret notation, as a tty echoes it
    if (!k.utf8.empty())
      t.write(std::string("^") + char(toupper(k.utf8[0])));
    return;
  }
  switch (k.key) {
  case 58: // GHOSTTY_KEY_ENTER
    t.write("\r\n$ ");
    break;
  case 53: // GHOSTTY_KEY_BACKSPACE
    t.write("\b \b");
    break;
  case 64: // GHOSTTY_KEY_TAB
    t.write("\t");
    break;
  default:
    t.write(k.utf8); // empty for the navigation keys
  }
}
void script_step(MockTerm &t) {
  uint64_t k = t.script++;
  t.write("\r\x1b[K\x1b[38;5;" + std::to_string(1 + k % 6) + "mtick " +
          std::to_string(k) + "\x1b[0m " + "|/-\\"[k % 4]);
  if (k % 16 == 15)
    t.write("\r\n");
}

BufferSummary *find_buffer(Mock &m, uint64_t id) {
  for (auto &b : m.buffers)
    if (b.buffer_id.value == id)
      return &b;
  return nullptr;
}
BufferSnapshot snapshot(Mock &m, const BufferSummary &b) {
  return {b.buffer_id, b.path, m.texts[b.buffer_id.value], b.buffer_rev, b.dirty,
          0};
}
ProposalListing listing(Mock &m, uint64_t id) {
  auto it = m.pending.find(id);
  return {BufferId{id},
          it == m.pending.end() ? std::vector<ProposalCreated>{} : it->second};
}

// side2d's Store::shift: an edit drops the pending hunks it overlaps and
// moves the ones behind it.
void shift(Mock &m, uint64_t id, uint64_t start, uint64_t end, size_t inserted) {
  auto it = m.pending.find(id);
  if (it == m.pending.end())
    return;
  for (auto &proposal : it->second)
    std::erase_if(proposal.hunks, [&](DiffHunk &h) {
      if (h.start_byte == start && (h.start_byte == h.end_byte || start == end))
        return true;
      if (h.end_byte <= start)
        return false;
      if (h.start_byte < end)
        return true;
      h.start_byte = h.start_byte - (end - start) + inserted;
      h.end_byte = h.end_byte - (end - start) + inserted;
      return false;
    });
  std::erase_if(it->second, [](const auto &p) { return p.hunks.empty(); });
}

// Applies one edit the way side2d's store does and returns its broadcast.
BufferUpdated edit(Mock &m, BufferSummary &b, uint64_t start, uint64_t end,
                   const std::string &replacement, bool dirty) {
  auto &text = m.texts[b.buffer_id.value];
  start = std::min<uint64_t>(start, text.size());
  end = std::max(start, std::min<uint64_t>(end, text.size()));
  text.replace(start, end - start, replacement);
  b.buffer_rev.value++;
  b.dirty = dirty;
  shift(m, b.buffer_id.value, start, end, replacement.size());
  return {b.buffer_id, b.buffer_rev, dirty, start + replacement.size(), start, end,
          replacement};
}

// A small stand-in for side2d's syntax spans: enough Lisp to colour a diff.
std::vector<HighlightSpan> lex(const std::string &t) {
  std::vector<HighlightSpan> out;
  auto word_end = [&](size_t i) {
    while (i < t.size() && !strchr(" \t\n()\"';", t[i]))
      i++;
    return i;
  };
  for (size_t i = 0; i < t.size();) {
    char ch = t[i];
    if (ch == ';') {
      size_t e = t.find('\n', i);
      e = e == t.npos ? t.size() : e;
      out.push_back({uint32_t(i), uint32_t(e), HighlightKind::Comment});
      i = e;
    } else if (ch == '"') {
      size_t e = i + 1;
      while (e < t.size() && t[e] != '"')
        e += t[e] == '\\' ? 2 : 1;
      e = std::min(t.size(), e + 1);
      out.push_back({uint32_t(i), uint32_t(e), HighlightKind::String});
      i = e;
    } else if (ch == '(' && t.compare(i + 1, 3, "def") == 0) {
      size_t e = word_end(i + 1);
      out.push_back({uint32_t(i + 1), uint32_t(e), HighlightKind::Keyword});
      size_t name = e;
      while (name < t.size() && t[name] == ' ')
        name++;
      size_t name_end = word_end(name);
      if (name_end > name)
        out.push_back({uint32_t(name), uint32_t(name_end), HighlightKind::Function});
      i = std::max(name_end, e);
    } else if (ch == ':' || (ch == '#' && i + 1 < t.size() && t[i + 1] == ':')) {
      size_t e = word_end(i + 1);
      out.push_back({uint32_t(i), uint32_t(e), HighlightKind::Constant});
      i = e;
    } else if (ch >= '0' && ch <= '9' &&
               (i == 0 || strchr(" \t\n(", t[i - 1]))) {
      size_t e = word_end(i);
      out.push_back({uint32_t(i), uint32_t(e), HighlightKind::Number});
      i = e;
    } else {
      i++;
    }
  }
  return out;
}

// --- Workspace edits: side2d's daemon/store.cpp rules ------------------------
struct Refusal {
  ErrorCode code;
  const char *message;
};
void check_labels(const std::vector<Label> &labels) {
  if (labels.size() > 64)
    throw Refusal{ErrorCode::Limit, "too many labels"};
  for (auto &l : labels)
    if (l.key.empty() || l.key.size() > 128 || l.value.size() > 1024 ||
        !valid_utf8(l.key) || !valid_utf8(l.value))
      throw Refusal{ErrorCode::Invalid, "invalid label"};
}
void check_nodes(const std::vector<SplitNode> &nodes) {
  if (nodes.empty() || nodes.size() > 64)
    throw Refusal{ErrorCode::Invalid, "tab must contain 1..64 layout nodes"};
  for (size_t i = 0; i < nodes.size(); ++i) {
    const auto &n = nodes[i];
    if (n.is_split) {
      if (n.first >= nodes.size() || n.second >= nodes.size() ||
          n.first == i || n.second == i || n.first == n.second ||
          n.ratio_milli < 50 || n.ratio_milli > 950)
        throw Refusal{ErrorCode::Invalid, "invalid split node"};
    } else if (!valid_utf8(n.pane_name) || !valid_utf8(n.keep.template_name) ||
               !valid_utf8(n.keep.cwd) || !valid_utf8(n.keep.harness) ||
               !valid_utf8(n.keep.external_session_id)) {
      throw Refusal{ErrorCode::Invalid, "invalid leaf metadata"};
    }
  }
}
void check_meta(const std::string &meta) {
  if (meta.size() > 65536 || !valid_utf8(meta))
    throw Refusal{ErrorCode::Invalid, "invalid UTF-8 metadata"};
}
void check_title(const std::string &title) {
  if (title.empty() || title.size() > 256 || !valid_utf8(title))
    throw Refusal{ErrorCode::Invalid, "invalid tab title"};
}
SpaceState *find_space(WorkspaceState &w, SpaceId id) {
  for (auto &s : w.spaces)
    if (s.space_id == id)
      return &s;
  return nullptr;
}
// Commit like the store: one revision per accepted edit, then the push that
// every client gets before the requester sees its reply.
void commit_workspace(Mock &m, WorkspaceState next) {
  ++next.workspace_rev;
  m.workspace = std::move(next);
  broadcast(m, WorkspaceStateUpdated{m.workspace});
}

SpaceState space_create(Mock &m, const SpaceCreate &req) {
  if (req.name.empty() || req.name.size() > 256 || !valid_utf8(req.name) ||
      req.cwd.size() > 4096 || !valid_utf8(req.cwd))
    throw Refusal{ErrorCode::Invalid, "invalid space name or cwd"};
  if (m.workspace.spaces.size() >= 64)
    throw Refusal{ErrorCode::Limit, "too many spaces"};
  check_labels(req.labels);
  check_meta(req.meta_json);
  auto next = m.workspace;
  SpaceState s{SpaceId{m.next_space}, req.name, req.cwd, {}, {}, req.labels,
               req.meta_json};
  next.spaces.push_back(s);
  if (!next.active_space_id.value)
    next.active_space_id = s.space_id;
  commit_workspace(m, std::move(next));
  ++m.next_space;
  return s;
}
SpaceState space_update(Mock &m, const SpaceUpdate &req) {
  if (req.name.empty() || req.name.size() > 256 || !valid_utf8(req.name) ||
      req.cwd.size() > 4096 || !valid_utf8(req.cwd))
    throw Refusal{ErrorCode::Invalid, "invalid space update"};
  check_labels(req.labels);
  check_meta(req.meta_json);
  auto next = m.workspace;
  auto *s = find_space(next, req.space_id);
  if (!s)
    throw Refusal{ErrorCode::Missing, "unknown space"};
  s->name = req.name;
  s->cwd = req.cwd;
  if (req.active_tab_id.value)
    s->active_tab_id = req.active_tab_id;
  s->labels = req.labels;
  s->meta_json = req.meta_json;
  auto copy = *s;
  commit_workspace(m, std::move(next));
  return copy;
}
WorkspaceState space_select(Mock &m, SpaceId id) {
  auto next = m.workspace;
  if (!find_space(next, id))
    throw Refusal{ErrorCode::Missing, "unknown space"};
  next.active_space_id = id;
  commit_workspace(m, std::move(next));
  return m.workspace;
}
void space_delete(Mock &m, SpaceId id) {
  auto next = m.workspace;
  auto it = std::find_if(next.spaces.begin(), next.spaces.end(),
                         [&](const auto &s) { return s.space_id == id; });
  if (it == next.spaces.end())
    throw Refusal{ErrorCode::Missing, "unknown space"};
  next.spaces.erase(it);
  next.tabs.erase(std::remove_if(next.tabs.begin(), next.tabs.end(),
                                 [&](const auto &t) { return t.space_id == id; }),
                  next.tabs.end());
  if (next.active_space_id == id)
    next.active_space_id =
        next.spaces.empty() ? SpaceId{} : next.spaces.front().space_id;
  commit_workspace(m, std::move(next));
}
TabState tab_create(Mock &m, const TabCreate &req) {
  check_title(req.title);
  if (m.workspace.tabs.size() >= 512)
    throw Refusal{ErrorCode::Limit, "too many tabs"};
  check_nodes(req.nodes);
  check_labels(req.labels);
  check_meta(req.meta_json);
  auto next = m.workspace;
  auto *space = find_space(next, req.space_id);
  if (!space)
    throw Refusal{ErrorCode::Missing, "unknown space"};
  uint32_t leaf = 0;
  for (uint32_t i = 0; i < req.nodes.size(); ++i)
    if (!req.nodes[i].is_split) {
      leaf = i;
      break;
    }
  TabState t{TabId{m.next_tab}, req.space_id, req.title, req.pinned, leaf,
             req.nodes,         req.labels,   req.meta_json};
  next.tabs.push_back(t);
  space->tab_order.push_back(t.tab_id);
  space->active_tab_id = t.tab_id;
  next.active_space_id = space->space_id;
  commit_workspace(m, std::move(next));
  ++m.next_tab;
  return t;
}
TabState tab_update(Mock &m, const TabUpdate &req) {
  check_title(req.title);
  check_nodes(req.nodes);
  check_labels(req.labels);
  check_meta(req.meta_json);
  auto next = m.workspace;
  for (auto &t : next.tabs) {
    if (t.tab_id != req.tab_id)
      continue;
    // A terminal pane keeps the keep spec it had: a client that sends none
    // does not erase it.
    std::map<uint64_t, KeepSpec> existing_keep;
    for (const auto &old : t.nodes)
      if (!old.is_split && old.kind == PaneKind::Terminal &&
          old.session_id.value)
        existing_keep[old.session_id.value] = old.keep;
    auto merged = req.nodes;
    for (size_t i = 0; i < merged.size(); ++i) {
      auto &n = merged[i];
      if (n.is_split || n.kind != PaneKind::Terminal)
        continue;
      const KeepSpec *prev = nullptr;
      if (auto it = existing_keep.find(n.session_id.value);
          it != existing_keep.end())
        prev = &it->second;
      else if (!n.session_id.value && i < t.nodes.size()) {
        const auto &old = t.nodes[i];
        if (!old.is_split && old.kind == PaneKind::Terminal &&
            !old.session_id.value)
          prev = &old.keep;
      }
      if (!prev)
        continue;
      if (n.keep.harness.empty())
        n.keep.harness = prev->harness;
      if (n.keep.harness != prev->harness)
        continue;
      if (n.keep.external_session_id.empty())
        n.keep.external_session_id = prev->external_session_id;
      if (n.keep.cwd.empty())
        n.keep.cwd = prev->cwd;
      n.keep.enabled |=
          prev->enabled ||
          (!n.keep.harness.empty() && !n.keep.external_session_id.empty());
      if (prev->enabled && n.keep.argv.empty())
        n.keep.argv = prev->argv;
    }
    t.title = req.title;
    t.pinned = req.pinned;
    t.active_leaf = req.active_leaf < merged.size() ? req.active_leaf : 0;
    t.nodes = std::move(merged);
    t.labels = req.labels;
    t.meta_json = req.meta_json;
    auto copy = t;
    commit_workspace(m, std::move(next));
    return copy;
  }
  throw Refusal{ErrorCode::Missing, "unknown tab"};
}
void tab_close(Mock &m, TabId id) {
  auto next = m.workspace;
  auto it = std::find_if(next.tabs.begin(), next.tabs.end(),
                         [&](const auto &t) { return t.tab_id == id; });
  if (it == next.tabs.end())
    throw Refusal{ErrorCode::Missing, "unknown tab"};
  auto sid = it->space_id;
  next.tabs.erase(it);
  if (auto *s = find_space(next, sid)) {
    auto pos = std::find(s->tab_order.begin(), s->tab_order.end(), id);
    size_t idx =
        pos == s->tab_order.end() ? 0 : size_t(pos - s->tab_order.begin());
    if (pos != s->tab_order.end())
      s->tab_order.erase(pos);
    if (s->active_tab_id == id)
      s->active_tab_id =
          s->tab_order.empty()
              ? TabId{}
              : s->tab_order[std::min(idx, s->tab_order.size() - 1)];
  }
  commit_workspace(m, std::move(next));
}
SpaceState tab_select(Mock &m, const TabSelect &req) {
  auto next = m.workspace;
  auto *space = find_space(next, req.space_id);
  if (!space)
    throw Refusal{ErrorCode::Missing, "unknown space"};
  if (std::find(space->tab_order.begin(), space->tab_order.end(),
                req.tab_id) == space->tab_order.end())
    throw Refusal{ErrorCode::Missing, "tab not in space"};
  space->active_tab_id = req.tab_id;
  next.active_space_id = space->space_id;
  auto copy = *space;
  commit_workspace(m, std::move(next));
  return copy;
}
void terminal_rename(Mock &m, const TerminalRename &req) {
  if (!req.session_id.value || req.name.size() > 256 || !valid_utf8(req.name))
    throw Refusal{ErrorCode::Invalid, "invalid terminal name"};
  std::optional<WorkspaceState> next;
  for (size_t i = 0; i < m.workspace.tabs.size(); ++i) {
    const auto &tab = m.workspace.tabs[i];
    for (size_t j = 0; j < tab.nodes.size(); ++j) {
      const auto &node = tab.nodes[j];
      if (node.is_split || node.kind != PaneKind::Terminal ||
          node.session_id != req.session_id)
        continue;
      if (node.pane_name == req.name)
        continue;
      if (!next)
        next = m.workspace;
      next->tabs[i].nodes[j].pane_name = req.name;
    }
  }
  if (next)
    commit_workspace(m, std::move(*next));
}

// The workspace requests, or nothing for any other message.
std::optional<Message> respond_workspace(Mock &m, Peer &peer,
                                         const Message &msg) {
  try {
    if (auto *r = std::get_if<SpaceCreate>(&msg)) {
      m.counters[SpaceCreates]++;
      return space_create(m, *r);
    }
    if (auto *r = std::get_if<SpaceUpdate>(&msg)) {
      m.counters[SpaceUpdates]++;
      return space_update(m, *r);
    }
    if (auto *r = std::get_if<SpaceSelect>(&msg)) {
      m.counters[SpaceSelects]++;
      return space_select(m, r->space_id);
    }
    if (auto *r = std::get_if<SpaceDelete>(&msg)) {
      m.counters[SpaceDeletes]++;
      space_delete(m, r->space_id);
      return Ack{};
    }
    if (auto *r = std::get_if<TabCreate>(&msg)) {
      m.counters[TabCreates]++;
      return tab_create(m, *r);
    }
    if (auto *r = std::get_if<TabUpdate>(&msg)) {
      m.counters[TabUpdates]++;
      return tab_update(m, *r);
    }
    if (auto *r = std::get_if<TabClose>(&msg)) {
      m.counters[TabCloses]++;
      tab_close(m, r->tab_id);
      return Ack{};
    }
    if (auto *r = std::get_if<TabSelect>(&msg)) {
      m.counters[TabSelects]++;
      return tab_select(m, *r);
    }
    if (auto *r = std::get_if<TerminalRename>(&msg)) {
      m.counters[TerminalRenames]++;
      terminal_rename(m, *r);
      return Ack{};
    }
    if (auto *r = std::get_if<TerminalClearFlags>(&msg)) {
      m.counters[TerminalClearFlagsCount]++;
      m.counters[LastClearFlagsSession] = r->session_id.value;
      auto it = std::find_if(m.terminals.begin(), m.terminals.end(),
                             [&](const auto &t) { return t.session_id == r->session_id; });
      if (it == m.terminals.end())
        throw Refusal{ErrorCode::Missing, "unknown terminal"};
      auto &fl = m.term_flags[r->session_id.value];
      if (fl.first || fl.second) {
        fl.first = false;
        fl.second = false;
        broadcast(m, TerminalStatusUpdate{r->session_id, false, false,
                                          it->alive, it->exit_status});
      }
      return Ack{};
    }
    if (auto *r = std::get_if<TerminalClose>(&msg)) {
      m.counters[TerminalCloses]++;
      m.counters[LastCloseSession] = r->session_id.value;
      m.counters[LastCloseSignal] = uint64_t(r->signal);
      if (r->signal < 0 || r->signal >= 64)
        throw Refusal{ErrorCode::Invalid, "invalid signal"};
      auto it = std::find_if(m.terminals.begin(), m.terminals.end(),
                             [&](const auto &t) { return t.session_id == r->session_id; });
      if (it == m.terminals.end())
        throw Refusal{ErrorCode::Missing, "unknown terminal"};
      if (it->alive) {
        int sig = r->signal ? r->signal : SIGHUP;
        it->alive = false;
        it->exit_status = 128 + sig;
        if (auto ait = m.agents.find(r->session_id.value); ait != m.agents.end()) {
          ait->second.state = AgentState::Exited;
          ait->second.detail = "closed";
          ait->second.seq = ++m.seq;
          broadcast(m, ait->second);
        }
        broadcast(m, TerminalStatusUpdate{r->session_id, false, false, false,
                                          it->exit_status});
      } else {
        for (auto &p : m.peers)
          p.attached.erase(r->session_id.value);
        m.terms.erase(r->session_id.value);
        m.agents.erase(r->session_id.value);
        m.terminals.erase(it);
      }
      return Ack{};
    }
    if (auto *r = std::get_if<TerminalCreate>(&msg)) {
      m.counters[TerminalCreates]++;
      if (m.terminals.size() >= 128)
        throw Refusal{ErrorCode::Limit, "terminal limit reached"};
      if (!valid_size(r->cols, r->rows) || !valid_utf8(r->cwd))
        throw Refusal{ErrorCode::Invalid, "invalid terminal"};
      std::string joined;
      for (size_t i = 0; i < r->argv.size(); ++i) {
        if (!valid_utf8(r->argv[i]))
          throw Refusal{ErrorCode::Invalid, "invalid argv"};
        if (i) joined.push_back(' ');
        joined += r->argv[i];
      }
      m.last_terminal_argv = joined;
      uint64_t sid = m.next_session++;
      auto &t = m.terms[sid];
      t.sid = sid;
      t.size(r->cols, r->rows);
      t.write("\x1b[32mdev@generix\x1b[0m:\x1b[34m" +
              (r->cwd.empty() ? std::string("~") : r->cwd) + "\x1b[0m$ ");
      auto frame = t.snapshot();
      m.terminals.push_back({SessionId{sid}, r->cols, r->rows, true, -1,
                             frame.generation});
      // side2d subscribes the creator to the terminal it asked for.
      peer.attached.insert(sid);
      std::string harness;
      if (!r->argv.empty()) {
        const auto &cmd = r->argv.front();
        if (cmd == "claude" || cmd == "codex" || cmd == "agy")
          harness = cmd;
      }
      m.agents[sid] = {SessionId{sid},
                       harness.empty() ? AgentState::Unknown : AgentState::Idle,
                       harness.empty() ? "" : "spawn", "", harness, "", ++m.seq};
      broadcast(m, TerminalStatusUpdate{SessionId{sid}, false, false, true, -1});
      broadcast(m, m.agents[sid]);
      return TerminalCreated{SessionId{sid}, std::move(frame)};
    }
  } catch (const Refusal &refusal) {
    m.counters[WorkspaceRefusals]++;
    return ErrorResponse{refusal.code, refusal.message};
  }
  return std::nullopt;
}

Message respond(Mock &m, Peer &peer, const Message &msg) {
  if (auto *h = std::get_if<Hello>(&msg)) {
    m.counters[Hellos]++;
    m.counters[HelloVersion] = h->version;
    m.last_client_name = h->client_name;
    if (h->version < protocol_version || h->version > m.welcome_version)
      return ErrorResponse{ErrorCode::Version, "unsupported protocol version"};
    peer.ready = true;
    return Welcome{m.daemon, m.welcome_version, m.terminals, m.buffers, {}};
  }
  if (!peer.ready)
    return ErrorResponse{ErrorCode::Version, "send Hello first"};
  if (std::holds_alternative<WorkspaceGet>(msg)) {
    m.counters[WorkspaceGets]++;
    return m.workspace;
  }
  if (auto reply = respond_workspace(m, peer, msg))
    return std::move(*reply);
  if (std::holds_alternative<AgentStatusList>(msg)) {
    m.counters[AgentLists]++;
    AgentStatusListing out;
    for (auto &[sid, a] : m.agents)
      out.items.push_back(a);
    return out;
  }
  if (std::holds_alternative<PromptsRead>(msg)) {
    m.counters[PromptReads]++;
    PromptListing out;
    for (auto &[id, p] : m.prompts)
      out.prompts.push_back(p);
    return out;
  }
  if (std::holds_alternative<TerminalList>(msg)) {
    m.counters[TerminalLists]++;
    return TerminalListing{m.terminals};
  }
  if (std::holds_alternative<BufferList>(msg)) {
    m.counters[BufferLists]++;
    return BufferListing{m.buffers};
  }
  if (auto *a = std::get_if<PromptAnswer>(&msg)) {
    m.counters[PromptAnswers]++;
    m.last_answer_key = a->request_id;
    if (a->request_id.empty() || a->request_id.size() > 128)
      return ErrorResponse{ErrorCode::Invalid, "invalid answer request_id"};
    auto it = m.prompts.find(a->prompt_id);
    if (it == m.prompts.end() || it->second.prompt_epoch != a->prompt_epoch)
      return PromptResult{a->prompt_id, a->prompt_epoch, "already_resolved", -1};
    if (a->option_index < -1 ||
        a->option_index >= int(it->second.options.size()))
      return ErrorResponse{ErrorCode::Invalid, "invalid option index"};
    m.counters[LastAnswerOption] = uint64_t(int64_t(a->option_index));
    PromptResult r{a->prompt_id, a->prompt_epoch,
                   a->option_index < 0 ? "cancelled" : "answered",
                   a->option_index};
    m.prompts.erase(it);
    broadcast(m, r); // side2d emits the result to every client first
    return r;
  }
  if (auto *g = std::get_if<BufferGet>(&msg)) {
    m.counters[BufferGets]++;
    if (auto *b = find_buffer(m, g->buffer_id.value))
      return snapshot(m, *b);
    return ErrorResponse{ErrorCode::Missing, "unknown buffer"};
  }
  if (auto *o = std::get_if<BufferOpen>(&msg)) {
    m.counters[BufferOpens]++;
    for (auto &b : m.buffers)
      if (b.path == o->path)
        return snapshot(m, b);
    uint64_t id = 1;
    for (auto &b : m.buffers)
      id = std::max(id, b.buffer_id.value + 1);
    m.buffers.push_back({BufferId{id}, o->path, BufferRev{1}, false});
    m.texts[id] = "";
    return snapshot(m, m.buffers.back());
  }
  if (auto *h = std::get_if<BufferHighlightsRead>(&msg)) {
    m.counters[HighlightReads]++;
    if (auto *b = find_buffer(m, h->buffer_id.value))
      return BufferHighlights{b->buffer_id, b->buffer_rev,
                              lex(m.texts[b->buffer_id.value])};
    return ErrorResponse{ErrorCode::Missing, "unknown buffer"};
  }
  if (auto *l = std::get_if<BufferListProposals>(&msg)) {
    m.counters[ProposalLists]++;
    return listing(m, l->buffer_id.value);
  }
  if (auto *d = std::get_if<DiagnosticsRead>(&msg)) {
    m.counters[DiagnosticReads]++;
    if (!find_buffer(m, d->buffer_id.value))
      return ErrorResponse{ErrorCode::Missing, "unknown buffer"};
    return BufferDiagnostics{d->buffer_id, m.diagnostics[d->buffer_id.value]};
  }
  if (auto *a = std::get_if<AnnotationsRead>(&msg)) {
    m.counters[AnnotationReads]++;
    return AnnotationsUpdated{a->buffer_id, m.notes[a->buffer_id.value]};
  }
  if (auto *r = std::get_if<BufferResolveHunk>(&msg)) {
    m.counters[Resolves]++;
    auto *b = find_buffer(m, r->buffer_id.value);
    if (!b)
      return ErrorResponse{ErrorCode::Missing, "unknown buffer"};
    for (auto &p : m.pending[b->buffer_id.value])
      if (p.proposal_id == r->proposal_id)
        for (auto &h : p.hunks)
          if (h.index == r->hunk_index) {
            m.counters[r->accept ? Accepts : Rejects]++;
            if (r->accept) {
              DiffHunk taken = h;
              // side2d emits the edit, then the remaining proposals, then Ack.
              broadcast(m, edit(m, *b, taken.start_byte, taken.end_byte,
                                taken.replacement_utf8, true));
            }
            for (auto &other : m.pending[b->buffer_id.value])
              if (other.proposal_id == r->proposal_id)
                std::erase_if(other.hunks, [&](auto &v) {
                  return v.index == r->hunk_index;
                });
            std::erase_if(m.pending[b->buffer_id.value],
                          [](const auto &q) { return q.hunks.empty(); });
            broadcast(m, ProposalsUpdated{listing(m, b->buffer_id.value)});
            return Ack{};
          }
    return ErrorResponse{ErrorCode::Missing,
                         "hunk already resolved or invalidated"};
  }
  if (auto *t = std::get_if<TerminalPaste>(&msg)) {
    m.counters[Pastes]++;
    for (auto &term : m.terminals)
      if (term.session_id == t->session_id) {
        m.counters[LastPasteSession] = t->session_id.value;
        m.last_paste = t->utf8;
        if (auto *screen = find_term(m, t->session_id.value)) {
          screen->write(t->utf8);
          emit_frame(m, *screen);
        }
        return Ack{};
      }
    return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
  }
  if (auto *a = std::get_if<TerminalAttach>(&msg)) {
    m.counters[Attaches]++;
    m.counters[LastAttachSession] = a->session_id.value;
    auto *t = find_term(m, a->session_id.value);
    if (!t)
      return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
    peer.attached.insert(t->sid);
    return t->snapshot();
  }
  if (auto *d = std::get_if<TerminalDetach>(&msg)) {
    m.counters[Detaches]++;
    peer.attached.erase(d->session_id.value);
    return Ack{};
  }
  if (auto *k = std::get_if<TerminalKeyEvent>(&msg)) {
    m.counters[Keys]++;
    m.counters[LastKey] = k->key;
    m.counters[LastKeyMods] = k->mods;
    auto *t = find_term(m, k->session_id.value);
    if (!t)
      return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
    if (k->key > 175 || k->action > 2 || k->utf8.size() > 4096)
      return ErrorResponse{ErrorCode::Invalid, "invalid key event"};
    if (!term_alive(m, t->sid))
      return ErrorResponse{ErrorCode::Invalid, "terminal closed"};
    m.key_log += std::to_string(k->key) + ":" + std::to_string(k->mods) + ":" +
                 k->utf8 + ";";
    echo_key(*t, *k);
    emit_frame(m, *t);
    return Ack{};
  }
  if (auto *in = std::get_if<TerminalInputBytes>(&msg)) {
    m.counters[Inputs]++;
    auto *t = find_term(m, in->session_id.value);
    if (!t)
      return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
    if (!term_alive(m, t->sid))
      return ErrorResponse{ErrorCode::Invalid, "terminal closed"};
    m.input_log += in->bytes;
    echo_bytes(*t, in->bytes);
    emit_frame(m, *t);
    return Ack{};
  }
  if (auto *r = std::get_if<TerminalResize>(&msg)) {
    m.counters[Resizes]++;
    m.counters[LastResizeCols] = r->cols;
    m.counters[LastResizeRows] = r->rows;
    m.counters[LastResizeCell] = uint64_t(r->cell_w_px) << 16 | r->cell_h_px;
    auto *t = find_term(m, r->session_id.value);
    if (!t)
      return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
    if (!valid_size(r->cols, r->rows))
      return ErrorResponse{ErrorCode::Invalid, "invalid terminal dimensions"};
    if (!term_alive(m, t->sid))
      return ErrorResponse{ErrorCode::Invalid, "terminal closed"};
    if (r->cols != t->cols || r->rows != t->rows) {
      t->size(r->cols, r->rows);
      emit_frame(m, *t); // every attached client follows the new size
    }
    return Ack{};
  }
  if (auto *r = std::get_if<TerminalScrollbackRead>(&msg)) {
    m.counters[HistoryReads]++;
    m.counters[LastHistoryStart] = r->start_row;
    auto *t = find_term(m, r->session_id.value);
    if (!t)
      return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
    // side2d's own bounds: at most 32768 cells a reply.
    size_t n = t->history.size();
    size_t end = std::min(n, size_t(r->start_row) +
                                 std::min(r->max_rows, 32768u / t->cols));
    ScrollbackRows out{r->session_id, n, {}};
    for (size_t y = r->start_row; y < end; ++y)
      out.rows.push_back({uint32_t(y), t->history[y]});
    return out;
  }
  if (auto *r = std::get_if<TranscriptFind>(&msg)) {
    m.counters[TranscriptFinds]++;
    auto it = m.transcript_paths.find(r->session_id.value);
    if (it == m.transcript_paths.end())
      return TranscriptPath{};
    std::string harness = r->harness;
    std::string ext = r->external_session_id;
    if (auto ag = m.agents.find(r->session_id.value); ag != m.agents.end()) {
      if (harness.empty())
        harness = ag->second.harness;
      if (ext.empty())
        ext = ag->second.external_session_id;
    }
    return TranscriptPath{it->second, std::move(harness), std::move(ext)};
  }
  if (auto *r = std::get_if<TranscriptTail>(&msg)) {
    m.counters[TranscriptTails]++;
    auto it = m.transcripts.find(r->path);
    if (it == m.transcripts.end())
      return TranscriptChunk{"", 0, 0, false};
    const std::string &all = it->second;
    const uint64_t size = all.size();
    const uint64_t off = std::min<uint64_t>(r->offset, size);
    const uint32_t cap = r->max_bytes ? r->max_bytes : 262144u;
    const uint64_t take = std::min<uint64_t>(size - off, cap);
    const bool trunc = off + take < size;
    return TranscriptChunk{all.substr(size_t(off), size_t(take)), off + take,
                           size, trunc};
  }
  if (auto *r = std::get_if<TranscriptWatch>(&msg)) {
    m.counters[TranscriptWatches]++;
    peer.watched_transcripts.insert(r->path);
    auto it = m.transcripts.find(r->path);
    if (it == m.transcripts.end())
      return TranscriptUpdate{r->path, "", 0, 0, false};
    const std::string &all = it->second;
    const uint64_t size = all.size();
    const uint64_t off = std::min<uint64_t>(r->offset, size);
    const uint32_t cap = r->max_bytes ? r->max_bytes : 262144u;
    const uint64_t take = std::min<uint64_t>(size - off, cap);
    const bool trunc = off + take < size;
    return TranscriptUpdate{r->path, all.substr(size_t(off), size_t(take)),
                            off + take, size, trunc};
  }
  if (auto *r = std::get_if<ClientNegotiate>(&msg)) {
    m.counters[ClientNegotiates]++;
    uint64_t supported = 0;
    if (m.welcome_version >= wire_v5_server_revision)
      supported |= WireCapCompactFrames | WireCapEventReplay |
                   WireCapTranscriptPush | WireCapFleetMesh | WireCapHeartbeat;
    if (m.welcome_version >= image_fetch_server_revision)
      supported |= WireCapImageFetch;
    if (m.welcome_version >= terminal_rename_server_revision)
      supported |= WireCapTerminalRename;
    return ServerCapabilities{r->capabilities & supported, m.seq, 0, false};
  }
  if (auto *r = std::get_if<Ping>(&msg)) {
    m.counters[Pings]++;
    return Pong{r->nonce, r->sent_ms, r->sent_ms, m.seq};
  }
  if (auto *r = std::get_if<ImageFetch>(&msg)) {
    m.counters[ImageFetches]++;
    auto it = m.images.find(r->path);
    if (it == m.images.end())
      return ErrorResponse{ErrorCode::Missing, "image not found"};
    if (r->max_bytes && it->second.bytes.size() > r->max_bytes)
      return ErrorResponse{ErrorCode::Limit, "image exceeds max_bytes"};
    return it->second;
  }
  if (std::holds_alternative<FleetPeersList>(msg)) {
    m.counters[FleetPeersLists]++;
    FleetPeersListing out;
    for (const auto &[id, info] : m.fleet_peers)
      out.peers.push_back(info);
    return out;
  }
  if (auto *r = std::get_if<FleetPeerUpsert>(&msg)) {
    m.counters[FleetPeerUpserts]++;
    if (r->spec.id.empty() || r->spec.ssh.empty())
      return ErrorResponse{ErrorCode::Invalid, "invalid fleet peer spec"};
    auto &info = m.fleet_peers[r->spec.id];
    info.id = r->spec.id;
    info.label = r->spec.label.empty() ? r->spec.id : r->spec.label;
    info.ssh = r->spec.ssh;
    info.state = !r->spec.auto_connect
                     ? FleetPeerState::Disconnected
                     : (m.fleet_target_paths.count(r->spec.id)
                            ? FleetPeerState::Connected
                            : FleetPeerState::Connecting);
    info.error.clear();
    info.active_target = r->spec.ssh;
    info.transport = "ssh";
    if (info.rtt_ms == 0)
      info.rtt_ms = 7;
    info.protocol_version = m.welcome_version;
    info.capabilities = WireCapCompactFrames | WireCapEventReplay |
                        WireCapTranscriptPush | WireCapFleetMesh |
                        WireCapHeartbeat | WireCapImageFetch |
                        WireCapTerminalRename;
    broadcast(m, FleetPeerUpdated{info});
    return Ack{};
  }
  if (auto *r = std::get_if<FleetPeerRemove>(&msg)) {
    m.counters[FleetPeerRemoves]++;
    auto it = m.fleet_peers.find(r->id);
    if (it == m.fleet_peers.end())
      return ErrorResponse{ErrorCode::Missing, "unknown fleet peer"};
    FleetPeerInfo removed = it->second;
    removed.state = FleetPeerState::Disconnected;
    removed.error = "removed";
    m.fleet_peers.erase(it);
    m.fleet_target_paths.erase(r->id);
    broadcast(m, FleetPeerUpdated{removed});
    return Ack{};
  }
  if (auto *r = std::get_if<FleetPeerReconnect>(&msg)) {
    m.counters[FleetPeerReconnects]++;
    auto it = m.fleet_peers.find(r->id);
    if (it == m.fleet_peers.end())
      return ErrorResponse{ErrorCode::Missing, "unknown fleet peer"};
    it->second.state = FleetPeerState::Connected;
    it->second.error.clear();
    broadcast(m, FleetPeerUpdated{it->second});
    return Ack{};
  }
  if (auto *r = std::get_if<TranscriptUnwatch>(&msg)) {
    m.counters[TranscriptUnwatches]++;
    peer.watched_transcripts.erase(r->path);
    return Ack{};
  }
  m.counters[Unexpected]++;
  m.counters[LastUnexpectedOpcode] = msg.index();
  return ErrorResponse{ErrorCode::Invalid, "mock side2d: unsupported request"};
}

bool service(Mock &m, Peer &peer) { // false when the peer is gone
  uint8_t buf[16384];
  ssize_t n = recv(peer.fd, buf, sizeof buf, MSG_DONTWAIT);
  if (n == 0 || (n < 0 && errno != EAGAIN && errno != EINTR))
    return false;
  if (peer.proxy_fd >= 0) {
    if (n > 0)
      send_proxy(m, peer, buf, size_t(n));
    return true;
  }
  if (n > 0)
    peer.incoming.insert(peer.incoming.end(), buf, buf + n);
  size_t pos = 0;
  try {
    while (peer.incoming.size() - pos >= 4) {
      uint32_t size = payload_size(std::span(peer.incoming).subspan(pos, 4));
      if (peer.incoming.size() - pos - 4 < size)
        break;
      auto packet =
          decode(std::span<const uint8_t>(peer.incoming).subspan(pos + 4, size));
      pos += 4 + size;
      if (auto *fb = std::get_if<FleetBind>(&packet.message)) {
        m.counters[FleetBinds]++;
        auto it = m.fleet_target_paths.find(fb->peer_id);
        int pfd = it == m.fleet_target_paths.end()
                      ? -1
                      : connect_unix_nonblock(it->second);
        if (pfd < 0) {
          send_all(m, peer,
                   encode({packet.request_id,
                           ErrorResponse{ErrorCode::Missing,
                                         "unknown fleet peer"}}));
          continue;
        }
        peer.proxy_fd = pfd;
        send_all(m, peer, encode({packet.request_id, Ack{}}));
        if (pos < peer.incoming.size())
          send_proxy(m, peer, peer.incoming.data() + pos,
                     peer.incoming.size() - pos);
        peer.incoming.clear();
        return true;
      }
      send_all(m, peer,
               encode({packet.request_id, respond(m, peer, packet.message)}));
    }
  } catch (...) {
    return false;
  }
  peer.incoming.erase(peer.incoming.begin(), peer.incoming.begin() + pos);
  return true;
}

bool service_proxy(Mock &m, Peer &peer) {
  uint8_t buf[16384];
  ssize_t n = recv(peer.proxy_fd, buf, sizeof buf, MSG_DONTWAIT);
  if (n == 0 || (n < 0 && errno != EAGAIN && errno != EINTR))
    return false;
  if (n > 0) {
    Bytes chunk(buf, buf + n);
    send_all(m, peer, chunk);
  }
  return true;
}

void unlink_bound_socket(Mock &m) {
  struct stat current{};
  if (S_ISSOCK(m.bound_socket.st_mode) && lstat(m.path.c_str(), &current) == 0 &&
      S_ISSOCK(current.st_mode) && current.st_dev == m.bound_socket.st_dev &&
      current.st_ino == m.bound_socket.st_ino)
    unlink(m.path.c_str());
}

void *thread_main(void *arg) {
  auto &m = *static_cast<Mock *>(arg);
  while (!m.stop.load()) {
    std::vector<pollfd> fds;
    {
      std::lock_guard lock(m.mu);
      fds.push_back({m.wake_fd, POLLIN, 0});
      fds.push_back({m.listener, POLLIN, 0});
      for (auto &p : m.peers) {
        fds.push_back(
            {p.fd, short(POLLIN | (p.outgoing.empty() ? 0 : POLLOUT)), 0});
        if (p.proxy_fd >= 0)
          fds.push_back(
              {p.proxy_fd, short(POLLIN | (p.proxy_out.empty() ? 0 : POLLOUT)),
               0});
      }
    }
    if (poll(fds.data(), fds.size(), -1) < 0)
      continue;
    std::lock_guard lock(m.mu);
    if (fds[0].revents) {
      uint64_t v;
      while (read(m.wake_fd, &v, sizeof v) > 0) {
      }
    }
    if (fds[1].revents & POLLIN) {
      int fd = accept4(m.listener, nullptr, nullptr, SOCK_CLOEXEC | SOCK_NONBLOCK);
      if (fd >= 0) {
        m.peers.emplace_back(fd);
        m.counters[Clients]++;
      }
    }
    for (size_t i = 2; i < fds.size(); i++) {
      if (!fds[i].revents)
        continue;
      for (auto it = m.peers.begin(); it != m.peers.end(); ++it) {
        if (it->fd == fds[i].fd) {
          if (fds[i].revents & POLLOUT)
            flush_peer(*it);
          if ((fds[i].revents & (POLLIN | POLLERR | POLLHUP)) &&
              !service(m, *it)) {
            close(it->fd);
            if (it->proxy_fd >= 0)
              close(it->proxy_fd);
            m.peers.erase(it);
          }
          break;
        }
        if (it->proxy_fd >= 0 && it->proxy_fd == fds[i].fd) {
          if (fds[i].revents & POLLOUT)
            flush_proxy(*it);
          if ((fds[i].revents & (POLLIN | POLLERR | POLLHUP)) &&
              !service_proxy(m, *it)) {
            close(it->fd);
            close(it->proxy_fd);
            m.peers.erase(it);
          }
          break;
        }
      }
    }
  }
  return nullptr;
}

void wake(Mock &m) {
  uint64_t one = 1;
  ssize_t r = write(m.wake_fd, &one, sizeof one);
  (void)r;
}

template <class F> int guarded(F &&f) {
  try {
    return f();
  } catch (...) {
    return -1;
  }
}
} // namespace

GX_API void *gx_mock_start(const char *path, uint32_t welcome_version,
                           uint64_t daemon_id) {
  Mock *m = nullptr;
  try {
    m = new Mock;
    m->path = path;
    m->welcome_version = welcome_version ? uint16_t(welcome_version)
                                         : terminal_rename_server_revision;
    m->daemon = DaemonId{daemon_id};
    seed(*m);
    sockaddr_un a{};
    a.sun_family = AF_UNIX;
    if (m->path.empty() || m->path.size() >= sizeof(a.sun_path))
      throw 1;
    memcpy(a.sun_path, m->path.data(), m->path.size());
    m->listener = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
    m->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (m->listener < 0 || m->wake_fd < 0 ||
        bind(m->listener, reinterpret_cast<sockaddr *>(&a), sizeof a) != 0 ||
        lstat(m->path.c_str(), &m->bound_socket) != 0 ||
        chmod(m->path.c_str(), 0600) != 0 || listen(m->listener, 8) != 0)
      throw 1;
    sigset_t all, old;
    sigfillset(&all);
    pthread_sigmask(SIG_BLOCK, &all, &old);
    int rc = pthread_create(&m->thread, nullptr, thread_main, m);
    pthread_sigmask(SIG_SETMASK, &old, nullptr);
    if (rc != 0)
      throw 1;
    return m;
  } catch (...) {
    if (m) {
      unlink_bound_socket(*m);
      if (m->listener >= 0)
        close(m->listener);
      if (m->wake_fd >= 0)
        close(m->wake_fd);
      delete m;
    }
    return nullptr;
  }
}

// Simulates the daemon dying: every client sees EOF and the socket vanishes.
GX_API void gx_mock_stop(void *handle) {
  auto *m = static_cast<Mock *>(handle);
  if (!m)
    return;
  m->stop.store(true);
  wake(*m);
  pthread_join(m->thread, nullptr);
  for (auto &p : m->peers) {
    close(p.fd);
    if (p.proxy_fd >= 0)
      close(p.proxy_fd);
  }
  close(m->listener);
  close(m->wake_fd);
  unlink_bound_socket(*m);
  delete m;
}

// Simulates side2d dropping a slow client (the 24 MiB queue limit).
GX_API int gx_mock_drop_clients(void *handle) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  int n = int(m->peers.size());
  for (auto &p : m->peers) {
    close(p.fd);
    if (p.proxy_fd >= 0)
      close(p.proxy_fd);
  }
  m->peers.clear();
  wake(*m);
  return n;
}

GX_API uint64_t gx_mock_counter(void *handle, int which) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return which >= 0 && which < 72 ? m->counters[which] : 0;
}

GX_API int gx_mock_live_clients(void *handle) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  int n = 0;
  for (auto &p : m->peers)
    n += p.ready;
  return n;
}

GX_API int gx_mock_client_name(void *handle, char *out, uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  if (m->last_client_name.size() + 1 > cap)
    return -1;
  memcpy(out, m->last_client_name.c_str(), m->last_client_name.size() + 1);
  return int(m->last_client_name.size());
}

GX_API int gx_mock_set_agent(void *handle, uint64_t sid, int state,
                             const char *harness, const char *detail,
                             const char *source) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    AgentStatusUpdate a{SessionId{sid}, AgentState(state), source, detail,
                        harness, "ext-" + std::to_string(sid), ++m->seq};
    m->agents[sid] = a;
    broadcast(*m, a);
    return 0;
  });
}

// OPTIONS is newline-separated. Returns the new prompt id.
GX_API int gx_mock_open_prompt(void *handle, uint64_t sid, const char *question,
                               const char *options) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    PromptOpened p{m->daemon, SessionId{sid}, ++m->next_prompt, ++m->epoch,
                   question, {}};
    std::istringstream in(options);
    for (std::string line; std::getline(in, line);)
      p.options.push_back(line);
    m->prompts[p.prompt_id] = p;
    broadcast(*m, p);
    return int(p.prompt_id);
  });
}

GX_API int gx_mock_terminal_status(void *handle, uint64_t sid, int attention,
                                   int unread, int alive, int exit_status) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    for (auto &t : m->terminals)
      if (t.session_id.value == sid) {
        t.alive = alive;
        t.exit_status = exit_status;
      }
    m->term_flags[sid] = {bool(attention), bool(unread)};
    broadcast(*m, TerminalStatusUpdate{SessionId{sid}, bool(attention),
                                       bool(unread), bool(alive), exit_status});
    return 0;
  });
}

GX_API int gx_mock_rename_tab(void *handle, uint64_t tab_id, const char *title) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    for (auto &t : m->workspace.tabs)
      if (t.tab_id.value == tab_id)
        t.title = title;
    m->workspace.workspace_rev++;
    broadcast(*m, WorkspaceStateUpdated{m->workspace});
    return 0;
  });
}

// Simulates another client (e.g. phone/CADRLET) sending TerminalRename.
GX_API int gx_mock_rename_terminal(void *handle, uint64_t sid,
                                   const char *name) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    if (!m || !sid || !name)
      return -1;
    std::lock_guard lock(m->mu);
    try {
      terminal_rename(*m, TerminalRename{SessionId{sid}, name});
    } catch (const Refusal &) {
      return -1;
    }
    return int(m->workspace.workspace_rev);
  });
}

// What side2's own window does when its user picks another Space.
GX_API int gx_mock_select_space(void *handle, uint64_t space_id) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    try {
      space_select(*m, SpaceId{space_id});
    } catch (const Refusal &) {
      return -1;
    }
    return int(m->workspace.workspace_rev);
  });
}

// The whole workspace as text, every wire field included, one line per Space,
// Tab and node:
//   rev R active S
//   space ID "name" cwd="..." tab=T order=1,2 labels=k=v meta=...
//   tab ID space=S "title" pinned=0 leaf=N labels=... meta=...
//    N split v|h ratio first second
//    N terminal|editor|custom session=.. buffer=.. name=".." keep=E tpl=".."
//      cwd=".." argv=a|b harness=".." ext=".."
int copy_out(const std::string &s, char *out, uint32_t cap);
GX_API int gx_mock_workspace_text(void *handle, char *out, uint32_t cap) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    std::ostringstream o;
    auto labels = [&](const std::vector<Label> &list) {
      o << " labels=";
      for (size_t i = 0; i < list.size(); i++)
        o << (i ? "," : "") << list[i].key << "=" << list[i].value;
    };
    const auto &w = m->workspace;
    o << "rev " << w.workspace_rev << " active " << w.active_space_id.value
      << "\n";
    for (auto &s : w.spaces) {
      o << "space " << s.space_id.value << " \"" << s.name << "\" cwd=\""
        << s.cwd << "\" tab=" << s.active_tab_id.value << " order=";
      for (size_t i = 0; i < s.tab_order.size(); i++)
        o << (i ? "," : "") << s.tab_order[i].value;
      labels(s.labels);
      o << " meta=" << s.meta_json << "\n";
    }
    for (auto &t : w.tabs) {
      o << "tab " << t.tab_id.value << " space=" << t.space_id.value << " \""
        << t.title << "\" pinned=" << t.pinned << " leaf=" << t.active_leaf;
      labels(t.labels);
      o << " meta=" << t.meta_json << "\n";
      for (size_t i = 0; i < t.nodes.size(); i++) {
        auto &n = t.nodes[i];
        o << " " << i;
        if (n.is_split) {
          o << " split " << (n.vertical ? "v" : "h") << " " << n.ratio_milli
            << " " << n.first << " " << n.second << "\n";
          continue;
        }
        o << (n.kind == PaneKind::Terminal
                  ? " terminal"
                  : n.kind == PaneKind::Editor ? " editor" : " custom")
          << " session=" << n.session_id.value
          << " buffer=" << n.buffer_id.value << " name=\"" << n.pane_name
          << "\" keep=" << n.keep.enabled << " tpl=\"" << n.keep.template_name
          << "\" cwd=\"" << n.keep.cwd << "\" argv=";
        for (size_t a = 0; a < n.keep.argv.size(); a++)
          o << (a ? "|" : "") << n.keep.argv[a];
        o << " harness=\"" << n.keep.harness << "\" ext=\""
          << n.keep.external_session_id << "\"\n";
      }
    }
    return copy_out(o.str(), out, cap);
  });
}

// Traffic a passive companion must ignore: editor keystrokes, a terminal
// frame, a bell, and a frame whose opcode no build knows yet.
GX_API int gx_mock_push_noise(void *handle, int repeats) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    for (int i = 0; i < repeats; i++) {
      // A keystroke and its undo: the text ends up unchanged.
      if (auto *b = find_buffer(*m, 1))
        broadcast(*m, i % 2 ? edit(*m, *b, 0, 1, "", false)
                            : edit(*m, *b, 0, 0, "x", false));
      TerminalFrame frame;
      frame.session_id = SessionId{1};
      frame.generation = Generation{uint64_t(2 + i)};
      frame.cols = 120;
      frame.rows = 40;
      broadcast(*m, frame);
      broadcast(*m, TerminalSignal{SessionId{1}, Generation{2}, SignalKind::Bell,
                                   {}, "", ""});
      Bytes unknown = {0, 0, 0, 10, 0xff, 0xfe, 0, 0, 0, 0, 0, 0, 0, 0};
      for (auto &p : m->peers)
        if (p.ready)
          send_all(*m, p, unknown);
    }
    return 0;
  });
}

// Types one character at the start of a buffer, the way the side2 GUI would.
GX_API int gx_mock_edit_buffer(void *handle, uint64_t buffer_id, int dirty) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    if (auto *b = find_buffer(*m, buffer_id))
      broadcast(*m, edit(*m, *b, 0, 0, "y", dirty != 0));
    return 0;
  });
}

// Reviewer fixtures. Offsets are byte offsets into the buffer's UTF-8 text.

GX_API int gx_mock_add_buffer(void *handle, const char *path, const char *text) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    uint64_t id = 1;
    for (auto &b : m->buffers)
      id = std::max(id, b.buffer_id.value + 1);
    m->buffers.push_back({BufferId{id}, path, BufferRev{1}, false});
    m->texts[id] = text;
    return int(id);
  });
}

// Removes a buffer without telling anyone, as a BufferClose from the GUI does.
GX_API int gx_mock_close_buffer(void *handle, uint64_t buffer_id) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    std::erase_if(m->buffers,
                  [&](auto &b) { return b.buffer_id.value == buffer_id; });
    m->texts.erase(buffer_id);
    m->pending.erase(buffer_id);
    return 0;
  });
}

// Adds one hunk. PROPOSAL_ID 0 starts a new proposal named LABEL. Returns the
// proposal id; the hunk's index is its position in the proposal.
GX_API int gx_mock_propose(void *handle, uint64_t buffer_id, uint64_t proposal_id,
                           const char *label, uint64_t start, uint64_t end,
                           const char *replacement) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    if (!find_buffer(*m, buffer_id))
      return -1;
    auto &list = m->pending[buffer_id];
    ProposalCreated *target = nullptr;
    for (auto &p : list)
      if (p.proposal_id == proposal_id)
        target = &p;
    if (!target) {
      if (proposal_id)
        return -1;
      list.push_back({++m->next_proposal, label, {}});
      target = &list.back();
    }
    uint32_t index = 0;
    for (auto &h : target->hunks)
      index = std::max(index, h.index + 1);
    target->hunks.push_back({start, end, replacement, index});
    broadcast(*m, ProposalsUpdated{listing(*m, buffer_id)});
    return int(target->proposal_id);
  });
}

// An edit made in the side2 GUI while a review is open.
GX_API int gx_mock_edit_text(void *handle, uint64_t buffer_id, uint64_t start,
                             uint64_t end, const char *replacement) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto *b = find_buffer(*m, buffer_id);
    if (!b)
      return -1;
    bool had = !m->pending[buffer_id].empty();
    broadcast(*m, edit(*m, *b, start, end, replacement, true));
    if (had)
      broadcast(*m, ProposalsUpdated{listing(*m, buffer_id)});
    return int(b->buffer_rev.value);
  });
}

// SEVERITY 0 clears the buffer's diagnostics. Lines and columns are 1-based;
// columns count characters, as side2d reports them.
GX_API int gx_mock_diagnose(void *handle, uint64_t buffer_id, uint32_t line,
                            uint32_t col, uint32_t end_line, uint32_t end_col,
                            uint32_t severity, const char *message) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto &items = m->diagnostics[buffer_id];
    if (severity)
      items.push_back({line, col, end_line, end_col, severity, message});
    else
      items.clear();
    broadcast(*m, BufferDiagnostics{BufferId{buffer_id}, items});
    return int(items.size());
  });
}

// An empty TEXT clears the note on LINE.
GX_API int gx_mock_annotate(void *handle, uint64_t buffer_id, uint32_t line,
                            const char *text) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto &items = m->notes[buffer_id];
    std::erase_if(items, [&](auto &v) { return v.line == line; });
    if (text && *text)
      items.push_back({line, text});
    broadcast(*m, AnnotationsUpdated{BufferId{buffer_id}, items});
    return int(items.size());
  });
}

int copy_out(const std::string &s, char *out, uint32_t cap) {
  if (s.size() + 1 > cap)
    return -1;
  memcpy(out, s.c_str(), s.size() + 1);
  return int(s.size());
}

GX_API int gx_mock_buffer_text(void *handle, uint64_t buffer_id, char *out,
                               uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  auto it = m->texts.find(buffer_id);
  return it == m->texts.end() ? -1 : copy_out(it->second, out, cap);
}

GX_API int gx_mock_buffer_rev(void *handle, uint64_t buffer_id) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  auto *b = find_buffer(*m, buffer_id);
  return b ? int(b->buffer_rev.value) : -1;
}

GX_API int gx_mock_last_paste(void *handle, char *out, uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return copy_out(m->last_paste, out, cap);
}

// --- Terminals ---------------------------------------------------------------

// A program in the terminal prints UTF8 (text and the escapes listed above).
// Attached clients get one frame with the rows that changed. Returns the
// terminal's generation.
GX_API int gx_mock_term_write(void *handle, uint64_t sid, const char *utf8) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto *t = find_term(*m, sid);
    if (!t || !utf8)
      return -1;
    t->write(utf8);
    emit_frame(*m, *t);
    return int(t->generation);
  });
}

// COUNT steps of a deterministic program: each rewrites the cursor line in a
// new colour and sends one frame; every sixteenth also starts a new line.
GX_API int gx_mock_term_script(void *handle, uint64_t sid, int count) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto *t = find_term(*m, sid);
    if (!t)
      return -1;
    for (int i = 0; i < count; i++) {
      script_step(*t);
      emit_frame(*m, *t);
    }
    return int(t->generation);
  });
}

// Another side2 client resizes the terminal: attached clients get a full frame.
GX_API int gx_mock_term_reset(void *handle, uint64_t sid, uint32_t cols,
                              uint32_t rows) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    std::lock_guard lock(m->mu);
    auto *t = find_term(*m, sid);
    if (!t || !valid_size(cols, rows))
      return -1;
    t->size(uint16_t(cols), uint16_t(rows));
    emit_frame(*m, *t);
    return int(t->generation);
  });
}

// Lines of scrollback the terminal holds.
GX_API int gx_mock_term_history(void *handle, uint64_t sid) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  auto *t = find_term(*m, sid);
  return t ? int(t->history.size()) : -1;
}

// How many clients are attached to the terminal.
GX_API int gx_mock_term_attached(void *handle, uint64_t sid) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  int n = 0;
  for (auto &p : m->peers)
    n += int(p.attached.count(sid));
  return n;
}

// Every key event so far as "key:mods:utf8;" and every TerminalInputBytes
// payload, concatenated.
GX_API int gx_mock_key_log(void *handle, char *out, uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return copy_out(m->key_log, out, cap);
}
GX_API int gx_mock_input_log(void *handle, char *out, uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return copy_out(m->input_log, out, cap);
}
GX_API int gx_mock_last_terminal_argv(void *handle, char *out, uint32_t cap) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return copy_out(m->last_terminal_argv, out, cap);
}

// A wake callback for tests: USER points at a counter, which it increments.
// Test rendezvous: signal entry on one pipe and stay in the callback until released.
GX_API void gx_mock_blocking_wake(void *user) {
  auto *fds = static_cast<int *>(user);
  char b = 1;
  while (write(fds[0], &b, 1) < 0 && errno == EINTR) {}
  while (read(fds[1], &b, 1) < 0 && errno == EINTR) {}
}

GX_API void gx_mock_wake_probe(void *user) {
  if (user)
    static_cast<std::atomic<uint64_t> *>(user)->fetch_add(1);
}

// Append one JSONL line to PATH's transcript and push a TranscriptUpdate to
// every connected peer currently watching PATH. Returns the new file size, or -1.
GX_API int gx_mock_push_transcript(void *handle, const char *path,
                                   const char *jsonl_line) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    if (!m || !path || !*path || !jsonl_line)
      return -1;
    std::lock_guard lock(m->mu);
    std::string key(path);
    std::string chunk(jsonl_line);
    if (!chunk.empty() && chunk.back() != '\n')
      chunk.push_back('\n');
    auto &all = m->transcripts[key];
    all += chunk;
    const uint64_t size = all.size();
    auto bytes = encode({{}, TranscriptUpdate{key, chunk, size, size, false}});
    for (auto &p : m->peers)
      if (p.ready && p.watched_transcripts.count(key))
        send_all(*m, p, bytes);
    return int(size);
  });
}

// Register an image payload served by ImageFetch for PATH.
GX_API int gx_mock_set_image(void *handle, const char *path,
                             const uint8_t *bytes, uint32_t len,
                             const char *mime) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    if (!m || !path || !*path || (!bytes && len))
      return -1;
    std::lock_guard lock(m->mu);
    ImageData img;
    img.path = path;
    img.mime_type = (mime && *mime) ? mime : "image/png";
    if (len)
      img.bytes.assign(reinterpret_cast<const char *>(bytes), len);
    img.mtime_ms = 1700000000000ULL;
    m->images[img.path] = std::move(img);
    return 0;
  });
}

// Register a FleetMesh peer on HANDLE backed by TARGET_SOCKET_PATH (another
// Mock's Unix socket) and broadcast FleetPeerUpdated to connected clients.
GX_API int gx_mock_add_fleet_peer(void *handle, const char *id,
                                  const char *label, const char *ssh,
                                  uint32_t rtt_ms,
                                  const char *target_socket_path) {
  return guarded([&] {
    auto *m = static_cast<Mock *>(handle);
    if (!m || !id || !*id)
      return -1;
    std::lock_guard lock(m->mu);
    FleetPeerInfo info;
    info.id = id;
    info.label = (label && *label) ? label : id;
    info.ssh = (ssh && *ssh) ? ssh : id;
    info.state = (target_socket_path && *target_socket_path)
                     ? FleetPeerState::Connected
                     : FleetPeerState::Disconnected;
    info.active_target = info.ssh;
    info.transport = "ssh";
    info.rtt_ms = rtt_ms;
    info.protocol_version = m->welcome_version;
    info.capabilities = WireCapCompactFrames | WireCapEventReplay |
                        WireCapTranscriptPush | WireCapFleetMesh |
                        WireCapHeartbeat | WireCapImageFetch |
                        WireCapTerminalRename;
    m->fleet_peers[info.id] = info;
    if (target_socket_path && *target_socket_path)
      m->fleet_target_paths[info.id] = target_socket_path;
    else
      m->fleet_target_paths.erase(info.id);
    broadcast(*m, FleetPeerUpdated{info});
    return 0;
  });
}
