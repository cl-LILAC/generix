// libgenerix_side2_mock.so: a deterministic stand-in for side2d, for tests.
//
// It listens on a caller-supplied Unix socket and speaks the real binary wire
// format through side2's own shared/protocol.cpp. Tests drive it through the
// gx_mock_* calls below. It answers the read-only requests a passive client
// may send, plus the four a user action may cause (PromptAnswer,
// BufferResolveHunk, TerminalPaste, BufferOpen), and counts everything else as
// unexpected. Buffers, proposals and edits follow side2d's store semantics.
#include "shared/protocol.hpp"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <cstring>
#include <map>
#include <mutex>
#include <poll.h>
#include <pthread.h>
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

struct Peer {
  int fd{-1};
  bool ready{};
  Bytes incoming;
};

struct Mock {
  std::string path;
  uint16_t welcome_version{};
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
  uint64_t counters[32]{};
  std::string last_client_name, last_answer_key, last_paste;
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
}

void send_all(int fd, const Bytes &b) {
  size_t pos = 0;
  while (pos < b.size()) {
    ssize_t n = send(fd, b.data() + pos, b.size() - pos, MSG_NOSIGNAL);
    if (n < 0 && errno == EINTR)
      continue;
    if (n <= 0)
      return;
    pos += size_t(n);
  }
}
void broadcast(Mock &m, const Message &msg) {
  auto bytes = encode({{}, msg});
  for (auto &p : m.peers)
    if (p.ready)
      send_all(p.fd, bytes);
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
        return Ack{};
      }
    return ErrorResponse{ErrorCode::Missing, "unknown terminal"};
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
      send_all(peer.fd,
               encode({packet.request_id, respond(m, peer, packet.message)}));
    }
  } catch (...) {
    return false;
  }
  peer.incoming.erase(peer.incoming.begin(), peer.incoming.begin() + pos);
  return true;
}

void *thread_main(void *arg) {
  auto &m = *static_cast<Mock *>(arg);
  while (!m.stop.load()) {
    std::vector<pollfd> fds;
    {
      std::lock_guard lock(m.mu);
      fds.push_back({m.wake_fd, POLLIN, 0});
      fds.push_back({m.listener, POLLIN, 0});
      for (auto &p : m.peers)
        fds.push_back({p.fd, POLLIN, 0});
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
      int fd = accept4(m.listener, nullptr, nullptr, SOCK_CLOEXEC);
      if (fd >= 0) {
        m.peers.push_back({fd, false, {}});
        m.counters[Clients]++;
      }
    }
    for (size_t i = 2; i < fds.size(); i++) {
      if (!fds[i].revents)
        continue;
      for (auto it = m.peers.begin(); it != m.peers.end(); ++it)
        if (it->fd == fds[i].fd) {
          if (!service(m, *it)) {
            close(it->fd);
            m.peers.erase(it);
          }
          break;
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
    m->welcome_version = uint16_t(welcome_version);
    m->daemon = DaemonId{daemon_id};
    seed(*m);
    sockaddr_un a{};
    a.sun_family = AF_UNIX;
    if (m->path.empty() || m->path.size() >= sizeof(a.sun_path))
      throw 1;
    memcpy(a.sun_path, m->path.data(), m->path.size());
    unlink(m->path.c_str());
    m->listener = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
    m->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (m->listener < 0 || m->wake_fd < 0 ||
        bind(m->listener, reinterpret_cast<sockaddr *>(&a), sizeof a) != 0 ||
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
  for (auto &p : m->peers)
    close(p.fd);
  close(m->listener);
  close(m->wake_fd);
  unlink(m->path.c_str());
  delete m;
}

// Simulates side2d dropping a slow client (the 24 MiB queue limit).
GX_API int gx_mock_drop_clients(void *handle) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  int n = int(m->peers.size());
  for (auto &p : m->peers)
    close(p.fd);
  m->peers.clear();
  wake(*m);
  return n;
}

GX_API uint64_t gx_mock_counter(void *handle, int which) {
  auto *m = static_cast<Mock *>(handle);
  std::lock_guard lock(m->mu);
  return which >= 0 && which < 32 ? m->counters[which] : 0;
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
          send_all(p.fd, unknown);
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

static int copy_out(const std::string &s, char *out, uint32_t cap) {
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
