// libgenerix_side2.so: side2d companion client for the Generix compositor.
//
// The wire codec is side2's own shared/protocol.cpp, compiled in from
// $(SIDE2_DIR). Opcodes are positions in side2's Message variant, so a
// rebuild against a newer side2 tree is the whole upgrade path.
//
// Threading contract:
//   * One plain pthread per client owns the socket. It never calls into
//     Lisp and runs with every signal blocked.
//   * It publishes self-contained, malloc'd event records into a
//     single-producer single-consumer ring and bumps one process-wide
//     atomic counter. The compositor thread reads that counter through
//     gx_side2_pending_ptr() and drains with next_event/pop_event.
//   * Attached terminals bypass the ring: their frames go into off-heap cell
//     grids that the compositor thread paints from (see "Terminals" below).
//   * No C++ exception crosses an extern "C" boundary.
//
// What the companion may send. Read-only requests are issued by the I/O
// thread on its own: the workspace snapshot, the proposals of every buffer,
// text, highlights, diagnostics and annotations of the buffers the consumer
// watches, and for the terminals it attaches TerminalAttach, TerminalDetach
// and TerminalScrollbackRead. Attaching only subscribes this client to
// frames: it never changes a terminal's size. The requests that do change
// daemon state are only ever sent by an explicit gx_side2_* call made for a
// user action: PromptAnswer, BufferResolveHunk, TerminalPaste, BufferOpen,
// TerminalKeyEvent, TerminalInputBytes and TerminalResize, and the workspace
// edits SpaceCreate, SpaceUpdate, SpaceSelect, TabCreate, TabUpdate, TabClose,
// TabSelect, TerminalCreate and TerminalRename (see "Spaces, tabs and split
// layouts"). It never publishes EditorContext.
//
// Event records are little-endian and independent of side2's wire layout:
//   u32 kind, u32 flags, u64 request_id, body...
// Strings are u32 byte length followed by UTF-8 bytes.
#include "shared/protocol.hpp"
#include "side2_term_painter.hpp"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <condition_variable>
#include <climits>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <string>
#include <sys/eventfd.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <type_traits>
#include <unistd.h>
#include <vector>

#define GX_API extern "C" __attribute__((visibility("default")))

namespace {
using namespace side2;
using namespace generix::terminal;

constexpr uint32_t abi_version = 5;
// The protocol revision this shim speaks: Hello announces it. side2d answers
// with its own revision, which may be newer: revisions only append messages
// and a daemon keeps serving older clients, so anything at or above ours is
// accepted (wire v5 welcomes every client with 5). Features a newer revision
// adds stay off until a client negotiates them, which this shim never does.
constexpr uint16_t built_revision = config_server_revision;
constexpr uint64_t internal_bit = uint64_t(1) << 63;
constexpr size_t ring_slots = 1024;
constexpr int handshake_timeout_ms = 6000;
// A watched buffer's highlights are re-read this long after its last edit.
constexpr int highlight_debounce_ms = 150;
// Buffer text above this size is reported, not copied.
constexpr size_t text_cap = size_t(4) << 20;
constexpr size_t paste_cap = size_t(1) << 20; // side2d's own paste limit
// Internal request ids of per-buffer and per-terminal requests:
// internal_bit | tag << 48 | buffer or session id.
constexpr uint64_t fetch_shift = 48;
constexpr uint64_t fetch_id_mask = (uint64_t(1) << fetch_shift) - 1;
enum FetchTag : uint64_t {
  FetchText = 1,
  FetchHighlights = 2,
  FetchProposals = 3,
  FetchDiagnostics = 4,
  FetchAnnotations = 5,
  FetchTermAttach = 6,
  FetchTermDetach = 7,
  FetchTermInput = 8, // a key, bytes or a resize: only a refusal is news
  FetchTermHistory = 9,
};

enum EventKind : uint32_t {
  EvState = 1,
  EvTerminals = 2,
  EvBuffers = 3,
  EvWorkspace = 4,
  EvAgents = 5,
  EvPrompts = 6,
  EvPromptResult = 7,
  EvTerminalStatus = 8,
  EvBuffer = 9,
  EvError = 10,
  EvAck = 11,
  EvSynced = 12,
  EvReply = 13,
  EvBufferText = 14,
  EvBufferDelta = 15,
  EvHighlights = 16,
  EvProposals = 17,
  EvDiagnostics = 18,
  EvAnnotations = 19,
  // The reply that names what a request made or changed: u32 what (1 Space,
  // 2 Tab, 3 terminal), u64 id.
  EvObject = 20,
  EvOverflow = 21,
  EvTranscriptPath = 22,
  EvTranscriptChunk = 23,
  EvTranscriptUpdate = 24,
  EvFleetPeers = 25,
  EvImageData = 26,
  EvCapabilities = 27,
};
constexpr uint64_t internal_fleet_bind = 10;
constexpr uint64_t internal_negotiate = 11;
constexpr uint64_t internal_ping = 12;
constexpr uint64_t internal_fleet_list = 13;
constexpr int64_t heartbeat_idle_ms = 10000;
constexpr int64_t heartbeat_timeout_ms = 15000;
constexpr size_t image_fetch_max_cap = size_t(8) << 20;
enum ConnState : uint32_t {
  Disconnected = 0,
  Connecting = 1,
  Connected = 2,
  VersionMismatch = 3,
  Closed = 4,
};
constexpr uint32_t flag_full = 1; // a listing that replaces its set
constexpr uint32_t flag_truncated = 2; // buffer text withheld: over text_cap
constexpr uint32_t flag_missing = 4;   // side2d no longer has this buffer
// gx_side2_open flags.
constexpr uint32_t open_minimal = 1; // hydrate with WorkspaceGet + AgentStatusList only

std::atomic<uint32_t> g_pending{0};
static_assert(sizeof(std::atomic<uint32_t>) == sizeof(uint32_t));
static_assert(std::atomic<uint32_t>::is_always_lock_free);

// Called from an I/O thread whenever it has queued something for the
// consumer. It must be plain C that is safe on a foreign thread with every
// signal blocked (writing to an eventfd, say); never a Lisp callback.
typedef void (*gx_wake_fn)(void *);
std::mutex g_wake_mu;
struct WakeTarget {
  gx_wake_fn cb{};
  void *user{};
  unsigned active{};
  bool replacing{};
};
WakeTarget g_wake;
std::mutex g_wake_setter;
std::condition_variable g_wake_drained;

struct Ev {
  std::vector<uint8_t> b;
  bool control;
  Ev(uint32_t kind, uint32_t flags, uint64_t req)
      : control(req || kind == EvState || kind == EvSynced || kind == EvOverflow) {
    u32(kind);
    u32(flags);
    u64(req);
  }
  void u8(uint8_t v) { b.push_back(v); }
  void u32(uint32_t v) {
    for (int i = 0; i < 4; i++)
      b.push_back(uint8_t(v >> (8 * i)));
  }
  void u64(uint64_t v) {
    for (int i = 0; i < 8; i++)
      b.push_back(uint8_t(v >> (8 * i)));
  }
  void str(const std::string &s) {
    u32(uint32_t(s.size()));
    b.insert(b.end(), s.begin(), s.end());
  }
};

void put_agent(Ev &e, const AgentStatusUpdate &a) {
  e.u64(a.session_id.value);
  e.u32(uint32_t(a.state));
  e.u64(a.seq);
  e.str(a.harness);
  e.str(a.detail);
  e.str(a.source);
  e.str(a.external_session_id);
}
void put_prompt(Ev &e, const PromptOpened &p) {
  e.u64(p.daemon_id.value);
  e.u64(p.session_id.value);
  e.u64(p.prompt_id);
  e.u64(p.prompt_epoch);
  e.str(p.question);
  e.u32(uint32_t(p.options.size()));
  for (auto &o : p.options)
    e.str(o);
}
void put_labels(Ev &e, const std::vector<Label> &labels) {
  e.u32(uint32_t(labels.size()));
  for (auto &l : labels) {
    e.str(l.key);
    e.str(l.value);
  }
}
void put_workspace(Ev &e, const WorkspaceState &w) {
  e.u64(w.workspace_rev);
  e.u64(w.active_space_id.value);
  e.u32(uint32_t(w.spaces.size()));
  for (auto &s : w.spaces) {
    e.u64(s.space_id.value);
    e.u64(s.active_tab_id.value);
    e.str(s.name);
    e.str(s.cwd);
    e.u32(uint32_t(s.tab_order.size()));
    for (auto t : s.tab_order)
      e.u64(t.value);
    put_labels(e, s.labels);
  }
  e.u32(uint32_t(w.tabs.size()));
  for (auto &t : w.tabs) {
    e.u64(t.tab_id.value);
    e.u64(t.space_id.value);
    e.str(t.title);
    e.u8(t.pinned);
    e.u32(t.active_leaf);
    put_labels(e, t.labels);
    e.u32(uint32_t(t.nodes.size()));
    for (auto &n : t.nodes) {
      e.u8(n.is_split);
      e.u8(n.vertical);
      e.u32(n.ratio_milli);
      e.u32(n.first);
      e.u32(n.second);
      e.u8(uint8_t(n.kind));
      e.u64(n.session_id.value);
      e.u64(n.buffer_id.value);
      e.str(n.pane_name);
      e.str(n.keep.harness);
      e.str(n.keep.external_session_id);
      e.str(n.keep.cwd);
    }
  }
}
void put_terminals(Ev &e, const std::vector<TerminalSummary> &list) {
  e.u32(uint32_t(list.size()));
  for (auto &t : list) {
    e.u64(t.session_id.value);
    e.u32(t.cols);
    e.u32(t.rows);
    e.u8(t.alive);
    e.u32(uint32_t(t.exit_status));
  }
}
void put_buffers(Ev &e, const std::vector<BufferSummary> &list) {
  e.u32(uint32_t(list.size()));
  for (auto &b : list) {
    e.u64(b.buffer_id.value);
    e.u64(b.buffer_rev.value);
    e.u8(b.dirty);
    e.str(b.path);
  }
}
void put_proposals(Ev &e, const ProposalListing &l) {
  e.u64(l.buffer_id.value);
  e.u32(uint32_t(l.proposals.size()));
  for (auto &p : l.proposals) {
    e.u64(p.proposal_id);
    e.str(p.label);
    e.u32(uint32_t(p.hunks.size()));
    for (auto &h : p.hunks) {
      e.u64(h.start_byte);
      e.u64(h.end_byte);
      e.u32(h.index);
      e.str(h.replacement_utf8);
    }
  }
}
Ev state_event(ConnState state, uint32_t flags, uint32_t attempt,
               uint32_t retry_ms, uint64_t daemon, uint32_t version,
               const std::string &message) {
  Ev e(EvState, flags, 0);
  e.u32(state);
  e.u32(attempt);
  e.u32(retry_ms);
  e.u32(version);
  e.u64(daemon);
  e.str(message);
  return e;
}

// Translate one daemon message. Returns nothing for traffic the companion
// ignores (frames of terminals it is not attached to, editor navigation,
// config sync...).
// WATCHED names the buffers whose edits and diagnostics the consumer wants;
// null means every buffer. SOLICITED marks the reply to one of our own reads.
std::optional<Ev> translate(const Packet &p, std::map<uint64_t, bool> &dirty,
                            const std::set<uint64_t> *watched, bool solicited) {
  uint64_t req = p.request_id.value;
  auto wanted = [&](BufferId id) {
    return solicited || req || !watched || watched->count(id.value);
  };
  return std::visit(
      [&](const auto &m) -> std::optional<Ev> {
        using T = std::decay_t<decltype(m)>;
        if constexpr (std::is_same_v<T, WorkspaceState>) {
          Ev e(EvWorkspace, flag_full, req);
          put_workspace(e, m);
          return e;
        } else if constexpr (std::is_same_v<T, WorkspaceStateUpdated>) {
          Ev e(EvWorkspace, flag_full, req);
          put_workspace(e, m.state);
          return e;
        } else if constexpr (std::is_same_v<T, AgentStatusUpdate>) {
          Ev e(EvAgents, 0, req);
          e.u32(1);
          put_agent(e, m);
          return e;
        } else if constexpr (std::is_same_v<T, AgentStatusListing>) {
          Ev e(EvAgents, flag_full, req);
          e.u32(uint32_t(m.items.size()));
          for (auto &a : m.items)
            put_agent(e, a);
          return e;
        } else if constexpr (std::is_same_v<T, PromptOpened>) {
          Ev e(EvPrompts, 0, req);
          e.u32(1);
          put_prompt(e, m);
          return e;
        } else if constexpr (std::is_same_v<T, PromptListing>) {
          Ev e(EvPrompts, flag_full, req);
          e.u32(uint32_t(m.prompts.size()));
          for (auto &q : m.prompts)
            put_prompt(e, q);
          return e;
        } else if constexpr (std::is_same_v<T, PromptResult>) {
          Ev e(EvPromptResult, 0, req);
          e.u64(m.prompt_id);
          e.u64(m.prompt_epoch);
          e.u32(uint32_t(m.option_index));
          e.str(m.status);
          return e;
        } else if constexpr (std::is_same_v<T, TerminalStatusUpdate>) {
          Ev e(EvTerminalStatus, 0, req);
          e.u64(m.session_id.value);
          e.u8(m.attention);
          e.u8(m.unread);
          e.u8(m.alive);
          e.u32(uint32_t(m.exit_status));
          return e;
        } else if constexpr (std::is_same_v<T, TerminalExited>) {
          Ev e(EvTerminalStatus, 0, req);
          e.u64(m.session_id.value);
          e.u8(0);
          e.u8(0);
          e.u8(0);
          e.u32(uint32_t(m.exit_code));
          return e;
        } else if constexpr (std::is_same_v<T, TerminalListing>) {
          Ev e(EvTerminals, flag_full, req);
          put_terminals(e, m.terminals);
          return e;
        } else if constexpr (std::is_same_v<T, BufferListing>) {
          dirty.clear();
          for (auto &b : m.buffers)
            dirty[b.buffer_id.value] = b.dirty;
          Ev e(EvBuffers, flag_full, req);
          put_buffers(e, m.buffers);
          return e;
        } else if constexpr (std::is_same_v<T, BufferSnapshot>) {
          dirty[m.buffer_id.value] = m.dirty;
          bool big = m.text.size() > text_cap;
          Ev e(EvBufferText, big ? flag_truncated : 0, req);
          e.u64(m.buffer_id.value);
          e.u64(m.buffer_rev.value);
          e.u8(m.dirty);
          e.u64(m.cursor_byte_offset);
          e.str(m.path);
          e.str(big ? std::string() : m.text);
          return e;
        } else if constexpr (std::is_same_v<T, BufferHighlights>) {
          Ev e(EvHighlights, flag_full, req);
          e.u64(m.buffer_id.value);
          e.u64(m.buffer_rev.value);
          e.u32(uint32_t(m.spans.size()));
          for (auto &s : m.spans) {
            e.u32(s.start_byte);
            e.u32(s.end_byte);
            e.u8(uint8_t(s.kind));
          }
          return e;
        } else if constexpr (std::is_same_v<T, ProposalListing>) {
          Ev e(EvProposals, flag_full, req);
          put_proposals(e, m);
          return e;
        } else if constexpr (std::is_same_v<T, ProposalsUpdated>) {
          Ev e(EvProposals, flag_full, req);
          put_proposals(e, m.listing);
          return e;
        } else if constexpr (std::is_same_v<T, BufferDiagnostics>) {
          // A language server republishes on every edit of any buffer.
          if (!wanted(m.buffer_id))
            return std::nullopt;
          Ev e(EvDiagnostics, flag_full, req);
          e.u64(m.buffer_id.value);
          e.u32(uint32_t(m.items.size()));
          for (auto &d : m.items) {
            e.u32(d.line);
            e.u32(d.col);
            e.u32(d.end_line);
            e.u32(d.end_col);
            e.u32(d.severity);
            e.str(d.message);
          }
          return e;
        } else if constexpr (std::is_same_v<T, AnnotationsUpdated>) {
          if (!wanted(m.buffer_id))
            return std::nullopt;
          Ev e(EvAnnotations, flag_full, req);
          e.u64(m.buffer_id.value);
          e.u32(uint32_t(m.items.size()));
          for (auto &a : m.items) {
            e.u32(a.line);
            e.str(a.text);
          }
          return e;
        } else if constexpr (std::is_same_v<T, BufferUpdated>) {
          if (!watched || watched->count(m.buffer_id.value)) {
            // A watched buffer gets the edit itself.
            dirty[m.buffer_id.value] = m.dirty;
            Ev e(EvBufferDelta, 0, req);
            e.u64(m.buffer_id.value);
            e.u64(m.buffer_rev.value);
            e.u8(m.dirty);
            e.u64(m.start_byte);
            e.u64(m.end_byte);
            e.str(m.replacement_utf8);
            return e;
          }
          // Every keystroke in the side2 GUI is broadcast. Only a change of
          // the dirty flag, or a buffer we have not seen, is news here.
          auto it = dirty.find(m.buffer_id.value);
          if (it != dirty.end() && it->second == m.dirty)
            return std::nullopt;
          dirty[m.buffer_id.value] = m.dirty;
          Ev e(EvBuffer, 0, req);
          e.u64(m.buffer_id.value);
          e.u64(m.buffer_rev.value);
          e.u8(m.dirty);
          return e;
        } else if constexpr (std::is_same_v<T, ErrorResponse>) {
          Ev e(EvError, 0, req);
          e.u32(uint32_t(m.code));
          e.str(m.message);
          return e;
        } else if constexpr (std::is_same_v<T, Ack>) {
          return Ev(EvAck, 0, req);
        } else if constexpr (std::is_same_v<T, SpaceState> ||
                             std::is_same_v<T, TabState> ||
                             std::is_same_v<T, TerminalCreated>) {
          // Replies to SpaceCreate/SpaceUpdate/TabSelect, TabCreate/TabUpdate
          // and TerminalCreate. The workspace itself follows as a push.
          if (!req)
            return std::nullopt;
          Ev e(EvObject, 0, req);
          if constexpr (std::is_same_v<T, SpaceState>) {
            e.u32(1);
            e.u64(m.space_id.value);
          } else if constexpr (std::is_same_v<T, TabState>) {
            e.u32(2);
            e.u64(m.tab_id.value);
          } else {
            e.u32(3);
            e.u64(m.session_id.value);
          }
          return e;
        } else if constexpr (std::is_same_v<T, TranscriptPath>) {
          Ev e(EvTranscriptPath, 0, req);
          e.str(m.path);
          e.str(m.harness);
          e.str(m.external_session_id);
          return e;
        } else if constexpr (std::is_same_v<T, TranscriptChunk>) {
          Ev e(EvTranscriptChunk, m.truncated ? flag_truncated : 0, req);
          e.u64(m.next_offset);
          e.u64(m.file_size);
          e.str(m.data);
          return e;
        } else if constexpr (std::is_same_v<T, TranscriptUpdate>) {
          Ev e(EvTranscriptUpdate, m.truncated ? flag_truncated : 0, req);
          e.u64(m.next_offset);
          e.u64(m.file_size);
          e.str(m.path);
          e.str(m.data);
          return e;
        } else if constexpr (std::is_same_v<T, FleetPeersListing>) {
          Ev e(EvFleetPeers, flag_full, req);
          e.u32(uint32_t(m.peers.size()));
          for (const auto &peer : m.peers) {
            e.str(peer.id);
            e.str(peer.label);
            e.str(peer.ssh);
            e.u32(uint32_t(peer.state));
            e.str(peer.error);
            e.str(peer.active_target);
            e.str(peer.transport);
            e.u32(peer.rtt_ms);
            e.u64(peer.daemon_id.value);
            e.u32(peer.protocol_version);
            e.u64(peer.capabilities);
          }
          return e;
        } else if constexpr (std::is_same_v<T, FleetPeerUpdated>) {
          Ev e(EvFleetPeers, 0, req);
          e.u32(1);
          const auto &peer = m.peer;
          e.str(peer.id);
          e.str(peer.label);
          e.str(peer.ssh);
          e.u32(uint32_t(peer.state));
          e.str(peer.error);
          e.str(peer.active_target);
          e.str(peer.transport);
          e.u32(peer.rtt_ms);
          e.u64(peer.daemon_id.value);
          e.u32(peer.protocol_version);
          e.u64(peer.capabilities);
          return e;
        } else if constexpr (std::is_same_v<T, ImageData>) {
          Ev e(EvImageData, 0, req);
          e.str(m.path);
          e.str(m.mime_type);
          e.str(m.bytes);
          e.u64(m.mtime_ms);
          return e;
        } else if constexpr (std::is_same_v<T, EventSeqMarker>) {
          return std::nullopt;
        } else {
          if (!req)
            return std::nullopt;
          Ev e(EvReply, 0, req);
          e.u32(uint32_t(p.message.index()));
          return e;
        }
      },
      p.message);
}

int64_t now_ms() {
  return std::chrono::duration_cast<std::chrono::milliseconds>(
             std::chrono::steady_clock::now().time_since_epoch())
      .count();
}

// ---------------------------------------------------------------------------
// Terminals
//
// An attached terminal lives entirely off the Lisp heap. The I/O thread applies
// every TerminalFrame to a cell grid and sets one bit per changed row; the
// compositor thread paints those rows straight into its canvas with
// generix_side2_paint_terminal. Nothing about a frame is turned into an event
// record, so a busy terminal costs the Lisp side one counter read per step.
// ---------------------------------------------------------------------------
constexpr size_t input_cap = 4096; // side2d's own limit for one key event
constexpr uint32_t ghostty_key_max = 175; // GHOSTTY_KEY_PASTE, the last key

// Bumped whenever any terminal's picture or state changes. Process-wide, like
// g_pending, so the consumer can keep one pointer for the life of the image.
std::atomic<uint32_t> g_term_serial{0};

uint32_t pack_color(const Color &c) {
  switch (c.tag) {
  case ColorTag::Palette:
    return col_palette | c.index;
  case ColorTag::RGB:
    return col_rgb | uint32_t(c.r) << 16 | uint32_t(c.g) << 8 | c.b;
  default:
    return 0;
  }
}
GxCell pack_cell(const Cell &c) {
  GxCell g{};
  // A cluster keeps its base and one combining mark or variation selector.
  if (!c.grapheme.empty())
    g.cp = c.grapheme[0];
  if (c.grapheme.size() > 1)
    g.cp2 = c.grapheme[1];
  g.fg = pack_color(c.fg);
  g.bg = pack_color(c.bg);
  g.flags = uint16_t((c.attrs & 31) | (std::min<unsigned>(c.underline, 7) << 5) |
                     ((c.wide & 3) << 8));
  return g;
}

struct Term : TerminalGrid {
  std::mutex mu;
  uint64_t session{};
  uint8_t screen{};
  uint64_t generation{};
  bool sb_known{}, sb_waiting{};
  bool sb_stale{true}; // a frame arrived since: the total may have grown
  uint64_t sb_req_frames{}; // FRAMES when the read in flight was sent
  int64_t want{-1};    // an offset asked for past the known total, or -1
  uint64_t sb_req_start{};
  uint64_t frames{}, full_frames{}, rows_updated{}, input_errors{}, sb_reads{};
  std::string error;
};

void copy_row(GxCell *dst, uint32_t cols, const Row &row) {
  uint32_t n = uint32_t(std::min<size_t>(cols, row.cells.size()));
  for (uint32_t i = 0; i < n; i++)
    dst[i] = pack_cell(row.cells[i]);
  for (uint32_t i = n; i < cols; i++)
    dst[i] = GxCell{};
}

void apply_frame(Term &t, const TerminalFrame &f) {
  std::lock_guard lock(t.mu);
  uint32_t cols = std::min<uint32_t>(f.cols, term_max_cols);
  uint32_t rows = std::min<uint32_t>({f.rows, term_max_rows, 32768 / std::max(1u, cols)});
  if (cols != t.cols || rows != t.rows) {
    t.resize(cols, rows);
    t.offset = std::min<uint64_t>(t.offset, t.sb_total);
  } else if (f.is_full_snapshot) {
    std::fill(t.live.begin(), t.live.end(), GxCell{});
    for (uint32_t y = 0; y < rows; y++)
      t.mark_live_row(y);
  }
  for (auto &row : f.changed)
    if (row.y < rows && cols) {
      copy_row(&t.live[size_t(row.y) * cols], cols, row);
      t.mark_live_row(row.y);
      t.rows_updated++;
    }
  GridCursor cursor{f.cursor.x, f.cursor.y, f.cursor.visible, f.cursor.style};
  if (cursor != t.cursor) {
    t.mark_live_row(t.cursor.y); // where the cursor was
    t.mark_live_row(f.cursor.y);
  }
  t.cursor = cursor;
  t.screen = f.active_screen;
  t.generation = f.generation.value;
  t.state = TermLive;
  t.error.clear();
  t.sb_stale = true;
  t.frames++;
  if (f.is_full_snapshot)
    t.full_frames++;
  g_term_serial.fetch_add(1, std::memory_order_release);
}

// Returns the next history read the view still needs, if any. REFRESH reads
// the window of a scrolled-back view again even when it is loaded: a frame
// arrived, so lines may have moved from the screen into the history.
std::optional<TerminalScrollbackRead> history_request(Term &t,
                                                      bool refresh = false) {
  uint64_t first = 0, count = 0;
  if (t.sb_waiting)
    return std::nullopt;
  if (!t.wants_history(first, count) && !(refresh && t.offset && t.rows))
    return std::nullopt;
  if (!t.cols) return std::nullopt;
  const uint64_t budget = 32768 / t.cols;
  const uint64_t visible = std::min(count, budget);
  const uint64_t margin = std::min<uint64_t>(2 * t.rows, (budget - visible) / 2);
  const uint64_t start = first - std::min(first, margin);
  t.sb_waiting = true;
  t.sb_req_start = start;
  t.sb_req_frames = t.frames;
  return TerminalScrollbackRead{SessionId{t.session},
                                uint32_t(std::min<uint64_t>(start, UINT32_MAX)),
                                uint32_t(std::min<uint64_t>(budget, first - start + visible + 2 * t.rows))};
}

void apply_history(Term &t, const ScrollbackRows &h) {
  t.sb_waiting = false;
  t.sb_known = true;
  t.sb_reads++;
  // Output that arrived while the view was scrolled back pushed lines into the
  // history: move the view with them so it keeps showing the same lines.
  if (t.offset && h.total > t.sb_total)
    t.offset += h.total - t.sb_total;
  t.sb_total = h.total;
  t.sb_stale = t.frames != t.sb_req_frames; // frames that overtook this answer
  if (t.want >= 0) { // a scroll that waited for this total
    t.offset = uint64_t(t.want);
    t.want = -1;
  }
  if (!h.rows.empty() && t.cols) {
    t.sb_start = t.sb_req_start;
    t.sb_rows = uint32_t(std::min<size_t>(h.rows.size(), 32768 / t.cols));
    t.sb.assign(size_t(t.sb_rows) * t.cols, GxCell{});
    for (uint32_t i = 0; i < t.sb_rows; i++)
      copy_row(&t.sb[size_t(i) * t.cols], t.cols, h.rows[i]);
  }
  if (t.sb_start + t.sb_rows > t.sb_total) { // history was cleared meanwhile
    t.sb_rows = 0;
    t.sb.clear();
  }
  t.offset = std::min(t.offset, t.sb_total);
  t.mark_all();
  g_term_serial.fetch_add(1, std::memory_order_release);
}

struct Client {
  std::string path, name, fleet_peer_id;
  int backoff_min_ms, backoff_max_ms;
  uint32_t open_flags{};
  pthread_t thread{};
  bool started{};
  int wake_fd{-1};
  std::atomic<bool> stop{false}, kick{false}, want_refresh{false};
  std::atomic<uint32_t> state{Disconnected};
  std::atomic<uint32_t> daemon_version{0};
  std::atomic<uint64_t> server_caps{0};
  std::atomic<uint32_t> rtt_ms{0};
  std::atomic<uint64_t> connection_generation{0};
  std::atomic<uint64_t> dropped_events{0}, ignored_frames{0},
      unknown_frames{0}, connect_attempts{0};

  // SPSC ring: the I/O thread advances tail, the consumer advances head.
  Bytes ring[ring_slots];
  std::mutex ring_mu;
  std::condition_variable ring_space;
  std::atomic<uint32_t> head{0}, tail{0};
  std::atomic<bool> overflow{false};

  std::mutex out_mu;
  std::deque<Bytes> outgoing;
  // Watch requests from the consumer: (buffer id, on).
  std::deque<std::pair<uint64_t, bool>> watch_ops;
  // Attach and detach requests from the consumer: (session id, on).
  std::deque<std::pair<uint64_t, bool>> term_ops;

  // The attached terminals. The map is shared by both threads; each grid has
  // its own lock, always taken before out_mu.
  std::mutex term_mu;
  std::map<uint64_t, std::shared_ptr<Term>> terms;

  // The daemon's last workspace, whole. A layout edit is built from it so
  // the fields the consumer never sees (keep specs, labels, metadata) go back
  // to side2d exactly as they came.
  std::mutex ws_mu;
  WorkspaceState ws;
  bool ws_known{};

  // Per-client wake callback; the process-wide one applies when unset.
  WakeTarget local_wake;
  std::atomic<uint64_t> wakes{0};

  // I/O thread only.
  int fd{-1};
  Bytes incoming, sending;
  size_t send_pos{};
  std::map<uint64_t, bool> dirty;
  std::set<uint64_t> watched;
  std::map<uint64_t, int64_t> highlight_due; // buffer id -> steady ms
  uint32_t attempt{};
  int sync_waiting{};
  uint64_t daemon_id{};
  uint64_t last_daemon_id{};
  uint64_t last_event_seq{};
  uint64_t ping_nonce{};
  int64_t last_rx_ms{};
  int64_t ping_sent_ms{};
  bool awaiting_fleet_bind{};
  bool ping_in_flight{};
  ConnState last_state{Closed};
  std::string last_message;
  bool news{}; // something was queued for the consumer since the last wake

  std::shared_ptr<Term> find_term(uint64_t session) {
    std::lock_guard lock(term_mu);
    auto it = terms.find(session);
    return it == terms.end() ? nullptr : it->second;
  }
  std::vector<std::shared_ptr<Term>> all_terms() {
    std::lock_guard lock(term_mu);
    std::vector<std::shared_ptr<Term>> out;
    for (auto &[id, t] : terms)
      out.push_back(t);
    return out;
  }
  void notify() {
    if (!news)
      return;
    news = false;
    gx_wake_fn cb;
    void *user;
    WakeTarget *target;
    {
      std::unique_lock lock(g_wake_mu);
      g_wake_drained.wait(lock, [&] {
        return !local_wake.replacing && (local_wake.cb || !g_wake.replacing);
      });
      target = local_wake.cb ? &local_wake : &g_wake;
      cb = target->cb;
      user = target->user;
      if (cb) ++target->active;
    }
    wakes.fetch_add(1);
    if (cb) {
      cb(user);
      std::lock_guard lock(g_wake_mu);
      if (!--target->active) g_wake_drained.notify_all();
    }
  }

  bool publish(Ev &&e) {
    news = true;
    uint32_t t = tail.load(std::memory_order_relaxed);
    uint32_t next = (t + 1) % ring_slots;
    const auto used = (ring_slots + t - head.load(std::memory_order_acquire)) % ring_slots;
    if (!e.control && used >= ring_slots - 32) {
      dropped_events.fetch_add(1);
      if (!overflow.exchange(true)) publish(Ev(EvOverflow, 0, 0));
      return false;
    }
    if (next == head.load(std::memory_order_acquire)) {
      // All reserved slots hold reliable events. Wake the consumer before
      // applying backpressure. Closing also releases this wait.
      notify();
      std::unique_lock lock(ring_mu);
      ring_space.wait(lock, [&]{ return stop.load() || next != head.load(); });
      if (stop.load()) return false;
    }
    ring[t] = std::move(e.b);
    g_pending.fetch_add(1, std::memory_order_release);
    tail.store(next, std::memory_order_release);
    news = true;
    return true;
  }
  void set_state(ConnState s, uint32_t retry_ms, const std::string &message) {
    {
      std::lock_guard lock(out_mu);
      state.store(s);
    }
    // A daemon that stays down retries quietly: one event per distinct cause.
    if (s == last_state && message == last_message)
      return;
    last_state = s;
    last_message = message;
    publish(state_event(s, 0, attempt, retry_ms, daemon_id,
                        daemon_version.load(std::memory_order_relaxed),
                        message));
  }
  void queue_internal(uint64_t id, Message m) {
    std::lock_guard lock(out_mu);
    outgoing.push_back(encode({{internal_bit | id}, std::move(m)}));
  }
  void queue_fetch(FetchTag tag, uint64_t buffer, Message m) {
    if (buffer > fetch_id_mask)
      return;
    queue_internal(uint64_t(tag) << fetch_shift | buffer, std::move(m));
  }
  void fetch_proposals(uint64_t buffer) {
    queue_fetch(FetchProposals, buffer, BufferListProposals{BufferId{buffer}});
  }
  void fetch_highlights(uint64_t buffer) {
    queue_fetch(FetchHighlights, buffer,
                BufferHighlightsRead{BufferId{buffer}, 0, UINT32_MAX});
  }
  // Everything the reviewer shows for one buffer. All of it is read-only.
  void fetch_buffer(uint64_t buffer) {
    queue_fetch(FetchText, buffer, BufferGet{BufferId{buffer}});
    fetch_highlights(buffer);
    fetch_proposals(buffer);
    queue_fetch(FetchDiagnostics, buffer, DiagnosticsRead{BufferId{buffer}});
    queue_fetch(FetchAnnotations, buffer, AnnotationsRead{BufferId{buffer}});
    highlight_due.erase(buffer);
  }
  // After a buffer listing: pending proposals of every buffer, and the
  // watched buffers in full.
  void hydrate_buffers(const std::vector<BufferSummary> &buffers) {
    if (open_flags & open_minimal)
      return;
    size_t n = 0;
    for (auto &b : buffers)
      if (!watched.count(b.buffer_id.value) && n++ < 256)
        fetch_proposals(b.buffer_id.value);
    for (auto id : watched)
      fetch_buffer(id);
  }
  void attach(Term &t) {
    {
      std::lock_guard lock(t.mu);
      if (t.state != TermStale)
        t.state = TermAttaching;
      t.sb_waiting = false;
    }
    // Generation 0 asks for a full picture. Attaching subscribes to frames
    // and nothing else: the terminal keeps whatever size it has.
    queue_fetch(FetchTermAttach, t.session,
                TerminalAttach{SessionId{t.session}, Generation{0}});
  }
  void apply_term_ops() {
    std::deque<std::pair<uint64_t, bool>> ops;
    {
      std::lock_guard lock(out_mu);
      ops.swap(term_ops);
    }
    for (auto &[id, on] : ops) {
      if (!on)
        queue_fetch(FetchTermDetach, id, TerminalDetach{SessionId{id}});
      else if (auto t = find_term(id))
        attach(*t);
    }
  }
  void apply_watch_ops() {
    std::deque<std::pair<uint64_t, bool>> ops;
    {
      std::lock_guard lock(out_mu);
      ops.swap(watch_ops);
    }
    for (auto &[id, on] : ops) {
      if (on) {
        watched.insert(id);
        if (state.load() == Connected)
          fetch_buffer(id); // watching a watched buffer re-reads it
      } else {
        watched.erase(id);
        highlight_due.erase(id);
      }
    }
  }
  void request_snapshot(bool with_lists) {
    queue_internal(2, WorkspaceGet{});
    queue_internal(3, AgentStatusList{});
    sync_waiting = 2;
    if (open_flags & open_minimal)
      return;
    queue_internal(4, PromptsRead{});
    sync_waiting = 3;
    if (with_lists) {
      queue_internal(5, TerminalList{});
      queue_internal(6, BufferList{});
      sync_waiting = 5;
    }
  }
  void drop_connection() {
    {
      std::lock_guard lock(out_mu);
      state.store(Disconnected);
      daemon_version.store(0, std::memory_order_release);
      ++connection_generation;
      outgoing.clear();
      term_ops.clear(); // a new connection attaches every grid again
    }
    if (fd >= 0)
      close(fd);
    fd = -1;
    Bytes{}.swap(incoming);
    Bytes{}.swap(sending);
    send_pos = 0;
    sync_waiting = 0;
    dirty.clear();
    highlight_due.clear();
    {
      std::lock_guard lock(ws_mu);
      ws_known = false;
    }
    // The grids keep their last picture, marked as such, until a reconnect
    // delivers a fresh one.
    for (auto &t : all_terms()) {
      std::lock_guard lock(t->mu);
      if (t->state == TermLive || t->state == TermAttaching)
        t->state = TermStale;
      t->sb_waiting = false;
      t->mark_all();
      g_term_serial.fetch_add(1, std::memory_order_release);
      news = true;
    }
  }
};

struct Failure {
  ConnState state;
  std::string message;
};

void open_socket(Client &c) {
  sockaddr_un a{};
  a.sun_family = AF_UNIX;
  if (c.path.empty() || c.path.size() >= sizeof(a.sun_path))
    throw Failure{Disconnected, "invalid unix socket path"};
  memcpy(a.sun_path, c.path.data(), c.path.size());
  c.fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC | SOCK_NONBLOCK, 0);
  if (c.fd < 0)
    throw Failure{Disconnected, std::string("socket: ") + strerror(errno)};
  if (connect(c.fd, reinterpret_cast<sockaddr *>(&a), sizeof a) != 0)
    throw Failure{Disconnected, std::string("connect: ") + strerror(errno)};
  ucred cred{};
  socklen_t n = sizeof cred;
  if (getsockopt(c.fd, SOL_SOCKET, SO_PEERCRED, &cred, &n) != 0 ||
      cred.uid != geteuid())
    throw Failure{Disconnected, "unexpected daemon uid"};
}

void term_reply(Client &c, uint64_t tag, uint64_t session, const Message &m) {
  auto t = c.find_term(session);
  if (!t)
    return; // detached while the request was in flight
  auto *err = std::get_if<ErrorResponse>(&m);
  c.news = true;
  switch (tag) {
  case FetchTermAttach:
    if (err) {
      std::lock_guard lock(t->mu);
      t->state = TermMissing;
      t->error = err->message;
      t->mark_all();
      g_term_serial.fetch_add(1, std::memory_order_release);
      return;
    }
    if (auto *f = std::get_if<TerminalFrame>(&m))
      apply_frame(*t, *f);
    else if (auto *packed = std::get_if<CompactTerminalFrame>(&m))
      apply_frame(*t, unpack_frame(*packed));
    else
      return;
    {
      // Ask how much history there is: past the end, so no rows come back.
      std::lock_guard lock(t->mu);
      t->sb_waiting = true;
      t->sb_req_start = UINT32_MAX;
      t->sb_req_frames = t->frames;
    }
    c.queue_fetch(FetchTermHistory, session,
                  TerminalScrollbackRead{SessionId{session}, UINT32_MAX, 0});
    return;
  case FetchTermInput:
    if (err) {
      std::lock_guard lock(t->mu);
      t->input_errors++;
      t->error = err->message;
      g_term_serial.fetch_add(1, std::memory_order_release);
    }
    return;
  case FetchTermHistory: {
    std::optional<TerminalScrollbackRead> more;
    {
      std::lock_guard lock(t->mu);
      if (auto *h = std::get_if<ScrollbackRows>(&m)) {
        const uint64_t previous_start = t->sb_req_start;
        const auto previous_total = t->sb_total;
        apply_history(*t, *h);
        // The total moved under the view, or frames overtook the answer.
        more = history_request(*t, t->sb_stale);
        // A short/empty page for the same range will never fill the view by retrying.
        if (more && previous_start == more->start_row && h->total == previous_total) {
          more.reset();
          t->sb_waiting = false;
        }
      } else {
        t->sb_waiting = false;
      }
    }
    if (more)
      c.queue_fetch(FetchTermHistory, session, *more);
    return;
  }
  default:
    return;
  }
}

void handle(Client &c, const Packet &p) {
  c.last_rx_ms = now_ms();
  uint64_t req = p.request_id.value;
  if (c.state.load() == Connecting) {
    if (c.awaiting_fleet_bind) {
      if (req != (internal_bit | internal_fleet_bind))
        return;
      if (auto *err = std::get_if<ErrorResponse>(&p.message))
        throw Failure{Disconnected, "fleet bind refused: " + err->message};
      if (!std::holds_alternative<Ack>(p.message))
        throw Failure{Disconnected, "expected Ack after FleetBind"};
      c.awaiting_fleet_bind = false;
      {
        std::lock_guard lock(c.out_mu);
        c.outgoing.push_back(
            encode({{internal_bit | 1}, Hello{built_revision, c.name}}));
      }
      return;
    }
    if (req != (internal_bit | 1))
      return; // nothing is pushed before Welcome
    if (auto *err = std::get_if<ErrorResponse>(&p.message)) {
      if (err->code == ErrorCode::Version)
        throw Failure{VersionMismatch,
                      "side2d rejected protocol revision " +
                          std::to_string(built_revision) + " (" + err->message +
                          "); restart side2d from the side2 tree this shim "
                          "was built against"};
      throw Failure{Disconnected, "handshake refused: " + err->message};
    }
    auto *w = std::get_if<Welcome>(&p.message);
    if (!w)
      throw Failure{Disconnected, "expected Welcome"};
    const bool same_daemon =
        (c.last_daemon_id != 0 && c.last_daemon_id == w->daemon_id.value);
    c.daemon_id = w->daemon_id.value;
    c.last_daemon_id = c.daemon_id;
    c.daemon_version.store(w->version, std::memory_order_release);
    if (w->version < built_revision)
      throw Failure{VersionMismatch,
                    "side2d speaks protocol revision " +
                        std::to_string(w->version) + ", older than the " +
                        std::to_string(built_revision) +
                        " this shim needs; restart side2d from a current "
                        "side2 tree"};
    c.set_state(Connected, 0, "");
    Ev terminals(EvTerminals, flag_full, 0);
    put_terminals(terminals, w->terminals);
    c.publish(std::move(terminals));
    c.dirty.clear();
    for (auto &b : w->buffers)
      c.dirty[b.buffer_id.value] = b.dirty;
    Ev buffers(EvBuffers, flag_full, 0);
    put_buffers(buffers, w->buffers);
    c.publish(std::move(buffers));
    c.request_snapshot(false);
    c.hydrate_buffers(w->buffers);
    for (auto &t : c.all_terms())
      c.attach(*t);
    if (w->version >= wire_v5_server_revision) {
      constexpr uint64_t want_caps =
          WireCapCompactFrames | WireCapEventReplay | WireCapTranscriptPush |
          WireCapFleetMesh | WireCapHeartbeat | WireCapImageFetch |
          WireCapTerminalRename;
      std::lock_guard lock(c.out_mu);
      c.outgoing.push_back(encode(
          {{internal_bit | internal_negotiate},
           ClientNegotiate{want_caps, 16, 512 * 1024,
                           same_daemon ? c.last_event_seq : 0}}));
    }
    return;
  }
  if (auto *em = std::get_if<EventSeqMarker>(&p.message)) {
    if (em->seq > c.last_event_seq)
      c.last_event_seq = em->seq;
    return;
  }
  if (auto *w = std::get_if<WorkspaceState>(&p.message)) {
    std::lock_guard lock(c.ws_mu);
    c.ws = *w;
    c.ws_known = true;
  } else if (auto *u = std::get_if<WorkspaceStateUpdated>(&p.message)) {
    std::lock_guard lock(c.ws_mu);
    c.ws = u->state;
    c.ws_known = true;
  }
  if (req & internal_bit) {
    uint64_t id = req & ~internal_bit;
    if (id == internal_negotiate) {
      if (auto *sc = std::get_if<ServerCapabilities>(&p.message)) {
        c.server_caps.store(sc->capabilities, std::memory_order_release);
        if (sc->current_event_seq > c.last_event_seq)
          c.last_event_seq = sc->current_event_seq;
        Ev ev(EvCapabilities, 0, 0);
        ev.u64(sc->capabilities);
        ev.u64(sc->current_event_seq);
        ev.u64(sc->oldest_event_seq);
        ev.u8(sc->replay_gap ? 1 : 0);
        c.publish(std::move(ev));
        if (sc->replay_gap && c.sync_waiting == 0)
          c.request_snapshot(false);
        if ((sc->capabilities & WireCapFleetMesh) &&
            c.fleet_peer_id.empty() && !(c.open_flags & open_minimal)) {
          std::lock_guard lock(c.out_mu);
          c.outgoing.push_back(
              encode({{internal_bit | internal_fleet_list}, FleetPeersList{}}));
        }
      }
      return;
    }
    if (id == internal_ping) {
      c.ping_in_flight = false;
      if (auto *pg = std::get_if<Pong>(&p.message)) {
        int64_t elapsed = now_ms() - int64_t(pg->sent_ms);
        c.rtt_ms.store(uint32_t(std::max<int64_t>(0, elapsed)),
                       std::memory_order_release);
        if (pg->event_seq > c.last_event_seq)
          c.last_event_seq = pg->event_seq;
      }
      return;
    }
    if (id == internal_fleet_list) {
      if (std::holds_alternative<FleetPeersListing>(p.message)) {
        Packet as_push{{}, p.message};
        if (auto ev = translate(as_push, c.dirty, &c.watched, true))
          c.publish(std::move(*ev));
      }
      return;
    }
    if (uint64_t tag = id >> fetch_shift) {
      uint64_t buffer = id & fetch_id_mask;
      if (tag >= FetchTermAttach) {
        term_reply(c, tag, buffer, p.message);
        return;
      }
      if (std::holds_alternative<ErrorResponse>(p.message)) {
        // Highlights, diagnostics and annotations are optional. Text is not:
        // the buffer was closed while we were asking.
        if (tag == FetchText && c.watched.count(buffer)) {
          c.dirty.erase(buffer);
          Ev e(EvBufferText, flag_missing, 0);
          e.u64(buffer);
          e.u64(0);
          e.u8(0);
          e.u64(0);
          e.str("");
          e.str("");
          c.publish(std::move(e));
        }
        return;
      }
      Packet as_push{{}, p.message};
      if (auto ev = translate(as_push, c.dirty, &c.watched, true))
        c.publish(std::move(*ev));
      return;
    }
    if (auto *err = std::get_if<ErrorResponse>(&p.message)) {
      if (id == 2)
        throw Failure{VersionMismatch,
                      "side2d does not support Spaces/Tabs: " + err->message};
      // Agent status and prompt listings are optional on older daemons.
    } else {
      Packet as_push{{}, p.message};
      if (auto ev = translate(as_push, c.dirty, &c.watched, true))
        c.publish(std::move(*ev));
      if (auto *listing = std::get_if<BufferListing>(&p.message))
        c.hydrate_buffers(listing->buffers);
    }
    if (c.sync_waiting > 0 && --c.sync_waiting == 0) {
      c.attempt = 0;
      c.publish(Ev(EvSynced, 0, 0));
    }
    return;
  }
  // side2d subscribes whoever creates a terminal to its frames. This client
  // only follows terminals the consumer attaches, so it hands that back.
  if (auto *made = std::get_if<TerminalCreated>(&p.message))
    if (!c.find_term(made->session_id.value))
      c.queue_fetch(FetchTermDetach, made->session_id.value,
                    TerminalDetach{made->session_id});
  // Frames of an attached terminal go to its grid, never through the ring.
  std::shared_ptr<Term> framed;
  if (auto *f = std::get_if<TerminalFrame>(&p.message)) {
    if ((framed = c.find_term(f->session_id.value)))
      apply_frame(*framed, *f);
  } else if (auto *packed = std::get_if<CompactTerminalFrame>(&p.message)) {
    if ((framed = c.find_term(packed->session_id.value)))
      apply_frame(*framed, unpack_frame(*packed));
  }
  if (framed) {
    std::optional<TerminalScrollbackRead> read;
    {
      std::lock_guard lock(framed->mu);
      read = history_request(*framed, true);
    }
    if (read)
      c.queue_fetch(FetchTermHistory, framed->session, *read);
    c.news = true;
    return;
  }
  if (auto ev = translate(p, c.dirty, &c.watched, false))
    c.publish(std::move(*ev));
  else
    c.ignored_frames.fetch_add(1);
  if (auto *edit = std::get_if<BufferUpdated>(&p.message))
    if (c.watched.count(edit->buffer_id.value))
      c.highlight_due[edit->buffer_id.value] = now_ms() + highlight_debounce_ms;
}

void read_frames(Client &c) {
  uint8_t buf[65536];
  for (;;) {
    ssize_t n = recv(c.fd, buf, sizeof buf, 0);
    if (n < 0 && errno == EINTR)
      continue;
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK))
      break;
    if (n == 0)
      throw Failure{Disconnected, "side2d closed the connection"};
    if (n < 0)
      throw Failure{Disconnected, std::string("recv: ") + strerror(errno)};
    c.incoming.insert(c.incoming.end(), buf, buf + n);
    if (size_t(n) < sizeof buf)
      break;
  }
  size_t pos = 0;
  while (c.incoming.size() - pos >= 4) {
    uint32_t size;
    try {
      size = payload_size(std::span(c.incoming).subspan(pos, 4));
    } catch (const std::exception &e) {
      throw Failure{Disconnected, std::string("bad frame: ") + e.what()};
    }
    if (c.incoming.size() - pos - 4 < size)
      break;
    auto payload = std::span<const uint8_t>(c.incoming).subspan(pos + 4, size);
    pos += 4 + size;
    uint16_t opcode = uint16_t(payload[0] << 8 | payload[1]);
    if (opcode >= std::variant_size_v<Message>) {
      // A newer daemon appended a message this build does not know.
      c.unknown_frames.fetch_add(1);
      continue;
    }
    Packet packet;
    try {
      packet = decode(payload);
    } catch (const std::exception &e) {
      throw Failure{Disconnected,
                    "undecodable opcode " + std::to_string(opcode) + ": " +
                        e.what() +
                        " (side2 protocol changed without a revision bump? "
                        "rebuild libgenerix_side2.so)"};
    }
    handle(c, packet);
  }
  if (pos == c.incoming.size()) {
    c.incoming.clear();
    if (c.incoming.capacity() > (size_t(512) << 10)) {
      Bytes tmp;
      tmp.reserve(size_t(64) << 10);
      c.incoming.swap(tmp);
    }
  } else if (pos > 0) {
    c.incoming.erase(c.incoming.begin(), c.incoming.begin() + pos);
  }
}

bool flush_output(Client &c) { // true when everything queued was written
  for (;;) {
    if (c.send_pos == c.sending.size()) {
      if (c.sending.capacity() > (size_t(512) << 10)) {
        Bytes{}.swap(c.sending);
        c.send_pos = 0;
      }
      std::lock_guard lock(c.out_mu);
      if (c.outgoing.empty())
        return true;
      c.sending = std::move(c.outgoing.front());
      c.outgoing.pop_front();
      c.send_pos = 0;
    }
    ssize_t n = send(c.fd, c.sending.data() + c.send_pos,
                     c.sending.size() - c.send_pos, MSG_NOSIGNAL | MSG_DONTWAIT);
    if (n > 0) {
      c.send_pos += size_t(n);
      continue;
    }
    if (n < 0 && errno == EINTR)
      continue;
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK))
      return false;
    throw Failure{Disconnected, std::string("send: ") + strerror(errno)};
  }
}

void drain_wake(Client &c) {
  uint64_t v;
  while (read(c.wake_fd, &v, sizeof v) > 0) {
  }
}

void session(Client &c) {
  open_socket(c);
  c.server_caps.store(0, std::memory_order_release);
  c.ping_in_flight = false;
  c.last_rx_ms = now_ms();
  {
    std::lock_guard lock(c.out_mu);
    c.state.store(Connecting);
    if (!c.fleet_peer_id.empty()) {
      c.awaiting_fleet_bind = true;
      c.outgoing.push_back(encode(
          {{internal_bit | internal_fleet_bind}, FleetBind{c.fleet_peer_id}}));
    } else {
      c.awaiting_fleet_bind = false;
      c.outgoing.push_back(
          encode({{internal_bit | 1}, Hello{built_revision, c.name}}));
    }
  }
  int64_t deadline = now_ms() + handshake_timeout_ms;
  while (!c.stop.load()) {
    bool flushed = flush_output(c);
    pollfd fds[2] = {{c.fd, short(POLLIN | (flushed ? 0 : POLLOUT)), 0},
                     {c.wake_fd, POLLIN, 0}};
    int64_t timeout = -1, now = now_ms();
    if (c.state.load() == Connecting || c.sync_waiting > 0) {
      int64_t left = deadline - now;
      if (left <= 0)
        throw Failure{Disconnected, "side2d handshake timed out"};
      timeout = left;
    }
    if (c.state.load() == Connected &&
        (c.server_caps.load(std::memory_order_acquire) & WireCapHeartbeat)) {
      int64_t hb_due = c.ping_in_flight
                           ? (c.ping_sent_ms + heartbeat_timeout_ms)
                           : (c.last_rx_ms + heartbeat_idle_ms);
      int64_t left = std::max<int64_t>(0, hb_due - now);
      timeout = timeout < 0 ? left : std::min(timeout, left);
    }
    for (auto &[id, due] : c.highlight_due) {
      int64_t left = std::max<int64_t>(0, due - now);
      timeout = timeout < 0 ? left : std::min(timeout, left);
    }
    int rc = poll(fds, 2, int(timeout));
    if (rc < 0 && errno != EINTR)
      throw Failure{Disconnected, std::string("poll: ") + strerror(errno)};
    if (rc > 0) {
      if (fds[1].revents)
        drain_wake(c);
      if (fds[0].revents & (POLLIN | POLLHUP | POLLERR))
        read_frames(c);
    }
    c.notify();
    if (c.state.load() != Connected)
      continue;
    c.apply_watch_ops();
    c.apply_term_ops();
    now = now_ms();
    if (c.server_caps.load(std::memory_order_acquire) & WireCapHeartbeat) {
      if (c.ping_in_flight) {
        if (now - c.ping_sent_ms >= heartbeat_timeout_ms)
          throw Failure{Disconnected, "side2d heartbeat timed out"};
      } else if (now - c.last_rx_ms >= heartbeat_idle_ms) {
        c.ping_in_flight = true;
        c.ping_sent_ms = now;
        std::lock_guard lock(c.out_mu);
        c.outgoing.push_back(encode(
            {{internal_bit | internal_ping},
             Ping{++c.ping_nonce, uint64_t(now)}}));
      }
    }
    for (auto it = c.highlight_due.begin(); it != c.highlight_due.end();)
      if (it->second <= now) {
        c.fetch_highlights(it->first);
        it = c.highlight_due.erase(it);
      } else {
        ++it;
      }
    // The consumer fell behind and events were dropped: every category is a
    // full replacement, so one fresh snapshot converges again.
    bool resync = c.want_refresh.exchange(false);
    if (c.overflow.load() && c.sync_waiting == 0 && c.head.load() == c.tail.load()) {
      c.overflow.store(false);
      resync = true;
    }
    if (resync && c.sync_waiting == 0) {
      c.request_snapshot(true);
      deadline = now_ms() + handshake_timeout_ms;
    }
  }
}

void *thread_main(void *arg) {
  auto &c = *static_cast<Client *>(arg);
  int delay = c.backoff_min_ms;
  while (!c.stop.load()) {
    Failure failure{Disconnected, "closed"};
    try {
      c.attempt++;
      c.connect_attempts.fetch_add(1);
      session(c);
    } catch (const Failure &f) {
      failure = f;
    } catch (const std::exception &e) {
      failure = {Disconnected, e.what()};
    } catch (...) {
      failure = {Disconnected, "unknown failure"};
    }
    bool was_synced = c.attempt == 0;
    try {
      c.drop_connection();
    } catch (...) {
    }
    if (c.stop.load())
      break;
    if (was_synced)
      delay = c.backoff_min_ms;
    // A revision mismatch cannot heal until side2d itself is replaced.
    int wait = failure.state == VersionMismatch ? c.backoff_max_ms : delay;
    try {
      c.set_state(failure.state, uint32_t(wait), failure.message);
      c.notify();
    } catch (...) {
    }
    delay = std::min(c.backoff_max_ms, delay * 2);
    int64_t until = now_ms() + wait;
    while (!c.stop.load() && !c.kick.exchange(false)) {
      int64_t left = until - now_ms();
      if (left <= 0)
        break;
      pollfd w{c.wake_fd, POLLIN, 0};
      if (poll(&w, 1, int(left)) > 0)
        drain_wake(c);
    }
  }
  c.state.store(Closed);
  return nullptr;
}

void wake(Client &c) {
  uint64_t one = 1;
  ssize_t r = write(c.wake_fd, &one, sizeof one);
  (void)r;
}

template <class F> int guarded(F &&f) {
  try {
    return f();
  } catch (...) {
    return -1;
  }
}

int enqueue_request(Client &c, uint64_t generation, uint64_t request_id, Message m) {
  if (c.state.load() != Connected)
    return -2;
  auto bytes = encode({{request_id}, std::move(m)});
  {
    std::lock_guard lock(c.out_mu);
    if (c.state.load() != Connected || c.connection_generation.load() != generation || c.stop.load())
      return -2;
    c.outgoing.push_back(std::move(bytes));
  }
  wake(c);
  return 0;
}

// Queue one request made for a user action. -1 invalid, -2 not connected.
int send_request(void *handle, uint64_t request_id, Message m) {
  auto *c = static_cast<Client *>(handle);
  if (!c || !request_id || (request_id & internal_bit))
    return -1;
  return enqueue_request(*c, c->connection_generation.load(), request_id, std::move(m));
}

// --- Spaces, tabs and split layouts ------------------------------------------
//
// One node of a layout the consumer describes, in the order of the tab's node
// vector (node 0 is the root). A leaf with ORIGIN >= 0 is the tab's current
// node of that index, carried over whole. A leaf with ORIGIN < 0 is new: a
// terminal showing SESSION_ID or an editor showing BUFFER_ID. FRESH marks a
// terminal this client has just created, which is kept the way a shell side2
// opens itself is.
struct gx_layout_node {
  uint8_t is_split, vertical, kind, fresh;
  uint32_t ratio_milli;
  uint32_t first, second;
  int32_t origin;
  uint32_t reserved;
  uint64_t session_id, buffer_id;
};
static_assert(sizeof(gx_layout_node) == 40);

bool text_ok(const char *s, size_t max, bool may_be_empty) {
  if (!s)
    return false;
  std::string_view v(s);
  return (may_be_empty || !v.empty()) && v.size() <= max && valid_utf8(v);
}

// side2d's own rules for a tab's nodes: either a flat shell list (every node
// is a leaf, is_split == false) or a legacy binary split tree where every node
// is reached from the root exactly once.
bool layout_ok(const std::vector<SplitNode> &nodes) {
  if (nodes.empty() || nodes.size() > 64)
    return false;
  bool all_leaves = true;
  for (const auto &n : nodes) {
    if (n.is_split) {
      all_leaves = false;
      break;
    }
  }
  if (all_leaves)
    return true;
  std::vector<uint8_t> seen(nodes.size());
  std::vector<uint32_t> stack{0};
  size_t reached = 0;
  while (!stack.empty()) {
    uint32_t i = stack.back();
    stack.pop_back();
    if (i >= nodes.size() || seen[i])
      return false;
    seen[i] = 1;
    reached++;
    const auto &n = nodes[i];
    if (n.is_split) {
      if (n.first == n.second || n.ratio_milli < 50 || n.ratio_milli > 950)
        return false;
      stack.push_back(n.first);
      stack.push_back(n.second);
    }
  }
  return reached == nodes.size();
}

std::optional<std::vector<SplitNode>>
build_nodes(const TabState *current, const gx_layout_node *in, uint32_t count,
            const std::string &cwd, const char *template_name = nullptr) {
  if (!in || !count || count > 64)
    return std::nullopt;
  std::string tpl = (template_name && *template_name) ? std::string(template_name) : std::string("shell");
  std::vector<SplitNode> out(count);
  for (uint32_t i = 0; i < count; i++) {
    const auto &g = in[i];
    auto &n = out[i];
    if (g.is_split) {
      n.is_split = true;
      n.vertical = g.vertical != 0;
      n.ratio_milli = g.ratio_milli;
      n.first = g.first;
      n.second = g.second;
    } else if (g.origin >= 0) {
      if (!current || size_t(g.origin) >= current->nodes.size() ||
          current->nodes[size_t(g.origin)].is_split)
        return std::nullopt;
      n = current->nodes[size_t(g.origin)];
    } else if (g.kind == uint8_t(PaneKind::Terminal) && g.session_id) {
      n.session_id = SessionId{g.session_id};
      if (g.fresh) {
        n.keep.enabled = true;
        n.keep.template_name = tpl;
        n.keep.cwd = cwd;
        if (tpl != "shell") {
          n.keep.harness = tpl;
          n.keep.argv = {tpl};
        }
      }
    } else if (g.kind == uint8_t(PaneKind::Editor) && g.buffer_id) {
      n.kind = PaneKind::Editor;
      n.buffer_id = BufferId{g.buffer_id};
    } else {
      return std::nullopt;
    }
  }
  if (!layout_ok(out))
    return std::nullopt;
  return out;
}

// TabUpdate replaces a tab's title, pin, focus, nodes, labels and metadata
// together, so whatever is not being changed is sent back as CURRENT has it.
std::optional<TabUpdate> update_tab(const TabState &current, const char *title,
                                    int pinned, uint32_t active_leaf,
                                    const gx_layout_node *in, uint32_t count,
                                    const std::string &cwd,
                                    const char *template_name = nullptr) {
  if (title && !text_ok(title, 256, false))
    return std::nullopt;
  auto nodes = build_nodes(&current, in, count, cwd, template_name);
  if (!nodes || active_leaf >= nodes->size() || (*nodes)[active_leaf].is_split)
    return std::nullopt;
  return TabUpdate{current.tab_id,
                   title ? std::string(title) : current.title,
                   pinned < 0 ? current.pinned : pinned != 0,
                   active_leaf,
                   std::move(*nodes),
                   current.labels,
                   current.meta_json};
}

// SpaceUpdate likewise replaces name, cwd, labels and metadata together. A
// zero active tab leaves the Space's active tab alone.
SpaceUpdate rename_space(const SpaceState &current, std::string name) {
  return SpaceUpdate{current.space_id, std::move(name), current.cwd, TabId{},
                     current.labels,   current.meta_json};
}

// Deterministic samples for byte-exact wire fixtures.
std::optional<Packet> fixture(const std::string &name) {
  AgentStatusUpdate agent{SessionId{7}, AgentState::Blocked, "hook",
                          "Approve edit?", "claude", "ext-7", 42};
  PromptOpened prompt{DaemonId{9}, SessionId{7}, 5, 11, "Ship it?",
                      {"Yes", "No"}};
  WorkspaceState ws;
  ws.workspace_rev = 3;
  ws.active_space_id = SpaceId{1};
  SpaceState space;
  space.space_id = SpaceId{1};
  space.name = "generix";
  space.cwd = "/src/generix";
  space.active_tab_id = TabId{2};
  space.tab_order = {TabId{2}};
  space.labels = {{"host", "local"}};
  ws.spaces.push_back(space);
  TabState tab;
  tab.tab_id = TabId{2};
  tab.space_id = SpaceId{1};
  tab.title = "agents";
  tab.active_leaf = 1;
  SplitNode split;
  split.is_split = true;
  split.vertical = true;
  split.first = 1;
  split.second = 2;
  SplitNode term;
  term.session_id = SessionId{7};
  term.keep.harness = "claude";
  SplitNode editor;
  editor.kind = PaneKind::Editor;
  editor.buffer_id = BufferId{4};
  tab.nodes = {split, term, editor};
  ws.tabs.push_back(tab);
  if (name == "hello")
    return Packet{{1}, Hello{built_revision, "generix"}};
  if (name == "welcome")
    return Packet{{1},
                  Welcome{DaemonId{9},
                          4,
                          {TerminalSummary{SessionId{7}, 120, 40, true, -1,
                                           Generation{3}}},
                          {BufferSummary{BufferId{4}, "/src/a.lisp",
                                         BufferRev{6}, true}},
                          {}}};
  if (name == "workspace-get")
    return Packet{{2}, WorkspaceGet{}};
  if (name == "agent-status-list")
    return Packet{{3}, AgentStatusList{}};
  if (name == "prompts-read")
    return Packet{{4}, PromptsRead{}};
  if (name == "prompt-answer")
    return Packet{{21}, PromptAnswer{5, 11, "generix-1", 1}};
  if (name == "agent-status-update")
    return Packet{{}, agent};
  if (name == "agent-status-listing")
    return Packet{{3}, AgentStatusListing{{agent}}};
  if (name == "prompt-opened")
    return Packet{{}, prompt};
  if (name == "prompt-result")
    return Packet{{21}, PromptResult{5, 11, "answered", 1}};
  if (name == "terminal-status-update")
    return Packet{{}, TerminalStatusUpdate{SessionId{7}, true, false, true, -1}};
  if (name == "workspace-state-updated")
    return Packet{{}, WorkspaceStateUpdated{ws}};
  ProposalListing proposals{
      BufferId{4},
      {ProposalCreated{12, "rename", {DiffHunk{10, 14, "\xce\xbb", 0},
                                      DiffHunk{30, 30, "x\n", 1}}}}};
  if (name == "buffer-get")
    return Packet{{31}, BufferGet{BufferId{4}}};
  if (name == "buffer-open")
    return Packet{{32}, BufferOpen{"/src/a.lisp"}};
  if (name == "buffer-snapshot")
    return Packet{{31}, BufferSnapshot{BufferId{4}, "/src/a.lisp",
                                       "(\xce\xbb x)\n", BufferRev{6}, true, 3}};
  if (name == "buffer-updated")
    return Packet{{}, BufferUpdated{BufferId{4}, BufferRev{7}, true, 4, 1, 3,
                                    "\xe2\x86\x92"}};
  if (name == "buffer-highlights-read")
    return Packet{{33}, BufferHighlightsRead{BufferId{4}, 0, UINT32_MAX}};
  if (name == "buffer-highlights")
    return Packet{{33},
                  BufferHighlights{BufferId{4},
                                   BufferRev{6},
                                   {HighlightSpan{1, 3, HighlightKind::Keyword},
                                    HighlightSpan{4, 5, HighlightKind::Constant}}}};
  if (name == "buffer-list-proposals")
    return Packet{{34}, BufferListProposals{BufferId{4}}};
  if (name == "proposal-listing")
    return Packet{{34}, proposals};
  if (name == "proposals-updated")
    return Packet{{}, ProposalsUpdated{proposals}};
  if (name == "buffer-resolve-hunk")
    return Packet{{35}, BufferResolveHunk{BufferId{4}, 12, 1, true}};
  if (name == "diagnostics-read")
    return Packet{{36}, DiagnosticsRead{BufferId{4}}};
  if (name == "buffer-diagnostics")
    return Packet{{}, BufferDiagnostics{BufferId{4},
                                        {Diagnostic{3, 5, 3, 9, 1, "unbound"}}}};
  if (name == "annotations-read")
    return Packet{{37}, AnnotationsRead{BufferId{4}}};
  if (name == "annotations-updated")
    return Packet{{}, AnnotationsUpdated{BufferId{4}, {Annotation{2, "check"}}}};
  if (name == "terminal-paste")
    return Packet{{38}, TerminalPaste{SessionId{7}, "fix \xce\xbb"}};
  if (name == "ack")
    return Packet{{35}, Ack{}};
  Cell lambda{{0x3BB}, {ColorTag::Palette, 2}, {ColorTag::RGB, 0, 16, 32, 48},
              Bold, 1, 0};
  Cell blank;
  if (name == "terminal-attach")
    return Packet{{41}, TerminalAttach{SessionId{7}, Generation{0}}};
  if (name == "terminal-detach")
    return Packet{{42}, TerminalDetach{SessionId{7}}};
  if (name == "terminal-frame")
    return Packet{{}, TerminalFrame{SessionId{7}, Generation{9}, false, 2, 3, 0,
                                    Cursor{1, 2, true, 1},
                                    {Row{2, {lambda, blank}}}}};
  if (name == "terminal-key-event")
    return Packet{{43}, TerminalKeyEvent{SessionId{7}, 22, 1, 2, "c"}};
  if (name == "terminal-input-bytes")
    return Packet{{44}, TerminalInputBytes{SessionId{7}, "ls\r"}};
  if (name == "terminal-resize")
    return Packet{{45}, TerminalResize{SessionId{7}, 100, 30, 8, 16}};
  if (name == "terminal-scrollback-read")
    return Packet{{46}, TerminalScrollbackRead{SessionId{7}, 120, 200}};
  if (name == "scrollback-rows")
    return Packet{{46}, ScrollbackRows{SessionId{7}, 321,
                                       {Row{120, {lambda}}}}};
  if (name == "error-version")
    return Packet{{1},
                  ErrorResponse{ErrorCode::Version,
                                "unsupported protocol version"}};
  // Workspace edits, built by the same functions the gx_side2_* calls use.
  // The sample tab's terminal has a keep spec and the tab has metadata, both
  // of which an update must send back untouched.
  tab.nodes[1].keep.enabled = true;
  tab.nodes[1].keep.template_name = "claude";
  tab.nodes[1].keep.argv = {"claude", "--resume"};
  tab.labels = {{"team", "ui"}};
  tab.meta_json = "{\"icon\":1}";
  space.meta_json = "{\"hue\":7}";
  // Split the editor pane: the old leaf and a fresh terminal #8 under node 2.
  gx_layout_node split_editor[5] = {
      {1, 1, 0, 0, 500, 1, 2, -1, 0, 0, 0}, {0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0},
      {1, 0, 0, 0, 400, 3, 4, -1, 0, 0, 0}, {0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0},
      {0, 0, 0, 1, 0, 0, 0, -1, 0, 8, 0}};
  gx_layout_node one_terminal[1] = {{0, 0, 0, 1, 0, 0, 0, -1, 0, 8, 0}};
  if (name == "space-create")
    return Packet{{51}, SpaceCreate{"notes", "/src/notes", {}, ""}};
  if (name == "space-update")
    return Packet{{52}, rename_space(space, "generix-next")};
  if (name == "space-select")
    return Packet{{53}, SpaceSelect{SpaceId{1}}};
  if (name == "tab-create")
    return Packet{{54},
                  TabCreate{SpaceId{1},
                            "shell",
                            false,
                            *build_nodes(nullptr, one_terminal, 1,
                                         "/src/generix"),
                            {},
                            ""}};
  if (name == "tab-update")
    return Packet{{55}, *update_tab(tab, nullptr, -1, 4, split_editor, 5,
                                    "/src/generix")};
  if (name == "tab-close")
    return Packet{{56}, TabClose{TabId{2}}};
  if (name == "tab-select")
    return Packet{{57}, TabSelect{SpaceId{1}, TabId{2}}};
  if (name == "terminal-create")
    return Packet{{58}, TerminalCreate{80, 24, "/src/generix", {}}};
  if (name == "space-state")
    return Packet{{51}, space};
  if (name == "tab-state")
    return Packet{{54}, tab};
  if (name == "terminal-created")
    return Packet{{58}, TerminalCreated{SessionId{8},
                                        TerminalFrame{SessionId{8}, Generation{1},
                                                      true, 80, 24, 0, Cursor{},
                                                      {}}}};
  if (name == "transcript-find")
    return Packet{{61}, TranscriptFind{SessionId{7}, "claude", "/src/generix", "ext-7"}};
  if (name == "transcript-path")
    return Packet{{61}, TranscriptPath{"/tmp/claude-7.jsonl", "claude", "ext-7"}};
  if (name == "transcript-tail")
    return Packet{{62}, TranscriptTail{"/tmp/claude-7.jsonl", 0, 262144}};
  if (name == "transcript-chunk")
    return Packet{{62}, TranscriptChunk{"{\"role\":\"user\",\"content\":\"hi\"}\n", 31, 31, false}};
  if (name == "transcript-watch")
    return Packet{{63}, TranscriptWatch{"/tmp/claude-7.jsonl", 0, 262144}};
  if (name == "transcript-unwatch")
    return Packet{{64}, TranscriptUnwatch{"/tmp/claude-7.jsonl"}};
  if (name == "transcript-update")
    return Packet{{}, TranscriptUpdate{"/tmp/claude-7.jsonl",
                                       "{\"role\":\"assistant\",\"content\":\"hello\"}\n",
                                       70, 70, false}};
  if (name == "terminal-rename")
    return Packet{{65}, TerminalRename{SessionId{7}, "Build Runner"}};
  if (name == "space-delete")
    return Packet{{66}, SpaceDelete{SpaceId{2}}};
  if (name == "terminal-close")
    return Packet{{67}, TerminalClose{SessionId{7}, 15}};
  if (name == "terminal-create-argv")
    return Packet{{68}, TerminalCreate{80, 24, "/src/generix", {"claude"}}};
  if (name == "terminal-clear-flags")
    return Packet{{69}, TerminalClearFlags{SessionId{7}}};
  if (name == "client-negotiate")
    return Packet{{70}, ClientNegotiate{WireCapCompactFrames | WireCapFleetMesh | WireCapImageFetch, 16, 524288, 0}};
  if (name == "image-fetch")
    return Packet{{71}, ImageFetch{"/tmp/shot.png", "/src/generix", 2 * 1024 * 1024}};
  if (name == "fleet-peers-list")
    return Packet{{72}, FleetPeersList{}};
  if (name == "fleet-peer-upsert")
    return Packet{{73}, FleetPeerUpsert{FleetPeerSpec{"chungus2", "Chungus 2", "chungus2", {}, {}, true}}};
  if (name == "fleet-peer-remove")
    return Packet{{74}, FleetPeerRemove{"chungus2"}};
  if (name == "fleet-peer-reconnect")
    return Packet{{75}, FleetPeerReconnect{"chungus2"}};
  if (name == "fleet-bind")
    return Packet{{76}, FleetBind{"chungus2"}};
  return std::nullopt;
}
} // namespace

GX_API uint32_t gx_side2_abi_version(void) { return abi_version; }
GX_API uint32_t gx_side2_built_revision(void) { return built_revision; }
GX_API uint32_t gx_side2_opcode_count(void) {
  return uint32_t(std::variant_size_v<Message>);
}
GX_API const uint32_t *gx_side2_pending_ptr(void) {
  return reinterpret_cast<const uint32_t *>(&g_pending);
}

static void *open_client_impl(const char *socket_path, const char *peer_id,
                              const char *client_name, int backoff_min_ms,
                              int backoff_max_ms, uint32_t flags) {
  Client *c = nullptr;
  try {
    c = new Client;
    c->path = socket_path ? socket_path : "";
    c->fleet_peer_id = peer_id ? peer_id : "";
    c->name = client_name && *client_name ? client_name : "generix";
    c->backoff_min_ms = std::max(1, backoff_min_ms);
    c->backoff_max_ms = std::max(c->backoff_min_ms, backoff_max_ms);
    c->open_flags = flags;
    c->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (c->wake_fd < 0)
      throw 1;
    // The thread inherits a fully blocked mask: SBCL's process-directed
    // signals must only ever land on Lisp threads.
    sigset_t all, old;
    sigfillset(&all);
    pthread_sigmask(SIG_BLOCK, &all, &old);
    int rc = pthread_create(&c->thread, nullptr, thread_main, c);
    pthread_sigmask(SIG_SETMASK, &old, nullptr);
    if (rc != 0)
      throw 1;
    c->started = true;
    return c;
  } catch (...) {
    if (c) {
      if (c->wake_fd >= 0)
        close(c->wake_fd);
      delete c;
    }
    return nullptr;
  }
}

GX_API void *gx_side2_open(const char *socket_path, const char *client_name,
                           int backoff_min_ms, int backoff_max_ms,
                           uint32_t flags) {
  return open_client_impl(socket_path, nullptr, client_name, backoff_min_ms,
                          backoff_max_ms, flags);
}

GX_API void *gx_side2_open_fleet_peer(const char *socket_path,
                                      const char *peer_id,
                                      const char *client_name,
                                      int backoff_min_ms, int backoff_max_ms,
                                      uint32_t flags) {
  if (!peer_id || !*peer_id || !text_ok(peer_id, 128, false))
    return nullptr;
  return open_client_impl(socket_path, peer_id, client_name, backoff_min_ms,
                          backoff_max_ms, flags);
}

GX_API uint64_t gx_side2_capabilities(void *handle) {
  auto *c = static_cast<Client *>(handle);
  return c ? c->server_caps.load(std::memory_order_acquire) : 0;
}

GX_API uint32_t gx_side2_rtt_ms(void *handle) {
  auto *c = static_cast<Client *>(handle);
  return c ? c->rtt_ms.load(std::memory_order_acquire) : 0;
}

GX_API void gx_side2_close(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return;
  try {
    {
      std::lock_guard lock(c->ring_mu);
      c->stop.store(true);
    }
    c->ring_space.notify_one();
    wake(*c);
    if (c->started)
      pthread_join(c->thread, nullptr);
    c->drop_connection();
    for (uint32_t h = c->head.load(); h != c->tail.load();
         h = (h + 1) % ring_slots) {
      g_pending.fetch_sub(1);
    }
    close(c->wake_fd);
  } catch (...) {
  }
  delete c;
}

GX_API int gx_side2_state(void *handle) {
  auto *c = static_cast<Client *>(handle);
  return c ? int(c->state.load()) : int(Closed);
}

// Peek the oldest unread event. The pointer stays valid until pop_event.
GX_API int gx_side2_next_event(void *handle, const uint8_t **data,
                               uint32_t *len) {
  auto *c = static_cast<Client *>(handle);
  if (!c || !data || !len)
    return 0;
  uint32_t h = c->head.load(std::memory_order_relaxed);
  if (h == c->tail.load(std::memory_order_acquire))
    return 0;
  *data = c->ring[h].data();
  *len = uint32_t(c->ring[h].size());
  return 1;
}

GX_API void gx_side2_pop_event(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return;
  uint32_t h = c->head.load(std::memory_order_relaxed);
  if (h == c->tail.load(std::memory_order_acquire))
    return;
  uint32_t next_h = (h + 1) % ring_slots;
  Bytes old;
  bool was_full = false;
  {
    std::lock_guard lock(c->ring_mu);
    uint32_t t = c->tail.load(std::memory_order_acquire);
    was_full = ((t + 1) % ring_slots) == h;
    old.swap(c->ring[h]);
    c->head.store(next_h, std::memory_order_release);
  }
  if (was_full)
    c->ring_space.notify_one();
  g_pending.fetch_sub(1, std::memory_order_release);
  if (c->overflow.load(std::memory_order_acquire) &&
      next_h == c->tail.load(std::memory_order_acquire))
    wake(*c);
}

// Ask the I/O thread for a full read-only snapshot.
GX_API int gx_side2_refresh(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c || c->state.load() != Connected)
    return -2;
  c->want_refresh.store(true);
  wake(*c);
  return 0;
}

// Skip the remaining backoff delay.
GX_API int gx_side2_reconnect_now(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return -1;
  c->kick.store(true);
  wake(*c);
  return 0;
}

// The requests below change daemon state. Each is sent once, for one user
// action, and returns -2 when not connected.

// The user's own answer to an agent question.
GX_API int gx_side2_answer_prompt(void *handle, uint64_t request_id,
                                  uint64_t prompt_id, uint64_t prompt_epoch,
                                  const char *idempotency_key,
                                  int32_t option_index) {
  return guarded([&] {
    if (!idempotency_key)
      return -1;
    return send_request(handle, request_id,
                        PromptAnswer{prompt_id, prompt_epoch, idempotency_key,
                                     option_index});
  });
}

// Accept or reject one hunk of a pending proposal. Accepting edits the
// daemon's buffer; it does not save the file.
GX_API int gx_side2_resolve_hunk(void *handle, uint64_t request_id,
                                 uint64_t buffer_id, uint64_t proposal_id,
                                 uint32_t hunk_index, int accept) {
  return guarded([&] {
    return send_request(handle, request_id,
                        BufferResolveHunk{BufferId{buffer_id}, proposal_id,
                                          hunk_index, accept != 0});
  });
}

// Paste text into a terminal's input, as the side2 GUI would. It does not
// press Enter. Returns -3 for empty, oversized or non-UTF-8 text.
GX_API int gx_side2_terminal_paste(void *handle, uint64_t request_id,
                                   uint64_t session_id, const char *utf8) {
  return guarded([&] {
    std::string text = utf8 ? utf8 : "";
    if (text.empty() || text.size() > paste_cap || !valid_utf8(text))
      return -3;
    return send_request(handle, request_id,
                        TerminalPaste{SessionId{session_id}, std::move(text)});
  });
}

// Open (or find) the daemon's buffer for a file. The reply is its snapshot.
GX_API int gx_side2_open_buffer(void *handle, uint64_t request_id,
                                const char *path) {
  return guarded([&] {
    if (!path || !*path)
      return -1;
    return send_request(handle, request_id, BufferOpen{path});
  });
}

// --- Spaces, tabs and split layouts ------------------------------------------
//
// Each call below changes side2d's workspace and is made once for one user
// action. They return 0 when queued, -1 for a bad handle or request id, -2
// when not connected, -3 for text or a layout side2d would refuse, and -4 when
// the Space or Tab is not in the workspace this client last received, or that
// workspace is not the revision the caller worked from. The reply arrives as
// EvObject, EvWorkspace (SpaceSelect), EvAck (TabClose) or EvError; the new
// workspace follows as a push to every client.

GX_API int gx_side2_space_create(void *handle, uint64_t request_id,
                                 const char *name, const char *cwd) {
  return guarded([&] {
    if (!text_ok(name, 256, false) || !text_ok(cwd, 4096, true))
      return -3;
    return send_request(handle, request_id, SpaceCreate{name, cwd, {}, ""});
  });
}

GX_API int gx_side2_space_rename(void *handle, uint64_t request_id,
                                 uint64_t space_id, const char *name) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c)
      return -1;
    if (!text_ok(name, 256, false))
      return -3;
    const auto generation = c->connection_generation.load();
    std::optional<SpaceUpdate> update;
    {
      std::lock_guard lock(c->ws_mu);
      if (c->ws_known)
        for (auto &s : c->ws.spaces)
          if (s.space_id.value == space_id)
            update = rename_space(s, name);
    }
    if (!update)
      return c->state.load() == Connected ? -4 : -2;
    if (!request_id || (request_id & internal_bit)) return -1;
    return enqueue_request(*c, generation, request_id, std::move(*update));
  });
}

GX_API int gx_side2_space_select(void *handle, uint64_t request_id,
                                 uint64_t space_id) {
  return guarded([&] {
    return send_request(handle, request_id, SpaceSelect{SpaceId{space_id}});
  });
}

GX_API int gx_side2_space_delete(void *handle, uint64_t request_id,
                                 uint64_t space_id) {
  return guarded([&] {
    if (!space_id)
      return -1;
    return send_request(handle, request_id, SpaceDelete{SpaceId{space_id}});
  });
}

// A new tab in a Space. NODES describes its panes; every leaf is new.
GX_API int gx_side2_tab_create_tpl(void *handle, uint64_t request_id,
                                   uint64_t space_id, const char *title,
                                   const gx_layout_node *nodes, uint32_t count,
                                   const char *cwd, const char *template_name) {
  return guarded([&] {
    if (!text_ok(title, 256, false) || !text_ok(cwd, 4096, true))
      return -3;
    if (template_name && !text_ok(template_name, 64, true))
      return -3;
    auto built = build_nodes(nullptr, nodes, count, cwd, template_name);
    if (!built)
      return -3;
    return send_request(handle, request_id,
                        TabCreate{SpaceId{space_id}, title, false,
                                  std::move(*built), {}, ""});
  });
}

GX_API int gx_side2_tab_create(void *handle, uint64_t request_id,
                               uint64_t space_id, const char *title,
                               const gx_layout_node *nodes, uint32_t count,
                               const char *cwd) {
  return gx_side2_tab_create_tpl(handle, request_id, space_id, title, nodes,
                                 count, cwd, nullptr);
}

// Replace a tab's layout. WORKSPACE_REV is the revision the caller built
// NODES from. TITLE may be null and PINNED negative to keep what the tab has.
GX_API int gx_side2_tab_update_tpl(void *handle, uint64_t request_id,
                                   uint64_t tab_id, uint64_t workspace_rev,
                                   const char *title, int pinned,
                                   uint32_t active_leaf,
                                   const gx_layout_node *nodes, uint32_t count,
                                   const char *cwd, const char *template_name) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c)
      return -1;
    if (c->state.load() != Connected)
      return -2;
    if (!text_ok(cwd, 4096, true))
      return -3;
    if (template_name && !text_ok(template_name, 64, true))
      return -3;
    const auto generation = c->connection_generation.load();
    std::optional<TabUpdate> update;
    {
      std::lock_guard lock(c->ws_mu);
      if (!c->ws_known || c->ws.workspace_rev != workspace_rev)
        return -4;
      const TabState *current = nullptr;
      for (auto &t : c->ws.tabs)
        if (t.tab_id.value == tab_id)
          current = &t;
      if (!current)
        return -4;
      update = update_tab(*current, title, pinned, active_leaf, nodes, count,
                          cwd, template_name);
    }
    if (!update)
      return -3;
    if (!request_id || (request_id & internal_bit)) return -1;
    return enqueue_request(*c, generation, request_id, std::move(*update));
  });
}

GX_API int gx_side2_tab_update(void *handle, uint64_t request_id,
                               uint64_t tab_id, uint64_t workspace_rev,
                               const char *title, int pinned,
                               uint32_t active_leaf,
                               const gx_layout_node *nodes, uint32_t count,
                               const char *cwd) {
  return gx_side2_tab_update_tpl(handle, request_id, tab_id, workspace_rev,
                                 title, pinned, active_leaf, nodes, count, cwd,
                                 nullptr);
}

// Close a tab. Its terminals keep running in side2d, as they do when side2's
// own window closes a tab.
GX_API int gx_side2_tab_close(void *handle, uint64_t request_id,
                              uint64_t tab_id) {
  return guarded([&] {
    return send_request(handle, request_id, TabClose{TabId{tab_id}});
  });
}

GX_API int gx_side2_tab_select(void *handle, uint64_t request_id,
                               uint64_t space_id, uint64_t tab_id) {
  return guarded([&] {
    return send_request(handle, request_id,
                        TabSelect{SpaceId{space_id}, TabId{tab_id}});
  });
}

// Start a shell in side2d for a pane about to be added. The reply names the
// new session; side2d also subscribes this client to its frames, which are
// ignored unless the consumer attaches.
GX_API int gx_side2_terminal_create_argv(void *handle, uint64_t request_id,
                                         uint32_t cols, uint32_t rows,
                                         const char *cwd,
                                         const char *const *argv,
                                         uint32_t argc) {
  return guarded([&] {
    if (cols < 2 || rows < 1 || cols > term_max_cols || rows > term_max_rows || cols * rows > 32768)
      return -1;
    if (!text_ok(cwd, 4096, true))
      return -3;
    if (argc > 32 || (argc > 0 && !argv))
      return -3;
    std::vector<std::string> vec;
    vec.reserve(argc);
    for (uint32_t i = 0; i < argc; i++) {
      if (!text_ok(argv[i], 1024, false))
        return -3;
      vec.emplace_back(argv[i]);
    }
    return send_request(handle, request_id,
                        TerminalCreate{uint16_t(cols), uint16_t(rows), cwd,
                                       std::move(vec)});
  });
}

GX_API int gx_side2_terminal_create(void *handle, uint64_t request_id,
                                    uint32_t cols, uint32_t rows,
                                    const char *cwd) {
  return gx_side2_terminal_create_argv(handle, request_id, cols, rows, cwd,
                                       nullptr, 0);
}

GX_API int gx_side2_terminal_close(void *handle, uint64_t request_id,
                                   uint64_t session_id, int32_t signal) {
  return guarded([&] {
    if (!session_id)
      return -1;
    if (signal < 0 || signal >= 64)
      return -3;
    return send_request(handle, request_id,
                        TerminalClose{SessionId{session_id}, signal});
  });
}

GX_API int gx_side2_terminal_clear_flags(void *handle, uint64_t request_id,
                                         uint64_t session_id) {
  return guarded([&] {
    if (!session_id)
      return -1;
    return send_request(handle, request_id,
                        TerminalClearFlags{SessionId{session_id}});
  });
}

GX_API int gx_side2_image_fetch(void *handle, uint64_t request_id,
                                const char *path, const char *cwd,
                                uint32_t max_bytes) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c || !request_id || (request_id & internal_bit))
      return -1;
    if (!text_ok(path, 4096, false) || !text_ok(cwd, 4096, true))
      return -3;
    if (c->state.load() != Connected)
      return -2;
    uint32_t cap = max_bytes == 0
                       ? uint32_t(2 * 1024 * 1024)
                       : uint32_t(std::min<size_t>(max_bytes, image_fetch_max_cap));
    auto bytes = encode({{request_id}, ImageFetch{path, cwd ? cwd : "", cap}});
    {
      std::lock_guard lock(c->out_mu);
      if (c->state.load() != Connected || c->stop.load())
        return -2;
      if (c->daemon_version.load(std::memory_order_acquire) <
          image_fetch_server_revision)
        return -5;
      c->outgoing.push_back(std::move(bytes));
    }
    wake(*c);
    return 0;
  });
}

GX_API int gx_side2_fleet_peers_list(void *handle, uint64_t request_id) {
  return guarded([&] {
    return send_request(handle, request_id, FleetPeersList{});
  });
}

GX_API int gx_side2_fleet_peer_upsert(void *handle, uint64_t request_id,
                                      const char *id, const char *label,
                                      const char *ssh, int auto_connect) {
  return guarded([&] {
    if (!text_ok(id, 128, false) || !text_ok(label, 256, true) ||
        !text_ok(ssh, 256, false))
      return -3;
    std::string lbl = (label && *label) ? std::string(label) : std::string(id);
    FleetPeerSpec spec{id, lbl, ssh, {}, {}, auto_connect != 0};
    return send_request(handle, request_id, FleetPeerUpsert{std::move(spec)});
  });
}

GX_API int gx_side2_fleet_peer_remove(void *handle, uint64_t request_id,
                                      const char *id) {
  return guarded([&] {
    if (!text_ok(id, 128, false))
      return -3;
    return send_request(handle, request_id, FleetPeerRemove{id});
  });
}

GX_API int gx_side2_fleet_peer_reconnect(void *handle, uint64_t request_id,
                                         const char *id) {
  return guarded([&] {
    if (!text_ok(id, 128, false))
      return -3;
    return send_request(handle, request_id, FleetPeerReconnect{id});
  });
}

// Rename a terminal pane (or clear its custom name with "").
// Requires a connected daemon speaking protocol revision >= 7
// (side2::terminal_rename_server_revision).
// Returns 0 when queued, -1 for bad handle/request_id/session_id, -2 when not
// connected, -3 for null/oversized/non-UTF-8 name, -5 when the daemon is < rev 7.
GX_API int gx_side2_terminal_rename(void *handle, uint64_t request_id,
                                    uint64_t session_id, const char *name) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c || !request_id || (request_id & internal_bit) || !session_id)
      return -1;
    if (!text_ok(name, 256, true))
      return -3;
    if (c->state.load() != Connected)
      return -2;
    auto bytes =
        encode({{request_id}, TerminalRename{SessionId{session_id}, name}});
    {
      std::lock_guard lock(c->out_mu);
      if (c->state.load() != Connected || c->stop.load())
        return -2;
      if (c->daemon_version.load(std::memory_order_acquire) <
          terminal_rename_server_revision)
        return -5;
      c->outgoing.push_back(std::move(bytes));
    }
    wake(*c);
    return 0;
  });
}

// Read-only. While a buffer is watched the I/O thread keeps its text,
// highlights, proposals, diagnostics and annotations flowing as events, and
// re-reads them after every reconnect. Watching again re-reads it now.
GX_API int gx_side2_watch_buffer(void *handle, uint64_t buffer_id, int on) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c || buffer_id > fetch_id_mask)
      return -1;
    {
      std::lock_guard lock(c->out_mu);
      c->watch_ops.emplace_back(buffer_id, on != 0);
    }
    wake(*c);
    return 0;
  });
}

// --- Transcripts (ABI 5) -----------------------------------------------------

GX_API int gx_side2_transcript_find(void *handle, uint64_t request_id,
                                    uint64_t session_id, const char *harness,
                                    const char *cwd,
                                    const char *external_session_id) {
  return guarded([&] {
    std::string h = harness ? harness : "";
    std::string d = cwd ? cwd : "";
    std::string ext = external_session_id ? external_session_id : "";
    if (!valid_utf8(h) || !valid_utf8(d) || !valid_utf8(ext))
      return -3;
    return send_request(handle, request_id,
                        TranscriptFind{SessionId{session_id}, std::move(h),
                                       std::move(d), std::move(ext)});
  });
}

GX_API int gx_side2_transcript_tail(void *handle, uint64_t request_id,
                                    const char *path, uint64_t offset,
                                    uint32_t max_bytes) {
  return guarded([&] {
    if (!text_ok(path, 4096, false))
      return -3;
    return send_request(handle, request_id,
                        TranscriptTail{path, offset,
                                       max_bytes ? max_bytes : 262144u});
  });
}

GX_API int gx_side2_transcript_watch(void *handle, uint64_t request_id,
                                     const char *path, uint64_t offset,
                                     uint32_t max_bytes) {
  return guarded([&] {
    if (!text_ok(path, 4096, false))
      return -3;
    return send_request(handle, request_id,
                        TranscriptWatch{path, offset,
                                        max_bytes ? max_bytes : 262144u});
  });
}

GX_API int gx_side2_transcript_unwatch(void *handle, uint64_t request_id,
                                       const char *path) {
  return guarded([&] {
    if (!text_ok(path, 4096, false))
      return -3;
    return send_request(handle, request_id, TranscriptUnwatch{path});
  });
}

// --- Terminals ---------------------------------------------------------------

// Changes whenever any attached terminal has something new to paint or
// report. Valid for the life of the process: one memory read per idle step.
GX_API const uint32_t *gx_side2_term_serial_ptr(void) {
  return reinterpret_cast<const uint32_t *>(&g_term_serial);
}

// Set the wake callback of one client, or with a null CTX the default for
// every client that has none of its own. CB runs on the client's I/O thread
// each time that thread has queued events or terminal frames, so it must be
// async-safe C such as the HAL's wake function. A null CB clears it.
GX_API void generix_side2_set_wake_callback(void *ctx, void (*cb)(void *),
                                            void *user) {
  auto *c = static_cast<Client *>(ctx);
  std::lock_guard setter(g_wake_setter);
  std::unique_lock lock(g_wake_mu);
  auto &target = c ? c->local_wake : g_wake;
  target.replacing = true;
  g_wake_drained.wait(lock, [&]{ return !target.active; });
  target.user = user;
  target.cb = cb;
  target.replacing = false;
  g_wake_drained.notify_all();
}

// Read-only. Attach as an observer: side2d sends this client the terminal's
// frames, and the terminal keeps its size. The grid exists from this call on
// and is attached again after every reconnect. ON = 0 detaches and frees it.
GX_API int gx_side2_terminal_attach(void *handle, uint64_t session_id, int on) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c || !session_id || session_id > fetch_id_mask)
      return -1;
    {
      std::lock_guard lock(c->term_mu);
      if (on) {
        auto &slot = c->terms[session_id];
        if (!slot) {
          slot = std::make_shared<Term>();
          slot->session = session_id;
        }
      } else if (!c->terms.erase(session_id)) {
        return 0;
      }
    }
    g_term_serial.fetch_add(1, std::memory_order_release);
    {
      std::lock_guard lock(c->out_mu);
      c->term_ops.emplace_back(session_id, on != 0);
    }
    wake(*c);
    return 0;
  });
}

// The three calls below type into, or resize, a terminal the user is looking
// at: each needs the terminal attached, and not refused by side2d, and
// returns -1 without it, -2 when not connected and -3 for input side2d would
// refuse.
int send_term_input(void *handle, uint64_t session_id, Message m, uint64_t request = 0) {
  auto *c = static_cast<Client *>(handle);
  if (!c) return -1;
  const auto generation = c->connection_generation.load();
  auto t = c->find_term(session_id);
  if (!t)
    return -1;
  {
    std::lock_guard lock(t->mu);
    if (t->state == TermMissing)
      return -1;
  }
  if (c->state.load() != Connected)
    return -2;
  if (!request) request = internal_bit | (uint64_t(FetchTermInput) << fetch_shift) | session_id;
  return enqueue_request(*c, generation, request, std::move(m));
}

// One key, for side2d's own encoder: it knows the terminal's cursor-key and
// keyboard-protocol modes. KEY is a Ghostty key code, MODS Ghostty's bits
// (1 shift, 2 ctrl, 4 alt, 8 super), ACTION 1 press or 2 repeat.
GX_API int gx_side2_terminal_key(void *handle, uint64_t session_id, uint32_t key,
                                 uint32_t action, uint32_t mods,
                                 const char *utf8) {
  return guarded([&] {
    std::string text = utf8 ? utf8 : "";
    if (key > ghostty_key_max || action > 2 || text.size() > input_cap ||
        !valid_utf8(text))
      return -3;
    return send_term_input(handle, session_id,
                           TerminalKeyEvent{SessionId{session_id}, key,
                                            uint8_t(action), uint16_t(mods),
                                            std::move(text)});
  });
}

// Raw bytes for the terminal's input, exactly as given.
GX_API int gx_side2_terminal_input(void *handle, uint64_t session_id,
                                   const uint8_t *bytes, uint32_t len) {
  return guarded([&] {
    if (!bytes || !len || len > paste_cap)
      return -3;
    return send_term_input(
        handle, session_id,
        TerminalInputBytes{SessionId{session_id},
                           std::string(reinterpret_cast<const char *>(bytes),
                                       len)});
  });
}

// Claim the terminal's size. Every other side2 client sees the change, so
// this is never sent by attaching: only by the user's own request.
GX_API int gx_side2_terminal_resize_request(void *handle, uint64_t request, uint64_t session_id,
                                    uint32_t cols, uint32_t rows,
                                    uint32_t cell_w_px, uint32_t cell_h_px) {
  return guarded([&] {
    if ((request & internal_bit) || cols < 2 || rows < 1 || cols > term_max_cols ||
        rows > term_max_rows || cols * rows > 32768 || cell_w_px > 255 || cell_h_px > 255)
      return -3;
    return send_term_input(handle, session_id,
                           TerminalResize{SessionId{session_id}, uint16_t(cols),
                                          uint16_t(rows), uint16_t(cell_w_px),
                                          uint16_t(cell_h_px)}, request);
  });
}

GX_API int gx_side2_terminal_resize(void *handle, uint64_t session_id,
                                    uint32_t cols, uint32_t rows,
                                    uint32_t cell_w_px, uint32_t cell_h_px) {
  return gx_side2_terminal_resize_request(handle, 0, session_id, cols, rows, cell_w_px, cell_h_px);
}

// Move the view through the scrollback. MODE 0: AMOUNT lines (positive is
// back in time), 1: follow the live tail, 2: AMOUNT pages, 3: the oldest
// line. Returns the new distance from the tail in lines, or -1. History the
// view now needs is read from side2d in the background.
GX_API int64_t gx_side2_term_scroll(void *handle, uint64_t session_id, int mode,
                                    int64_t amount) {
  try {
    auto *c = static_cast<Client *>(handle);
    if (!c) return -1;
    const auto generation = c->connection_generation.load();
    auto t = c->find_term(session_id);
    if (!t)
      return -1;
    std::optional<TerminalScrollbackRead> read;
    int64_t offset;
    {
      std::lock_guard lock(t->mu);
      const int64_t far = int64_t(1) << 48; // more lines than any history holds
      int64_t total = int64_t(std::min<uint64_t>(t->sb_total, uint64_t(far))),
              page = std::max<int64_t>(1, int64_t(t->rows) - 1);
      amount = std::clamp<int64_t>(amount, -far, far);
      // A scroll still waiting for the total counts from where it was going.
      offset = t->want >= 0 ? t->want : int64_t(t->offset);
      switch (mode) {
      case 0:
        offset += amount;
        break;
      case 1:
        offset = 0;
        break;
      case 2:
        offset += amount * page;
        break;
      case 3:
        offset = far;
        break;
      default:
        return -1;
      }
      // Lines may have scrolled into the history since side2d last said how
      // many there are. A scroll past the known total asks again and is
      // finished by apply_history.
      bool ask = offset > total && t->sb_stale;
      t->want = ask ? std::max<int64_t>(offset, 0) : -1;
      offset = std::clamp<int64_t>(offset, 0, total);
      if (uint64_t(offset) != t->offset) {
        t->offset = uint64_t(offset);
        t->mark_all();
        g_term_serial.fetch_add(1, std::memory_order_release);
      }
      if (c->state.load() == Connected) {
        read = history_request(*t);
        if (!read && ask && !t->sb_waiting) {
          t->sb_waiting = true;
          t->sb_req_start = UINT32_MAX;
          t->sb_req_frames = t->frames;
          read = TerminalScrollbackRead{SessionId{session_id}, UINT32_MAX, 0};
        }
      } else {
        t->want = -1;
      }
      if (read && enqueue_request(*c, generation,
          internal_bit | (uint64_t(FetchTermHistory) << fetch_shift) | session_id, *read) != 0)
        t->sb_waiting = false;
    }
    return offset;
  } catch (...) {
    return -1;
  }
}

struct gx_term_info {
  uint32_t state, cols, rows, cursor_x, cursor_y, cursor_visible, cursor_style,
      screen;
  uint32_t dirty_rows, history_known, history_waiting, reserved;
  uint64_t generation, history_total, offset, frames, full_frames, rows_updated,
      input_errors, history_reads;
};
static_assert(sizeof(gx_term_info) == 112);

GX_API int gx_side2_term_info(void *handle, uint64_t session_id,
                              gx_term_info *out) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    auto t = c ? c->find_term(session_id) : nullptr;
    if (!t || !out)
      return -1;
    std::lock_guard lock(t->mu);
    *out = {t->state,
            t->cols,
            t->rows,
            t->cursor.x,
            t->cursor.y,
            t->cursor.visible,
            t->cursor.style,
            t->screen,
            t->dirty_count(),
            t->sb_known,
            t->sb_waiting,
            0,
            t->generation,
            t->sb_total,
            t->offset,
            t->frames,
            t->full_frames,
            t->rows_updated,
            t->input_errors,
            t->sb_reads};
    return 0;
  });
}

// Why side2d last refused this terminal (attach or input). Returns the length.
GX_API int gx_side2_term_error(void *handle, uint64_t session_id, char *out,
                               uint32_t cap) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    auto t = c ? c->find_term(session_id) : nullptr;
    if (!t || !out || !cap)
      return -1;
    std::lock_guard lock(t->mu);
    size_t n = std::min<size_t>(t->error.size(), cap - 1);
    memcpy(out, t->error.data(), n);
    out[n] = 0;
    return int(n);
  });
}

// The text of one view row as UTF-8, trailing blanks removed. Returns the
// length, -1 for no such row and -2 when it does not fit.
GX_API int gx_side2_term_row_text(void *handle, uint64_t session_id,
                                  uint32_t row, char *out, uint32_t cap) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    auto t = c ? c->find_term(session_id) : nullptr;
    if (!t || !out || !cap)
      return -1;
    std::lock_guard lock(t->mu);
    if (row >= t->rows)
      return -1;
    std::string text;
    if (const GxCell *cells = t->view_row(row))
      for (uint32_t i = 0; i < t->cols; i++) {
        const GxCell &cell = cells[i];
        if (((cell.flags >> 8) & 3) >= 2)
          continue;
        char s[8];
        if (cell.cp < 0x20) {
          text += ' ';
          continue;
        }
        text.append(s, put_utf8(s, cell.cp));
        if (cell.cp2 > 0x20)
          text.append(s, put_utf8(s, cell.cp2));
      }
    while (!text.empty() && text.back() == ' ')
      text.pop_back();
    if (text.size() >= cap)
      return -2;
    memcpy(out, text.c_str(), text.size() + 1);
    return int(text.size());
  });
}

// One view cell: code point, foreground, background (tag << 24 | value: 0
// default, 1 palette index, 2 RGB) and flags. Returns 0, or -1 for no cell.
GX_API int gx_side2_term_cell(void *handle, uint64_t session_id, uint32_t row,
                              uint32_t col, uint32_t *out4) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    auto t = c ? c->find_term(session_id) : nullptr;
    if (!t || !out4)
      return -1;
    std::lock_guard lock(t->mu);
    const GxCell *cells = t->view_row(row);
    if (!cells || col >= t->cols)
      return -1;
    out4[0] = cells[col].cp;
    out4[1] = cells[col].fg;
    out4[2] = cells[col].bg;
    out4[3] = cells[col].flags;
    return 0;
  });
}

// Paint a terminal into a premultiplied BGRA canvas of CANVAS_W x CANVAS_H
// pixels. With FULL = 0 only the rows that changed since they were last
// painted are drawn; with FULL = 1 every row and the margin around the grid.
// Painting is confined to VIEW's grid area and clip. A row stops being dirty
// once all of it that the grid area shows has been painted. OUT_RECT receives
// the bounding box of what was painted as x, y, w, h (all zero for nothing),
// ready for a sub-rectangle texture upload. Returns the number of rows
// painted, or -1.
GX_API int generix_side2_paint_terminal(void *ctx, uint64_t session_id,
                                        uint32_t *bgra, int canvas_w,
                                        int canvas_h, const gx_term_view *view,
                                        int full, int32_t *out_rect) {
  return guarded([&] {
    if (out_rect)
      memset(out_rect, 0, 4 * sizeof(int32_t));
    auto *c = static_cast<Client *>(ctx);
    auto t = c ? c->find_term(session_id) : nullptr;
    if (!t || !bgra || !view || canvas_w <= 0 || canvas_h <= 0 ||
        view->cell_w <= 0 || view->cell_h <= 0)
      return -1;
    std::lock_guard lock(t->mu);
    return paint_terminal(*t, bgra, canvas_w, canvas_h, *view, full, out_rect);
  });
}

GX_API uint64_t gx_side2_counter(void *handle, int which) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return 0;
  switch (which) {
  case 0:
    return c->dropped_events.load();
  case 1:
    return c->ignored_frames.load();
  case 2:
    return c->unknown_frames.load();
  case 3:
    return c->connect_attempts.load();
  case 4:
    return c->wakes.load();
  default:
    return 0;
  }
}

// Encode a named sample message with side2's real encoder. Returns the frame
// length, 0 for an unknown name, or -1 when it does not fit.
GX_API int gx_side2_fixture(const char *name, uint8_t *out, uint32_t cap) {
  return guarded([&] {
    auto p = fixture(name ? name : "");
    if (!p)
      return 0;
    auto bytes = encode(*p);
    if (bytes.size() > cap)
      return -1;
    memcpy(out, bytes.data(), bytes.size());
    return int(bytes.size());
  });
}

// Decode one wire frame (length prefix included) into an event record.
// Returns the record length, 0 when the message is ignored, -1 on a malformed
// frame and -2 when the record does not fit.
GX_API int gx_side2_frame_to_event(const uint8_t *frame, uint32_t len,
                                   uint8_t *out, uint32_t cap) {
  return guarded([&] {
    if (!frame || len < 4)
      return -1;
    std::span<const uint8_t> all(frame, len);
    if (payload_size(all.first(4)) != len - 4)
      return -1;
    std::map<uint64_t, bool> dirty;
    auto ev = translate(decode(all.subspan(4)), dirty, nullptr, false);
    if (!ev)
      return 0;
    if (ev->b.size() > cap)
      return -2;
    memcpy(out, ev->b.data(), ev->b.size());
    return int(ev->b.size());
  });
}
