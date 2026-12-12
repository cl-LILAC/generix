// libgenerix_side2.so: passive side2d client for the Generix compositor.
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
//   * No C++ exception crosses an extern "C" boundary.
//
// Event records are little-endian and independent of side2's wire layout:
//   u32 kind, u32 flags, u64 request_id, body...
// Strings are u32 byte length followed by UTF-8 bytes.
#include "shared/protocol.hpp"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <map>
#include <mutex>
#include <optional>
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

constexpr uint32_t abi_version = 1;
// The revision of the protocol.hpp this shim was compiled against. The
// handshake is pinned to it: Hello announces it and Welcome must echo it.
constexpr uint16_t built_revision = config_server_revision;
constexpr uint64_t internal_bit = uint64_t(1) << 63;
constexpr size_t ring_slots = 1024;
constexpr int handshake_timeout_ms = 6000;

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
};
enum ConnState : uint32_t {
  Disconnected = 0,
  Connecting = 1,
  Connected = 2,
  VersionMismatch = 3,
  Closed = 4,
};
constexpr uint32_t flag_full = 1; // a listing that replaces its set
// gx_side2_open flags.
constexpr uint32_t open_minimal = 1; // hydrate with WorkspaceGet + AgentStatusList only

std::atomic<uint32_t> g_pending{0};
static_assert(sizeof(std::atomic<uint32_t>) == sizeof(uint32_t));
static_assert(std::atomic<uint32_t>::is_always_lock_free);

struct Ev {
  std::vector<uint8_t> b;
  Ev(uint32_t kind, uint32_t flags, uint64_t req) {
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

// Translate one daemon message. Returns nothing for traffic a passive
// companion ignores (terminal frames, editor navigation, config sync...).
std::optional<Ev> translate(const Packet &p, std::map<uint64_t, bool> &dirty) {
  uint64_t req = p.request_id.value;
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
          for (auto &b : m.buffers)
            dirty[b.buffer_id.value] = b.dirty;
          Ev e(EvBuffers, flag_full, req);
          put_buffers(e, m.buffers);
          return e;
        } else if constexpr (std::is_same_v<T, BufferUpdated>) {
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

struct Slot {
  uint8_t *data{};
  uint32_t len{};
};

struct Client {
  std::string path, name;
  int backoff_min_ms, backoff_max_ms;
  uint32_t open_flags{};
  pthread_t thread{};
  bool started{};
  int wake_fd{-1};
  std::atomic<bool> stop{false}, kick{false}, want_refresh{false};
  std::atomic<uint32_t> state{Disconnected};
  std::atomic<uint64_t> dropped_events{0}, ignored_frames{0},
      unknown_frames{0}, connect_attempts{0};

  // SPSC ring: the I/O thread advances tail, the consumer advances head.
  Slot ring[ring_slots];
  std::atomic<uint32_t> head{0}, tail{0};
  std::atomic<bool> overflow{false};

  std::mutex out_mu;
  std::deque<Bytes> outgoing;

  // I/O thread only.
  int fd{-1};
  Bytes incoming, sending;
  size_t send_pos{};
  std::map<uint64_t, bool> dirty;
  uint32_t attempt{};
  int sync_waiting{};
  uint64_t daemon_id{};
  uint32_t daemon_version{};
  ConnState last_state{Closed};
  std::string last_message;

  bool publish(Ev &&e) {
    uint32_t t = tail.load(std::memory_order_relaxed);
    uint32_t next = (t + 1) % ring_slots;
    if (next == head.load(std::memory_order_acquire)) {
      overflow.store(true);
      dropped_events.fetch_add(1);
      return false;
    }
    auto *copy = static_cast<uint8_t *>(malloc(e.b.size()));
    if (!copy) {
      overflow.store(true);
      dropped_events.fetch_add(1);
      return false;
    }
    memcpy(copy, e.b.data(), e.b.size());
    ring[t] = {copy, uint32_t(e.b.size())};
    tail.store(next, std::memory_order_release);
    g_pending.fetch_add(1, std::memory_order_release);
    return true;
  }
  void set_state(ConnState s, uint32_t retry_ms, const std::string &message) {
    state.store(s);
    // A daemon that stays down retries quietly: one event per distinct cause.
    if (s == last_state && message == last_message)
      return;
    last_state = s;
    last_message = message;
    publish(state_event(s, 0, attempt, retry_ms, daemon_id, daemon_version,
                        message));
  }
  void queue_internal(uint64_t id, Message m) {
    std::lock_guard lock(out_mu);
    outgoing.push_back(encode({{internal_bit | id}, std::move(m)}));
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
    if (fd >= 0)
      close(fd);
    fd = -1;
    incoming.clear();
    sending.clear();
    send_pos = 0;
    sync_waiting = 0;
    dirty.clear();
    std::lock_guard lock(out_mu);
    outgoing.clear();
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

void handle(Client &c, const Packet &p) {
  uint64_t req = p.request_id.value;
  if (c.state.load() == Connecting) {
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
    c.daemon_id = w->daemon_id.value;
    c.daemon_version = w->version;
    if (w->version != built_revision)
      throw Failure{VersionMismatch,
                    "side2d speaks protocol revision " +
                        std::to_string(w->version) + ", this shim was built for " +
                        std::to_string(built_revision) +
                        "; rebuild libgenerix_side2.so (make side2) and "
                        "restart Generix"};
    c.set_state(Connected, 0, "");
    Ev terminals(EvTerminals, flag_full, 0);
    put_terminals(terminals, w->terminals);
    c.publish(std::move(terminals));
    for (auto &b : w->buffers)
      c.dirty[b.buffer_id.value] = b.dirty;
    Ev buffers(EvBuffers, flag_full, 0);
    put_buffers(buffers, w->buffers);
    c.publish(std::move(buffers));
    c.request_snapshot(false);
    return;
  }
  if (req & internal_bit) {
    uint64_t id = req & ~internal_bit;
    if (auto *err = std::get_if<ErrorResponse>(&p.message)) {
      if (id == 2)
        throw Failure{VersionMismatch,
                      "side2d does not support Spaces/Tabs: " + err->message};
      // Agent status and prompt listings are optional on older daemons.
    } else {
      Packet as_push{{}, p.message};
      if (auto ev = translate(as_push, c.dirty))
        c.publish(std::move(*ev));
    }
    if (c.sync_waiting > 0 && --c.sync_waiting == 0) {
      c.attempt = 0;
      c.publish(Ev(EvSynced, 0, 0));
    }
    return;
  }
  if (auto ev = translate(p, c.dirty))
    c.publish(std::move(*ev));
  else
    c.ignored_frames.fetch_add(1);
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
  c.incoming.erase(c.incoming.begin(), c.incoming.begin() + pos);
}

bool flush_output(Client &c) { // true when everything queued was written
  for (;;) {
    if (c.send_pos == c.sending.size()) {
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

int64_t now_ms() {
  return std::chrono::duration_cast<std::chrono::milliseconds>(
             std::chrono::steady_clock::now().time_since_epoch())
      .count();
}

void session(Client &c) {
  open_socket(c);
  c.state.store(Connecting);
  {
    std::lock_guard lock(c.out_mu);
    c.outgoing.push_back(
        encode({{internal_bit | 1}, Hello{built_revision, c.name}}));
  }
  int64_t deadline = now_ms() + handshake_timeout_ms;
  while (!c.stop.load()) {
    bool flushed = flush_output(c);
    pollfd fds[2] = {{c.fd, short(POLLIN | (flushed ? 0 : POLLOUT)), 0},
                     {c.wake_fd, POLLIN, 0}};
    int timeout = -1;
    if (c.state.load() == Connecting || c.sync_waiting > 0) {
      int64_t left = deadline - now_ms();
      if (left <= 0)
        throw Failure{Disconnected, "side2d handshake timed out"};
      timeout = int(left);
    }
    int rc = poll(fds, 2, timeout);
    if (rc < 0 && errno != EINTR)
      throw Failure{Disconnected, std::string("poll: ") + strerror(errno)};
    if (rc <= 0)
      continue;
    if (fds[1].revents)
      drain_wake(c);
    if (fds[0].revents & (POLLIN | POLLHUP | POLLERR))
      read_frames(c);
    if (c.state.load() != Connected)
      continue;
    // The consumer fell behind and events were dropped: every category is a
    // full replacement, so one fresh snapshot converges again.
    bool resync = c.want_refresh.exchange(false);
    if (c.overflow.load() && c.head.load() == c.tail.load()) {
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
    // A revision mismatch cannot heal without a daemon or shim rebuild.
    int wait = failure.state == VersionMismatch ? c.backoff_max_ms : delay;
    try {
      c.set_state(failure.state, uint32_t(wait), failure.message);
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
  if (name == "error-version")
    return Packet{{1},
                  ErrorResponse{ErrorCode::Version,
                                "unsupported protocol version"}};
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

GX_API void *gx_side2_open(const char *socket_path, const char *client_name,
                           int backoff_min_ms, int backoff_max_ms,
                           uint32_t flags) {
  Client *c = nullptr;
  try {
    c = new Client;
    c->path = socket_path ? socket_path : "";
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

GX_API void gx_side2_close(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return;
  try {
    c->stop.store(true);
    wake(*c);
    if (c->started)
      pthread_join(c->thread, nullptr);
    c->drop_connection();
    for (uint32_t h = c->head.load(); h != c->tail.load();
         h = (h + 1) % ring_slots) {
      free(c->ring[h].data);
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
  *data = c->ring[h].data;
  *len = c->ring[h].len;
  return 1;
}

GX_API void gx_side2_pop_event(void *handle) {
  auto *c = static_cast<Client *>(handle);
  if (!c)
    return;
  uint32_t h = c->head.load(std::memory_order_relaxed);
  if (h == c->tail.load(std::memory_order_acquire))
    return;
  free(c->ring[h].data);
  c->ring[h] = {};
  c->head.store((h + 1) % ring_slots, std::memory_order_release);
  g_pending.fetch_sub(1, std::memory_order_release);
  if (c->overflow.load())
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

// The only mutating request of the passive companion: the user's own answer
// to an agent question. Returns -2 when not connected.
GX_API int gx_side2_answer_prompt(void *handle, uint64_t request_id,
                                  uint64_t prompt_id, uint64_t prompt_epoch,
                                  const char *idempotency_key,
                                  int32_t option_index) {
  return guarded([&] {
    auto *c = static_cast<Client *>(handle);
    if (!c || !request_id || (request_id & internal_bit) || !idempotency_key)
      return -1;
    if (c->state.load() != Connected)
      return -2;
    auto bytes = encode({{request_id},
                         PromptAnswer{prompt_id, prompt_epoch, idempotency_key,
                                      option_index}});
    {
      std::lock_guard lock(c->out_mu);
      c->outgoing.push_back(std::move(bytes));
    }
    wake(*c);
    return 0;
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
    auto ev = translate(decode(all.subspan(4)), dirty);
    if (!ev)
      return 0;
    if (ev->b.size() > cap)
      return -2;
    memcpy(out, ev->b.data(), ev->b.size());
    return int(ev->b.size());
  });
}
