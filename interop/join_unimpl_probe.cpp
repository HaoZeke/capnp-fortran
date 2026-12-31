// Live TwoParty peer for Cap'n Proto 1.4.0.
// Sends Join, obsoleteSave, obsoleteDelete, an unknown tag, a Join
// whose body pointer is out of bounds, and a Join whose body holds a
// capability pointer. Prints each request frame and the peer's reply
// frame as hex. A following Bootstrap shows whether the connection
// is still served.
#include <capnp/message.h>
#include <capnp/rpc-twoparty.h>
#include <capnp/rpc.capnp.h>
#include <capnp/serialize.h>
#include <kj/async-io.h>
#include <kj/debug.h>
#include <arpa/inet.h>
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <unistd.h>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <atomic>
#include <chrono>
#include <fstream>
#include <string>
#include <thread>
#include <vector>

namespace {

void write_full(int fd, const uint8_t* p, size_t n) {
  while (n > 0) {
    ssize_t k = ::send(fd, p, n, MSG_NOSIGNAL);
    if (k < 0) {
      if (errno == EINTR) continue;
      std::perror("send");
      return;
    }
    p += k;
    n -= static_cast<size_t>(k);
  }
}

// Read one framed message. Returns false on EOF or timeout.
bool read_frame(int fd, std::vector<uint8_t>& out, int timeout_ms) {
  out.clear();
  auto take = [&](size_t n) -> bool {
    size_t got = 0;
    std::vector<uint8_t> buf(n);
    while (got < n) {
      pollfd pfd;
      pfd.fd = fd;
      pfd.events = POLLIN;
      int pr = ::poll(&pfd, 1, timeout_ms);
      if (pr == 0) return false;
      if (pr < 0) {
        if (errno == EINTR) continue;
        return false;
      }
      ssize_t k = ::recv(fd, buf.data() + got, n - got, 0);
      if (k < 0) {
        if (errno == EINTR) continue;
        return false;
      }
      if (k == 0) return false;
      got += static_cast<size_t>(k);
    }
    out.insert(out.end(), buf.begin(), buf.end());
    return true;
  };
  if (!take(4)) return false;
  uint32_t raw = 0;
  std::memcpy(&raw, out.data(), 4);
  uint32_t nsegs = raw + 1;
  uint64_t header = (1ull + nsegs) * 4ull;
  header = (header + 7ull) / 8ull * 8ull;
  if (header > 4 && !take(header - 4)) return false;
  uint64_t words = 0;
  for (uint32_t i = 0; i < nsegs; i++) {
    uint32_t sz = 0;
    std::memcpy(&sz, out.data() + 4 + i * 4, 4);
    words += sz;
  }
  if (words > 0 && !take(words * 8)) return false;
  return true;
}

void print_hex(const char* label, const std::vector<uint8_t>& b) {
  std::printf("%s %zu\n", label, b.size());
  if (b.size() > 256) {
    std::printf("HEX_OMITTED\n");
    return;
  }
  for (size_t i = 0; i < b.size(); i++) {
    std::printf("%02x", b[i]);
  }
  std::printf("\n");
}

void decode_reply(const std::vector<uint8_t>& frame) {
  if (frame.empty()) {
    std::printf("DECODE empty\n");
    return;
  }
  kj::ArrayPtr<const capnp::word> words(
      reinterpret_cast<const capnp::word*>(frame.data()),
      frame.size() / sizeof(capnp::word));
  capnp::FlatArrayMessageReader reader(words);
  auto msg = reader.getRoot<capnp::rpc::Message>();
  std::printf("WHICH %u\n", static_cast<unsigned>(msg.which()));
  if (msg.which() == capnp::rpc::Message::ABORT) {
    auto ex = msg.getAbort();
    std::printf("ABORT_TYPE %u\n", static_cast<unsigned>(ex.getType()));
    auto reason = ex.getReason();
    std::printf("ABORT_REASON %.*s\n", static_cast<int>(reason.size()), reason.cStr());
  } else if (msg.which() == capnp::rpc::Message::UNIMPLEMENTED) {
    auto inner = msg.getUnimplemented();
    std::printf("INNER %u\n", static_cast<unsigned>(inner.which()));
  } else if (msg.which() == capnp::rpc::Message::RETURN) {
    std::printf("RETURN q=%u\n", msg.getReturn().getAnswerId());
  }
}

std::vector<uint8_t> flatten(capnp::MallocMessageBuilder& mb) {
  kj::Array<capnp::word> flat = capnp::messageToFlatArray(mb);
  std::vector<uint8_t> out(flat.size() * sizeof(capnp::word));
  std::memcpy(out.data(), flat.begin(), out.size());
  return out;
}

std::vector<uint8_t> make_join() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(7);
  join.initTarget().setImportedCap(3);
  auto part = join.getKeyPart().initAsAnyStruct(1, 0);
  uint32_t n = 11;
  std::memcpy(part.getDataSection().begin(), &n, sizeof(n));
  return flatten(mb);
}

std::vector<uint8_t> make_obsolete_save() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto body = root.initObsoleteSave().initAsAnyStruct(1, 0);
  uint32_t n = 42;
  std::memcpy(body.getDataSection().begin(), &n, sizeof(n));
  return flatten(mb);
}

std::vector<uint8_t> make_obsolete_delete() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto body = root.initObsoleteDelete().initAsAnyStruct(1, 0);
  uint32_t n = 43;
  std::memcpy(body.getDataSection().begin(), &n, sizeof(n));
  return flatten(mb);
}

std::vector<uint8_t> make_unknown() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto body = root.initObsoleteDelete().initAsAnyStruct(1, 0);
  uint32_t n = 44;
  std::memcpy(body.getDataSection().begin(), &n, sizeof(n));
  capnp::AnyStruct::Builder generic = capnp::toAny(root);
  uint16_t tag = 77;
  std::memcpy(generic.getDataSection().begin(), &tag, sizeof(tag));
  return flatten(mb);
}

std::vector<uint8_t> make_bad_join() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(9);
  join.initTarget().setImportedCap(1);
  // A struct with one pointer. The pointer word is patched after flatten
  // so the copy walks an out-of-bounds struct pointer.
  join.getKeyPart().initAsAnyStruct(0, 1);
  auto flat = flatten(mb);
  // Last word of a single-segment message is that pointer, still null.
  // Write a struct pointer: kind 0, offset 8 words, 1 data word, 0 ptrs.
  // Offset is relative to the word after the pointer. 8 words past the end.
  if (flat.size() >= 8) {
    uint64_t word = 0;
    word |= (8ull << 2);          // offset
    word |= (1ull << 32);         // data words
    std::memcpy(flat.data() + flat.size() - 8, &word, 8);
  }
  return flat;
}

std::vector<uint8_t> make_cap_join() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(4);
  join.initTarget().setImportedCap(2);
  join.getKeyPart().initAsAnyStruct(0, 1);
  auto flat = flatten(mb);
  // Last word is the null pointer inside keyPart. Replace it with a
  // capability pointer, index 0. Kind OTHER is 3 in the low bits.
  if (flat.size() >= 8) {
    uint64_t word = 3ull;
    std::memcpy(flat.data() + flat.size() - 8, &word, 8);
  }
  return flat;
}

std::vector<uint8_t> set_last_word(std::vector<uint8_t> msg, uint64_t word) {
  if (msg.size() >= 8) {
    std::memcpy(msg.data() + msg.size() - 8, &word, 8);
  }
  return msg;
}

// A single-segment frame: grow its one segment by these words.
std::vector<uint8_t> append_words(std::vector<uint8_t> msg,
                                  const std::vector<uint64_t>& extra) {
  uint32_t nminus = 0;
  uint32_t size = 0;
  std::memcpy(&nminus, msg.data(), 4);
  std::memcpy(&size, msg.data() + 4, 4);
  if (nminus != 0) return msg;
  size += static_cast<uint32_t>(extra.size());
  std::memcpy(msg.data() + 4, &size, 4);
  for (uint64_t w : extra) {
    uint8_t b[8];
    std::memcpy(b, &w, 8);
    msg.insert(msg.end(), b, b + 8);
  }
  return msg;
}

// Put a second segment after a single-segment frame.
std::vector<uint8_t> with_second(std::vector<uint8_t> single,
                                 const std::vector<uint64_t>& seg1) {
  uint32_t size0 = 0;
  std::memcpy(&size0, single.data() + 4, 4);
  std::vector<uint8_t> seg0(single.begin() + 8, single.end());
  std::vector<uint8_t> out(16);
  uint32_t nminus = 1;
  uint32_t size1 = static_cast<uint32_t>(seg1.size());
  uint32_t pad = 0;
  std::memcpy(out.data(), &nminus, 4);
  std::memcpy(out.data() + 4, &size0, 4);
  std::memcpy(out.data() + 8, &size1, 4);
  std::memcpy(out.data() + 12, &pad, 4);
  out.insert(out.end(), seg0.begin(), seg0.end());
  for (uint64_t w : seg1) {
    uint8_t b[8];
    std::memcpy(b, &w, 8);
    out.insert(out.end(), b, b + 8);
  }
  return out;
}

uint64_t list_word(int esize, uint32_t count) {
  uint64_t w = 1ull;
  w |= static_cast<uint64_t>(esize) << 32;
  w |= static_cast<uint64_t>(count) << 35;
  return w;
}

std::vector<uint8_t> make_list_data() {
  // Byte list, count 8, offset 0: boundsCheck(..., totalWords).
  return set_last_word(make_bad_join(), list_word(2, 8));
}

std::vector<uint8_t> make_list_ptr() {
  // Pointer list, count 1, offset 0: boundsCheck(..., count * WORDS_PER_POINTER).
  return set_last_word(make_bad_join(), list_word(6, 1));
}

std::vector<uint8_t> make_comp_oob() {
  // Inline composite, one content word, no room for the tag.
  return set_last_word(make_bad_join(), list_word(7, 1));
}

std::vector<uint8_t> make_comp_tag() {
  // Tag word is a list pointer, so it is not a struct.
  // The list pointer is set before the body words are appended, so offset 0
  // lands on the tag.
  auto msg = set_last_word(make_bad_join(), list_word(7, 1));
  return append_words(msg, {1ull, 0ull});
}

std::vector<uint8_t> make_comp_over() {
  // One content word, tag claims two elements of one word each.
  uint64_t tag = (2ull << 2) | (1ull << 32);
  auto msg = set_last_word(make_bad_join(), list_word(7, 1));
  return append_words(msg, {tag, 0ull});
}

std::vector<uint8_t> make_other() {
  // OTHER with a bit above the capability mark.
  return set_last_word(make_bad_join(), 7ull);
}

std::vector<uint8_t> make_far_seg() {
  // Far pointer to segment 9. This message has only segment 0.
  return set_last_word(make_bad_join(), 2ull | (9ull << 32));
}

std::vector<uint8_t> make_far_pad() {
  // Single far to word 50 of a 1-word segment.
  auto msg = set_last_word(make_bad_join(), 2ull | (50ull << 3) | (1ull << 32));
  return with_second(msg, {0ull});
}

std::vector<uint8_t> make_dfar() {
  // Double far whose landing pad word is a struct pointer.
  auto msg = set_last_word(make_bad_join(), 2ull | 4ull | (1ull << 32));
  return with_second(msg, {0ull, 0ull});
}

std::vector<uint8_t> make_trav() {
  // List(Void) of 9000000 elements. The body is empty and the walk
  // exceeds the traversal limit.
  return set_last_word(make_bad_join(), list_word(0, 9000000));
}

std::vector<uint8_t> make_join_two(uint64_t w0, uint64_t w1) {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(9);
  join.initTarget().setImportedCap(1);
  // Two pointer slots. Both words are patched after flatten.
  join.getKeyPart().initAsAnyStruct(0, 2);
  auto flat = flatten(mb);
  if (flat.size() >= 16) {
    std::memcpy(flat.data() + flat.size() - 16, &w0, 8);
    std::memcpy(flat.data() + flat.size() - 8, &w1, 8);
  }
  return flat;
}

std::vector<uint8_t> make_cap_struct() {
  // Capability index 0, then a struct one data word past the segment.
  uint64_t st = (8ull << 2) | (1ull << 32);
  return make_join_two(3ull, st);
}

std::vector<uint8_t> make_cap_list() {
  // Capability index 0, then a byte list of 8 elements.
  return make_join_two(3ull, list_word(2, 8));
}

std::vector<uint8_t> make_void_list() {
  // List(Void) of 9000000 elements, then a byte list of 8 elements.
  return make_join_two(list_word(0, 9000000), list_word(2, 8));
}

std::vector<uint8_t> make_self_word() {
  // Struct pointer, offset -1, one data word, no pointer words.
  return set_last_word(make_bad_join(), 0x00000001fffffffcull);
}

std::vector<uint8_t> make_nest() {
  // Eighty nested one-pointer structs, past the nesting limit.
  // The last word is a non-null empty struct (offset 1, no body).
  std::vector<uint64_t> extra(80, 1ull << 48);
  extra.back() = 4ull;
  auto msg = set_last_word(make_bad_join(), 1ull << 48);
  return append_words(msg, extra);
}

std::vector<uint8_t> join_skeleton(int ptrs, unsigned first_words) {
  capnp::MallocMessageBuilder mb(first_words);
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(9);
  join.initTarget().setImportedCap(1);
  join.getKeyPart().initAsAnyStruct(0, ptrs);
  return flatten(mb);
}

void put_word(std::vector<uint8_t>& frame, size_t at, uint64_t word) {
  std::memcpy(frame.data() + at, &word, 8);
}

void fix_one_segment(std::vector<uint8_t>& frame) {
  uint32_t words = static_cast<uint32_t>((frame.size() - 8) / 8);
  std::memcpy(frame.data() + 4, &words, 4);
}

uint64_t struct_at(int32_t off, uint32_t dwords, uint32_t pwords) {
  uint64_t word = (static_cast<uint64_t>(static_cast<uint32_t>(off)) & 0x3fffffffu) << 2;
  word |= static_cast<uint64_t>(dwords) << 32;
  word |= static_cast<uint64_t>(pwords) << 48;
  return word;
}

// 3000 pointers at one 3000-word struct, then one struct past the segment.
// The frame is 48088 bytes. totalSize hits the traversal limit first.
std::vector<uint8_t> make_wide() {
  const int n = 3000;
  auto flat = join_skeleton(n + 1, 8000);
  size_t skel = flat.size();
  flat.resize(skel + static_cast<size_t>(n + 1) * 8, 0);
  fix_one_segment(flat);
  size_t p0 = skel - static_cast<size_t>(n + 1) * 8;
  for (int i = 0; i < n; i++) {
    put_word(flat, p0 + static_cast<size_t>(i) * 8, struct_at(n - i + 1, n, 0));
  }
  // One data word, 4000 words past the word after this pointer.
  put_word(flat, p0 + static_cast<size_t>(n) * 8, struct_at(4000, 1, 0));
  return flat;
}

// Pointer list: a capability, then 140 pointers at one 65535-word struct.
std::vector<uint8_t> make_cap140() {
  auto flat = join_skeleton(1, 70000);
  size_t skel = flat.size();
  const int elems = 141;
  const int body = 65535;
  flat.resize(skel + static_cast<size_t>(elems + body) * 8, 0);
  fix_one_segment(flat);
  put_word(flat, skel - 8, list_word(6, elems));
  size_t list = skel;
  put_word(flat, list, 3ull);
  size_t body_at = skel + static_cast<size_t>(elems) * 8;
  for (int i = 1; i < elems; i++) {
    size_t at = list + static_cast<size_t>(i) * 8;
    int off = static_cast<int>((body_at - (at + 8)) / 8);
    put_word(flat, at, struct_at(off, 65535, 0));
  }
  return flat;
}

// levels structs of two pointers, both aimed at the next struct.
// 32 levels is 584 bytes. 22 levels is past the traversal limit.
std::vector<uint8_t> make_fan(int levels) {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(9);
  join.initTarget().setImportedCap(1);
  join.getKeyPart().initAsAnyStruct(0, 2);
  auto flat = flatten(mb);
  int extra = levels - 1;
  size_t skel = flat.size();
  flat.resize(skel + static_cast<size_t>(extra) * 16, 0);
  fix_one_segment(flat);
  put_word(flat, skel - 16, struct_at(1, 0, 2));
  put_word(flat, skel - 8, struct_at(0, 0, 2));
  for (int i = 0; i < extra - 1; i++) {
    size_t base = skel + static_cast<size_t>(i) * 16;
    put_word(flat, base, struct_at(1, 0, 2));
    put_word(flat, base + 8, struct_at(0, 0, 2));
  }
  return flat;
}

// Join whose keyPart is one pointer slot, still null. The large
// fixtures overwrite that word and append the list body.
std::vector<uint8_t> make_key_skel() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto join = root.initJoin();
  join.setQuestionId(9);
  join.initTarget().setImportedCap(1);
  join.getKeyPart().initAsAnyStruct(0, 1);
  return flatten(mb);
}

// Inline-composite list in keyPart. `claim` is the list's content word
// count. One element of `data_words` (0 or 1) sits at the start of that
// claim; the rest of the claim is present so the bounds check passes.
std::vector<uint8_t> make_comp_claim(uint32_t claim, uint32_t data_words) {
  auto flat = make_key_skel();
  uint64_t list = list_word(7, claim);
  std::memcpy(flat.data() + flat.size() - 8, &list, 8);
  uint64_t tag = (1ull << 2) | (static_cast<uint64_t>(data_words) << 32);
  uint32_t words = static_cast<uint32_t>((flat.size() - 8) / 8) + claim + 1u;
  std::memcpy(flat.data() + 4, &words, 4);
  flat.reserve(flat.size() + (static_cast<size_t>(claim) + 1u) * 8u);
  uint8_t raw[8];
  std::memcpy(raw, &tag, 8);
  flat.insert(flat.end(), raw, raw + 8);
  flat.resize(flat.size() + static_cast<size_t>(claim) * 8u, 0);
  return flat;
}

// Pointer list of `n` single-far pointers, all aimed at one landing
// pad and one 1-word struct in this same segment.
std::vector<uint8_t> make_far_shared(uint32_t n) {
  auto flat = make_key_skel();
  uint32_t skel_words = static_cast<uint32_t>((flat.size() - 8) / 8);
  uint64_t list = list_word(6, n);
  std::memcpy(flat.data() + flat.size() - 8, &list, 8);
  uint32_t pad_at = skel_words + n;
  uint64_t far = 2ull | (static_cast<uint64_t>(pad_at) << 3);
  uint64_t pad = struct_at(0, 1, 0);
  uint32_t words = skel_words + n + 2u;
  std::memcpy(flat.data() + 4, &words, 4);
  size_t body = flat.size();
  flat.resize(body + (static_cast<size_t>(n) + 2u) * 8u, 0);
  for (uint32_t i = 0; i < n; i++) {
    std::memcpy(flat.data() + body + static_cast<size_t>(i) * 8u, &far, 8);
  }
  std::memcpy(flat.data() + body + static_cast<size_t>(n) * 8u, &pad, 8);
  return flat;
}

// Offset -1 struct sharing the parent's first pointer word.
std::vector<uint8_t> make_offset_struct(uint32_t dwords, uint32_t pwords, int parent_ptrs) {
  auto flat = join_skeleton(parent_ptrs, 1024);
  size_t need = static_cast<size_t>(dwords + pwords);
  size_t skel = flat.size();
  flat.resize(skel + need * 8, 0);
  fix_one_segment(flat);
  put_word(flat, skel - static_cast<size_t>(parent_ptrs) * 8, struct_at(-1, dwords, pwords));
  return flat;
}

std::vector<uint8_t> make_bootstrap() {
  capnp::MallocMessageBuilder mb;
  auto root = mb.initRoot<capnp::rpc::Message>();
  auto b = root.initBootstrap();
  b.setQuestionId(1);
  return flatten(mb);
}

class Boot final: public capnp::Capability::Server {
 public:
  DispatchCallResult dispatchCall(uint64_t, uint16_t,
      capnp::CallContext<capnp::AnyPointer, capnp::AnyPointer>) override {
    return {kj::READY_NOW, false};
  }
};

void pump(kj::Promise<void>& running, kj::WaitScope& ws) {
  for (int i = 0; i < 6; i++) {
    KJ_IF_MAYBE(e, kj::runCatchingExceptions([&]() { running.poll(ws); })) {
      std::fprintf(stderr, "PUMP %s\n", e->getDescription().cStr());
      return;
    }
  }
}

void write_bin(const std::string& path, const std::vector<uint8_t>& b) {
  std::ofstream out(path, std::ios::binary);
  out.write(reinterpret_cast<const char*>(b.data()),
            static_cast<std::streamsize>(b.size()));
}

void run_case(const char* name, const std::vector<uint8_t>& req, bool expect_alive,
              const char* stem = nullptr) {
  int fds[2];
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) {
    std::perror("socketpair");
    return;
  }
  // The frame is written before the server is polled, so it has to fit
  // in the socket buffer. cap140 is about 525488 bytes.
  int buf = 8 * 1024 * 1024;
  ::setsockopt(fds[0], SOL_SOCKET, SO_SNDBUF, &buf, sizeof(buf));
  ::setsockopt(fds[0], SOL_SOCKET, SO_RCVBUF, &buf, sizeof(buf));
  ::setsockopt(fds[1], SOL_SOCKET, SO_SNDBUF, &buf, sizeof(buf));
  ::setsockopt(fds[1], SOL_SOCKET, SO_RCVBUF, &buf, sizeof(buf));
  auto io = kj::setupAsyncIo();
  auto stream = io.lowLevelProvider->wrapSocketFd(
      fds[0], kj::LowLevelAsyncIoProvider::TAKE_OWNERSHIP);
  capnp::TwoPartyVatNetwork net(*stream, capnp::rpc::twoparty::Side::SERVER);
  auto rpc = capnp::makeRpcServer(net, kj::heap<Boot>());
  auto running = rpc.run();
  pump(running, io.waitScope);

  std::printf("CASE %s\n", name);
  print_hex("REQ", req);
  write_full(fds[1], req.data(), req.size());
  pump(running, io.waitScope);
  std::vector<uint8_t> reply;
  bool ok = read_frame(fds[1], reply, 200);
  if (!ok) {
    pump(running, io.waitScope);
    ok = read_frame(fds[1], reply, 200);
  }
  if (!ok) {
    std::printf("REPLY none\n");
  } else {
    print_hex("REPLY", reply);
    decode_reply(reply);
    if (stem != nullptr) {
      write_bin(std::string(stem) + ".req", req);
      write_bin(std::string(stem) + ".rep", reply);
    }
  }
  auto boot = make_bootstrap();
  write_full(fds[1], boot.data(), boot.size());
  pump(running, io.waitScope);
  std::vector<uint8_t> follow;
  bool got = read_frame(fds[1], follow, 200);
  if (!got) {
    std::printf("FOLLOW none alive_expected %d\n", expect_alive ? 1 : 0);
  } else {
    print_hex("FOLLOW", follow);
    decode_reply(follow);
  }
  ::close(fds[1]);
  std::printf("END %s\n", name);
  std::fflush(stdout);
}

// The request is written on a side thread while the vat is polled, and
// that thread reads the reply. A frame larger than the socket buffer
// then completes on a stock host.
void run_case_stream(const char* name, const std::vector<uint8_t>& req, bool expect_alive,
                     const char* stem = nullptr) {
  int fds[2];
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) {
    std::perror("socketpair");
    return;
  }
  auto io = kj::setupAsyncIo();
  auto stream = io.lowLevelProvider->wrapSocketFd(
      fds[0], kj::LowLevelAsyncIoProvider::TAKE_OWNERSHIP);
  capnp::TwoPartyVatNetwork net(*stream, capnp::rpc::twoparty::Side::SERVER);
  auto rpc = capnp::makeRpcServer(net, kj::heap<Boot>());
  auto running = rpc.run();
  pump(running, io.waitScope);

  struct share_t {
    int fd;
    const std::vector<uint8_t>* req;
    std::vector<uint8_t> reply;
    bool got;
    std::atomic<int> stage;
  } share{fds[1], &req, {}, false, {0}};

  std::thread worker([&share]() {
    write_full(share.fd, share.req->data(), share.req->size());
    share.stage.store(1);
    share.got = read_frame(share.fd, share.reply, 60000);
    share.stage.store(2);
  });

  std::printf("CASE %s\n", name);
  print_hex("REQ", req);
  auto start = std::chrono::steady_clock::now();
  while (share.stage.load() < 2) {
    pump(running, io.waitScope);
    if (std::chrono::steady_clock::now() - start > std::chrono::seconds(90)) {
      std::fprintf(stderr, "STREAM TIMEOUT %s stage %d\n", name, share.stage.load());
      break;
    }
  }
  worker.join();
  if (!share.got) {
    std::printf("REPLY none\n");
  } else {
    print_hex("REPLY", share.reply);
    decode_reply(share.reply);
    if (stem != nullptr) {
      write_bin(std::string(stem) + ".req", req);
      write_bin(std::string(stem) + ".rep", share.reply);
    }
  }
  auto boot = make_bootstrap();
  write_full(fds[1], boot.data(), boot.size());
  pump(running, io.waitScope);
  std::vector<uint8_t> follow;
  bool got = read_frame(fds[1], follow, 200);
  if (!got) {
    std::printf("FOLLOW none alive_expected %d\n", expect_alive ? 1 : 0);
  } else {
    print_hex("FOLLOW", follow);
    decode_reply(follow);
  }
  ::close(fds[1]);
  std::printf("END %s\n", name);
  std::fflush(stdout);
}

}  // namespace

int main(int argc, char** argv) {
  ::signal(SIGPIPE, SIG_IGN);
  std::setvbuf(stdout, nullptr, _IONBF, 0);
  if (argc > 1) {
    const char* dir = std::getenv("FIXTURE_DIR");
    auto stem = [&](const char* name) -> const char* {
      static std::string path;
      if (dir == nullptr) return nullptr;
      path = std::string(dir) + "/cpp14-" + name;
      return path.c_str();
    };
    for (int i = 1; i < argc; i++) {
      std::string name = argv[i];
      if (name == "joinkey") {
        run_case_stream("joinkey", make_key_skel(), true, stem("joinkey"));
      } else if (name == "c4") {
        run_case_stream("c4", make_comp_claim(4, 1), true, stem("c4"));
      } else if (name == "f2") {
        run_case_stream("f2", make_far_shared(2), true, stem("f2"));
      } else if (name == "c4194302") {
        run_case_stream("c4194302", make_comp_claim(4194302, 1), false, stem("c4194302"));
      } else if (name == "c4194000") {
        run_case_stream("c4194000", make_comp_claim(4194000, 1), true, stem("c4194000"));
      } else if (name == "c4300000") {
        run_case_stream("c4300000", make_comp_claim(4300000, 1), false, stem("c4300000"));
      } else if (name == "e4500000") {
        run_case_stream("e4500000", make_comp_claim(4500000, 0), false, stem("e4500000"));
      } else if (name == "e8000000") {
        run_case_stream("e8000000", make_comp_claim(8000000, 0), false, stem("e8000000"));
      } else if (name == "e3000000") {
        run_case_stream("e3000000", make_comp_claim(3000000, 0), true, stem("e3000000"));
      } else if (name == "f2100000") {
        run_case_stream("f2100000", make_far_shared(2100000), false, stem("f2100000"));
      } else if (name == "f2000000") {
        run_case_stream("f2000000", make_far_shared(2000000), true, stem("f2000000"));
      } else if (name == "f3000000") {
        run_case_stream("f3000000", make_far_shared(3000000), false, stem("f3000000"));
      } else {
        std::fprintf(stderr, "unknown case %s\n", argv[i]);
        return 1;
      }
    }
    return 0;
  }
  run_case("join", make_join(), true);
  run_case("obsoleteSave", make_obsolete_save(), true);
  run_case("obsoleteDelete", make_obsolete_delete(), true);
  run_case("unknown", make_unknown(), true);
  run_case("badJoin", make_bad_join(), false);
  run_case("capJoin", make_cap_join(), false);
  const char* dir = std::getenv("FIXTURE_DIR");
  auto stem = [&](const char* name) -> std::string {
    if (dir == nullptr) return "";
    return std::string(dir) + "/cpp14-" + name;
  };
  auto run_saved = [&](const char* name, const std::vector<uint8_t>& req,
                       bool alive = false) {
    std::string path = stem(name);
    run_case_stream(name, req, alive, path.empty() ? nullptr : path.c_str());
  };
  run_saved("ldata", make_list_data());
  run_saved("lptr", make_list_ptr());
  run_saved("ctago", make_comp_oob());
  run_saved("ctagk", make_comp_tag());
  run_saved("cover", make_comp_over());
  run_saved("other", make_other());
  run_saved("farseg", make_far_seg());
  run_saved("farpd", make_far_pad());
  run_saved("dfar", make_dfar());
  run_saved("trav", make_trav());
  run_saved("nest", make_nest());
  run_saved("capst", make_cap_struct());
  run_saved("capls", make_cap_list());
  run_saved("vlist", make_void_list());
  run_saved("self1", make_self_word(), true);
  run_saved("cap140", make_cap140());
  run_saved("wide", make_wide());
  run_saved("fan32", make_fan(32));
  run_saved("fan22", make_fan(22));
  run_saved("dw255", make_offset_struct(255, 0, 1), true);
  run_saved("dw256", make_offset_struct(256, 0, 1), true);
  run_saved("dw257", make_offset_struct(257, 0, 1), true);
  run_saved("dw256p", make_offset_struct(256, 1, 2), true);
  return 0;
}
