// Golden text for the 1.6.1 checks totalSize, readStructPointer,
// readListPointer (including getAs<AnyList>), copyPointer, and the root
// read can hit. Each record is one (row, operation) pair. The layout.c++
// line for every row is in src/capnp_message.fypp, function check_row.
//
// Amplified-list checks (layout.c++:2033, 2062, 2326, 2399) call
// ReadLimiter::canRead first, so the failure that comes back is the
// traversal sentence from arena.c++:152. Those lines are the traversal row.

#include <capnp/any.h>
#include <capnp/message.h>
#include <capnp/serialize.h>
#include <kj/exception.h>

#include <cstdint>
#include <cstring>
#include <fstream>
#include <iostream>
#include <set>
#include <string>
#include <vector>

using std::uint64_t;

static uint64_t stru(int off, int dw, int pw) {
  uint64_t w = (uint64_t)(off & 0x3fffffff) << 2;
  w |= (uint64_t)(dw & 0xffff) << 32;
  w |= (uint64_t)(pw & 0xffff) << 48;
  return w;
}

static uint64_t lst(int off, int es, uint64_t count) {
  uint64_t w = 1;
  w |= (uint64_t)(off & 0x3fffffff) << 2;
  w |= (uint64_t)(es & 7) << 32;
  w |= (count & 0x1fffffff) << 35;
  return w;
}

static uint64_t farp(bool two, uint64_t off, uint64_t seg) {
  uint64_t w = 2;
  if (two) w |= 4;
  w |= (off & 0x1fffffff) << 3;
  w |= (seg & 0xffffffffu) << 32;
  return w;
}

static uint64_t capw(uint64_t idx) {
  return 3ull | ((idx & 0xffffffffu) << 32);
}

static std::vector<uint64_t> wrap(const std::vector<uint64_t>& body) {
  std::vector<uint64_t> w;
  w.push_back(stru(0, 0, 1));
  w.insert(w.end(), body.begin(), body.end());
  return w;
}

struct Hit {
  int kind;
  std::string text;
};

static int kind_of(const std::string& d) {
  if (d.empty()) return 0;
  if (d.find("deeply-nested") != std::string::npos) return 3;
  if (d.find("traversal limit") != std::string::npos) return 4;
  if (d.find("unknown segment") != std::string::npos) return 9;
  if (d.find("did not contain a root") != std::string::npos) return 1;
  if (d.find("out-of-bounds") != std::string::npos) return 1;
  if (d.find("overran") != std::string::npos) return 1;
  if (d.find("overrun") != std::string::npos) return 1;
  return 2;
}

static Hit fail_of(const kj::Exception& e) {
  Hit h;
  h.text = e.getDescription().cStr();
  h.kind = kind_of(h.text);
  return h;
}

static Hit run_segs(const std::vector<std::vector<uint64_t>>& segWords, const char* op,
                    int limit, int64_t trav, int expect, int64_t* sized) {
  std::vector<std::vector<capnp::word>> storage;
  std::vector<kj::ArrayPtr<const capnp::word>> views;
  storage.reserve(segWords.size());
  views.reserve(segWords.size());
  for (const auto& words : segWords) {
    if (words.empty()) {
      views.emplace_back(nullptr, 0);
      continue;
    }
    storage.emplace_back(words.size());
    for (size_t i = 0; i < words.size(); ++i) {
      std::memcpy(&storage.back()[i], &words[i], 8);
    }
    views.emplace_back(storage.back().data(), storage.back().size());
  }
  kj::ArrayPtr<const kj::ArrayPtr<const capnp::word>> segs(views.data(), views.size());
  capnp::ReaderOptions opt;
  opt.nestingLimit = limit;
  if (trav >= 0) opt.traversalLimitInWords = (uint64_t)trav;
  capnp::SegmentArrayMessageReader reader(segs, opt);
  if (sized) *sized = -1;

  auto typed_list = [&](capnp::AnyPointer::Reader p) {
    switch (expect) {
      case 0: p.getAs<capnp::List<capnp::Void>>(); break;
      case 1: p.getAs<capnp::List<bool>>(); break;
      case 2: p.getAs<capnp::List<uint8_t>>(); break;
      case 3: p.getAs<capnp::List<uint16_t>>(); break;
      case 4: p.getAs<capnp::List<uint32_t>>(); break;
      case 5: p.getAs<capnp::List<uint64_t>>(); break;
      case 6: p.getAs<capnp::List<capnp::Data>>(); break;
      default: p.getAs<capnp::AnyList>(); break;
    }
  };

  try {
    if (std::strcmp(op, "size") == 0) {
      auto sz = reader.getRoot<capnp::AnyPointer>().targetSize();
      if (sized) *sized = (int64_t)sz.wordCount;
    } else if (std::strcmp(op, "copy") == 0) {
      capnp::MallocMessageBuilder b;
      b.getRoot<capnp::AnyPointer>().setAs<capnp::AnyPointer>(
          reader.getRoot<capnp::AnyPointer>());
    } else if (std::strcmp(op, "root") == 0) {
      auto p = reader.getRoot<capnp::AnyPointer>();
      auto ty = p.getPointerType();
      if (ty == capnp::PointerType::STRUCT) p.getAs<capnp::AnyStruct>();
      if (ty == capnp::PointerType::LIST) p.getAs<capnp::AnyList>();
    } else if (std::strcmp(op, "rstruct") == 0) {
      reader.getRoot<capnp::AnyPointer>().getAs<capnp::AnyStruct>();
    } else if (std::strcmp(op, "rlist") == 0) {
      typed_list(reader.getRoot<capnp::AnyPointer>());
    } else if (std::strcmp(op, "getp") == 0 || std::strcmp(op, "gstruct") == 0 ||
               std::strcmp(op, "glist") == 0) {
      auto s = reader.getRoot<capnp::AnyPointer>().getAs<capnp::AnyStruct>();
      auto f = s.getPointerSection()[0];
      if (std::strcmp(op, "getp") == 0) {
        auto ty = f.getPointerType();
        if (ty == capnp::PointerType::STRUCT) f.getAs<capnp::AnyStruct>();
        if (ty == capnp::PointerType::LIST) f.getAs<capnp::AnyList>();
      } else if (std::strcmp(op, "gstruct") == 0) {
        f.getAs<capnp::AnyStruct>();
      } else {
        typed_list(f);
      }
    } else {
      std::cerr << "bad op " << op << "\n";
      std::exit(2);
    }
  } catch (const kj::Exception& e) {
    return fail_of(e);
  }
  return Hit{0, ""};
}

static Hit run_op(const std::vector<uint64_t>& words, const char* op, int limit,
                  int64_t trav, int expect) {
  return run_segs({words}, op, limit, trav, expect, nullptr);
}

static bool site_ok(int site, const char* op, const Hit& h) {
  const std::string& t = h.text;
  switch (site) {
    case 1: return t.find("deeply-nested") != std::string::npos;
    case 2: return t.find("out-of-bounds far pointer") != std::string::npos;
    case 3:
      return t.find("far pointer to unknown segment") != std::string::npos &&
             t.find("double-far") == std::string::npos;
    case 4: return t.find("double-far pointer to unknown segment") != std::string::npos;
    case 5: return t.find("double-far pad must be far") != std::string::npos;
    case 6: return t.find("out-of-bounds struct pointer") != std::string::npos;
    case 7:
      if (t.find("out-of-bounds list pointer") == std::string::npos) return false;
      if (std::strcmp(op, "size") == 0) return t.find("totalWords") != std::string::npos;
      return t.find("POINTER_SIZE_IN_WORDS") == std::string::npos &&
             t.find("WORDS_PER_POINTER") == std::string::npos;
    case 8:
      if (t.find("out-of-bounds list pointer") == std::string::npos) return false;
      if (std::strcmp(op, "size") == 0) return t.find("WORDS_PER_POINTER") != std::string::npos;
      return t.find("POINTER_SIZE_IN_WORDS") == std::string::npos;
    case 9:
      return t.find("out-of-bounds list pointer") != std::string::npos &&
             t.find("POINTER_SIZE_IN_WORDS") != std::string::npos;
    case 10:
      if (std::strcmp(op, "size") == 0) return t.find("actualSize") != std::string::npos;
      if (std::strcmp(op, "copy") == 0) return t.find("wordsPerElement *") != std::string::npos;
      return t.find("upgradeBound<uint64_t>(size)") != std::string::npos;
    case 11:
      if (std::strcmp(op, "size") == 0)
        return t.find("non-STRUCT inline composite") != std::string::npos;
      return t.find("not supported") != std::string::npos;
    case 12:
      return t.find("Unknown pointer type") != std::string::npos ||
             t.find("unknown pointer type") != std::string::npos;
    case 13: return t.find("invalid capability pointer") != std::string::npos;
    case 14: return t.find("struct pointerwas expected") != std::string::npos;
    case 15: return t.find("list pointer was expected") != std::string::npos;
    case 16: return t.find("Found bit list") != std::string::npos;
    case 17: return t.find("Found struct list") != std::string::npos;
    case 18: return t.find("pointer-only structs") != std::string::npos;
    case 19: return t.find("data-only structs") != std::string::npos;
    case 20: return t.find("expectedDataBitsPerElement") != std::string::npos;
    case 21: return t.find("expectedPointersPerElement") != std::string::npos;
    case 22: return t.find("did not contain a root") != std::string::npos;
    case 23: return t.find("traversal limit") != std::string::npos;
    case 24: return t.find("Unexpected FAR") != std::string::npos;
    case 25: return h.kind == 0 && t.empty();
    case 26: return h.kind == 0 && t.empty();
    default: return false;
  }
}

struct Rec {
  const char* name;
  int site;
  const char* op;
  int limit;
  int64_t trav;
  int expect;
  std::vector<uint64_t> words;
};

static std::vector<Rec> pairs;

static void add(const char* name, int site, const char* op, int limit, int expect,
                std::vector<uint64_t> words, int64_t trav = -1) {
  pairs.push_back(Rec{name, site, op, limit, trav, expect, std::move(words)});
}

static void add_root_ops(const char* name, int site, int limit, int expect,
                         const std::vector<uint64_t>& w, std::initializer_list<const char*> ops,
                         int64_t trav = -1) {
  for (const char* op : ops) add(name, site, op, limit, expect, w, trav);
}

// One cell of operation x pointer shape x nesting x traversal budget.
// Field reads wrap the shape in a one-pointer struct. zseg is a far into
// a zero-length segment. far is a pad past the segment. dfar's tag is a
// capability. badpad's second word is not a far pointer.
static std::vector<std::vector<uint64_t>> prec_shape(const char* shape, bool field) {
  std::vector<uint64_t> w;
  auto put = [&](std::initializer_list<uint64_t> xs) { w.assign(xs.begin(), xs.end()); };
  if (std::strcmp(shape, "zseg") == 0) {
    if (field) return {{stru(0, 0, 1), farp(false, 0, 1)}, {}};
    return {{farp(false, 0, 1)}, {}};
  }
  if (std::strcmp(shape, "near") == 0) {
    if (field) put({stru(0, 0, 1), stru(0, 1, 0), 0});
    else put({stru(0, 1, 0), 0});
  } else if (std::strcmp(shape, "far") == 0) {
    if (field) put({stru(0, 0, 1), farp(false, 50, 0)});
    else put({farp(false, 50, 0)});
  } else if (std::strcmp(shape, "dfar") == 0) {
    if (field) put({stru(0, 0, 1), farp(true, 2, 0), farp(false, 4, 0), capw(0), 0});
    else put({farp(true, 1, 0), farp(false, 3, 0), capw(0), 0});
  } else if (std::strcmp(shape, "badpad") == 0) {
    if (field) put({stru(0, 0, 1), farp(true, 2, 0), 0, 0});
    else put({farp(true, 1, 0), 0, 0});
  } else if (std::strcmp(shape, "unkseg") == 0) {
    if (field) put({stru(0, 0, 1), farp(false, 0, 3)});
    else put({farp(false, 0, 3)});
  } else if (std::strcmp(shape, "cap") == 0) {
    if (field) put({stru(0, 0, 1), capw(0)});
    else put({capw(0)});
  } else if (std::strcmp(shape, "unk") == 0) {
    if (field) put({stru(0, 0, 1), 7});
    else put({7});
  } else if (std::strcmp(shape, "void") == 0) {
    if (field) put({stru(0, 0, 1), lst(0, 0, 5)});
    else put({lst(0, 0, 5)});
  } else {
    put({0});
  }
  return {w};
}

static bool write_prec(const char* path) {
  const char* shapes[] = {"near", "far", "dfar", "badpad", "unkseg",
                          "zseg", "cap", "unk", "void"};
  const char* ops[] = {"root", "rstruct", "rlist", "size",
                       "copy", "getp", "gstruct", "glist"};
  std::ofstream out(path);
  if (!out) {
    std::cerr << "cannot write " << path << "\n";
    return false;
  }
  const int n = 8 * 9 * 3 * 5;
  out << n << "\n";
  int wrote = 0;
  for (const char* shape : shapes) {
    for (int nest = 0; nest <= 2; ++nest) {
      for (int trav = 0; trav <= 4; ++trav) {
        for (const char* op : ops) {
          bool field = std::strcmp(op, "getp") == 0 || std::strcmp(op, "gstruct") == 0 ||
                       std::strcmp(op, "glist") == 0;
          int64_t words = -1;
          Hit h = run_segs(prec_shape(shape, field), op, nest, trav, -1, &words);
          if (h.kind != 0) words = -1;
          if (h.text.find('\n') != std::string::npos) {
            std::cerr << "newline in precedence " << op << " " << shape << "\n";
            return false;
          }
          out << op << " " << shape << " " << nest << " " << trav << " " << h.kind << " "
              << words << " " << h.text.size() << "\n";
          out << h.text << "\n";
          ++wrote;
        }
      }
    }
  }
  if (wrote != n) return false;
  std::cout << "precedence " << wrote << "\n";
  return true;
}

// Hostile *_why inputs, including a far pointer whose pad is another far
// pointer. The line is the layout.c++ (or message.c++ / arena.c++) source
// line of the check. The text is whatever 1.6.1 throws for that call.
struct WhyRow {
  int line;
  const char* op;
  int nest;
  int64_t trav;
  int expect;
  const char* name;
  std::vector<uint64_t> words;
  const char* needle;
};

static bool write_why(const char* path) {
  const int64_t big = 8388608;
  const std::vector<uint64_t> far_root = {10, 2};
  const std::vector<uint64_t> far_field = {281474976710656ull, 18, 2};
  const std::vector<WhyRow> rows = {
      {2773, "root", 1, big, -1, "farfar-root-2773", far_root, "far pointer not followed?"},
      {2773, "root", 0, big, -1, "farfar-root0-2773", far_root, "far pointer not followed?"},
      {2773, "getp", 1, big, -1, "farfar-getp-2773", far_field, "far pointer not followed?"},
      {2198, "rstruct", 8, big, -1, "farfar-rstruct-2198", far_root,
       "struct pointerwas expected"},
      {2186, "rstruct", 0, big, -1, "farfar-rstruct0-2186", far_root,
       "too deeply-nested or contains cycles"},
      {2289, "rlist", 8, big, -1, "farfar-rlist-2289", far_root, "list pointer was expected"},
      {901, "size", 1, big, -1, "farfar-size-901", far_root, "Unexpected FAR pointer."},
      {786, "size", 0, big, -1, "farfar-size0-786", far_root, "too deeply-nested"},
      {2076, "copy", 1, big, -1, "farfar-copy-2076", far_root, "Unexpected FAR pointer."},
      {2076, "copy", 0, big, -1, "farfar-copy0-2076", far_root, "Unexpected FAR pointer."},
      {2198, "gstruct", 8, big, -1, "farfar-gstruct-2198", far_field,
       "struct pointerwas expected"},
      {2289, "glist", 8, big, -1, "farfar-glist-2289", far_field, "list pointer was expected"},
      {2779, "root", 8, big, -1, "unk-root-2779", {7}, "unknown pointer type"},
      {587, "root", 8, big, -1, "oobfar-root-587", {farp(false, 50, 0)},
       "out-of-bounds far pointer"},
      {587, "getp", 8, big, -1, "oobfar-getp-587", {stru(0, 0, 1), farp(false, 50, 0)},
       "out-of-bounds far pointer"},
      {580, "root", 8, big, -1, "unkseg-root-580", {farp(false, 0, 3)}, "unknown segment"},
      {610, "root", 8, big, -1, "badpad-root-610", {farp(true, 1, 0), 0, 0},
       "must be far pointer"},
      {2186, "rstruct", 0, big, -1, "nest-rstruct-2186", {stru(0, 1, 0), 0},
       "too deeply-nested or contains cycles"},
      {786, "size", 0, big, -1, "nest-size-786", {stru(0, 1, 0), 0}, "too deeply-nested"},
      {1979, "copy", 0, big, -1, "nest-copy-1979", {stru(0, 1, 0), 0},
       "too deeply-nested or contains cycles"},
      {2097, "copy", 8, big, -1, "cap-copy-2097", {capw(0)},
       "contained invalid capability"},
      {152, "root", 8, 1, -1, "trav-root-152", {lst(0, 2, 100), 0}, "traversal limit"},
      {0, "root", 8, big, -1, "struct-root-ok", {stru(0, 1, 0), 7}, ""},
      {0, "rstruct", 8, big, -1, "struct-rstruct-ok", {stru(0, 1, 0), 7}, ""},
      {816, "size", 8, big, -1, "void-size-816", {lst(0, 0, 5)}, ""},
      {0, "getp", 8, big, -1, "null-getp-ok", {stru(0, 0, 1), 0}, ""},
  };

  std::ofstream out(path);
  if (!out) {
    std::cerr << "cannot write " << path << "\n";
    return false;
  }
  out << rows.size() << "\n";
  for (const auto& r : rows) {
    Hit h = run_op(r.words, r.op, r.nest, r.trav, r.expect);
    if (h.text.find('\n') != std::string::npos) {
      std::cerr << "newline in why " << r.name << "\n";
      return false;
    }
    if (r.needle[0] == '\0') {
      if (h.kind != 0 || !h.text.empty()) {
        std::cerr << "WHY success " << r.name << " kind " << h.kind << " [" << h.text << "]\n";
        return false;
      }
    } else if (h.text.find(r.needle) == std::string::npos) {
      std::cerr << "WHY " << r.name << " line " << r.line << " missing [" << r.needle
                << "] got [" << h.text << "]\n";
      return false;
    }
    out << r.line << " " << r.op << " " << r.nest << " " << r.trav << " " << r.expect << " "
        << h.kind << " " << r.words.size() << " " << h.text.size() << " " << r.name << "\n";
    out << h.text << "\n";
    for (size_t i = 0; i < r.words.size(); ++i) {
      if (i) out << " ";
      out << r.words[i];
    }
    out << "\n";
  }
  std::cout << "why " << rows.size() << "\n";
  return true;
}

// Flat bytes of setRoot / setAs<AnyPointer> for copies that succeed.
// layout of the root word is what MessageBuilder writes at the root.
struct CopyRow {
  const char* name;
  std::vector<uint64_t> words;
};

static bool write_copies(const char* path) {
  const std::vector<CopyRow> rows = {
      {"struct24", {stru(0, 1, 0), 7}},
      {"ptrstruct", {stru(0, 0, 1), stru(0, 1, 0), 7}},
      {"nullw", {0}},
      {"void5", {lst(0, 0, 5)}},
      {"listi32", {lst(0, 4, 1), 7}},
      {"bit3", {lst(0, 1, 3), 7}},
  };
  std::ofstream out(path);
  if (!out) {
    std::cerr << "cannot write " << path << "\n";
    return false;
  }
  out << rows.size() << "\n";
  for (const auto& r : rows) {
    std::vector<capnp::word> storage(r.words.size());
    for (size_t i = 0; i < r.words.size(); ++i) {
      std::memcpy(&storage[i], &r.words[i], 8);
    }
    kj::ArrayPtr<const capnp::word> view(storage.data(), storage.size());
    kj::ArrayPtr<const kj::ArrayPtr<const capnp::word>> segs(&view, 1);
    capnp::ReaderOptions opt;
    opt.nestingLimit = 64;
    opt.traversalLimitInWords = 8388608;
    capnp::SegmentArrayMessageReader reader(segs, opt);
    capnp::MallocMessageBuilder b;
    try {
      b.getRoot<capnp::AnyPointer>().setAs<capnp::AnyPointer>(reader.getRoot<capnp::AnyPointer>());
    } catch (const kj::Exception& e) {
      std::cerr << "copy bytes " << r.name << " [" << e.getDescription().cStr() << "]\n";
      return false;
    }
    auto flat = capnp::messageToFlatArray(b);
    auto bytes = flat.asBytes();
    out << r.name << " " << bytes.size() << " " << r.words.size() << "\n";
    for (size_t i = 0; i < bytes.size(); ++i) {
      if (i) out << " ";
      out << (unsigned)bytes[i];
    }
    out << "\n";
    for (size_t i = 0; i < r.words.size(); ++i) {
      if (i) out << " ";
      out << r.words[i];
    }
    out << "\n";
  }
  std::cout << "copies " << rows.size() << "\n";
  return true;
}

int main(int argc, char** argv) {
  if (argc < 2 || argc > 5) {
    std::cerr << "usage: check-text TEXT_OUT [PREC_OUT [WHY_OUT [COPY_OUT]]]\n";
    return 2;
  }
  // A zero word is null. One data word keeps the pointer a struct.
  const std::vector<uint64_t> nest = {stru(0, 1, 0), 0};
  const std::vector<uint64_t> nest_child = wrap(nest);
  const std::vector<uint64_t> far_pad = {farp(false, 50, 0)};
  const std::vector<uint64_t> far_pad_c = wrap(far_pad);
  const std::vector<uint64_t> far_seg = {farp(false, 0, 3)};
  const std::vector<uint64_t> far_seg_c = wrap(far_seg);
  const std::vector<uint64_t> dfar_seg = {farp(true, 1, 0), farp(false, 0, 3), stru(0, 0, 0)};
  const std::vector<uint64_t> dfar_seg_c = {stru(0, 0, 1), farp(true, 2, 0), farp(false, 0, 3),
                                            stru(0, 0, 0)};
  const std::vector<uint64_t> dfar_kind = {farp(true, 1, 0), stru(0, 0, 0), stru(0, 0, 0)};
  const std::vector<uint64_t> dfar_kind_c = {stru(0, 0, 1), farp(true, 2, 0), stru(0, 0, 0),
                                             stru(0, 0, 0)};
  const std::vector<uint64_t> st_oob = {stru(0, 4, 0)};
  const std::vector<uint64_t> st_oob_c = wrap(st_oob);
  const std::vector<uint64_t> byte_oob = {lst(0, 2, 100)};
  const std::vector<uint64_t> byte_oob_c = wrap(byte_oob);
  const std::vector<uint64_t> ptr_oob = {lst(0, 6, 8)};
  const std::vector<uint64_t> ptr_oob_c = wrap(ptr_oob);
  const std::vector<uint64_t> comp_oob = {lst(0, 7, 0)};
  const std::vector<uint64_t> comp_oob_c = wrap(comp_oob);
  const std::vector<uint64_t> over = {lst(0, 7, 2), stru(4, 1, 0), 0, 0};
  const std::vector<uint64_t> over_c = wrap(over);
  const std::vector<uint64_t> nonstr = {lst(0, 7, 1), lst(0, 2, 1), 0};
  const std::vector<uint64_t> nonstr_c = wrap(nonstr);
  const std::vector<uint64_t> unk = {7};
  const std::vector<uint64_t> unk_c = wrap(unk);
  const std::vector<uint64_t> cap = {capw(0)};
  const std::vector<uint64_t> cap_c = wrap(cap);
  const std::vector<uint64_t> byte_ok = {lst(0, 2, 4), 0};
  const std::vector<uint64_t> byte_ok_c = wrap(byte_ok);
  const std::vector<uint64_t> bit = {lst(0, 1, 8), 0};
  const std::vector<uint64_t> bit_c = wrap(bit);
  const std::vector<uint64_t> ptr_only = {lst(0, 7, 1), stru(1, 0, 1), 0};
  const std::vector<uint64_t> ptr_only_c = wrap(ptr_only);
  const std::vector<uint64_t> data_only = {lst(0, 7, 1), stru(1, 1, 0), 0};
  const std::vector<uint64_t> data_only_c = wrap(data_only);
  const std::vector<uint64_t> void_big = {lst(0, 0, 100000)};
  std::vector<uint64_t> wide(11, 0);
  wide[0] = stru(0, 10, 0);
  const std::vector<uint64_t> unexp = {farp(false, 1, 0), farp(false, 0, 0)};
  const std::vector<uint64_t> unexp_c = {stru(0, 0, 1), farp(false, 2, 0), farp(false, 0, 0)};
  const std::vector<uint64_t> nullw = {0};
  const std::vector<uint64_t> null_c = wrap(nullw);
  const std::vector<uint64_t> empty;

  // 1 nesting. A root read at limit 0 nests. A child at limit 1 nests.
  add_root_ops("nest-root", 1, 0, -1, nest, {"root", "rstruct", "rlist", "copy"});
  add("nest-size", 1, "size", 1, -1, nest_child);
  add("nest-copy-child", 1, "copy", 1, -1, nest_child);
  add("nest-getp", 1, "getp", 1, -1, nest_child);
  add("nest-gstruct", 1, "gstruct", 1, -1, nest_child);
  add("nest-glist", 1, "glist", 1, -1, nest_child);

  // 2 far pad. Limit 2 lets the follow happen. Limit 0 is nest for size.
  add_root_ops("far-pad", 2, 2, -1, far_pad, {"root", "rstruct", "rlist", "size", "copy"});
  add("far-pad-getp", 2, "getp", 2, -1, far_pad_c);
  add("far-pad-gstruct", 2, "gstruct", 2, -1, far_pad_c);
  add("far-pad-glist", 2, "glist", 2, -1, far_pad_c);
  add("far-pad-size-c", 2, "size", 2, -1, far_pad_c);
  add("far-pad-copy-c", 2, "copy", 2, -1, far_pad_c);

  // 3 far segment.
  add_root_ops("far-seg", 3, 2, -1, far_seg, {"root", "rstruct", "rlist", "size", "copy"});
  add("far-seg-getp", 3, "getp", 2, -1, far_seg_c);
  add("far-seg-size-c", 3, "size", 2, -1, far_seg_c);
  add("far-seg-copy-c", 3, "copy", 2, -1, far_seg_c);

  // 4 double-far segment.
  add_root_ops("dfar-seg", 4, 2, -1, dfar_seg, {"root", "rstruct", "rlist", "size", "copy"});
  add("dfar-seg-getp", 4, "getp", 2, -1, dfar_seg_c);
  add("dfar-seg-size-c", 4, "size", 2, -1, dfar_seg_c);
  add("dfar-seg-copy-c", 4, "copy", 2, -1, dfar_seg_c);

  // 5 double-far pad kind.
  add_root_ops("dfar-kind", 5, 2, -1, dfar_kind, {"root", "rstruct", "rlist", "size", "copy"});
  add("dfar-kind-getp", 5, "getp", 2, -1, dfar_kind_c);
  add("dfar-kind-size-c", 5, "size", 2, -1, dfar_kind_c);
  add("dfar-kind-copy-c", 5, "copy", 2, -1, dfar_kind_c);

  // 6 struct bounds.
  // copy names srcSegment. The child row calls that path; a failed root
  // read cannot hand the word to capnp_copy.
  add_root_ops("struct-oob", 6, 2, -1, st_oob, {"root", "rstruct", "size"});
  add("struct-oob-rlist", 15, "rlist", 2, -1, st_oob);
  add("struct-oob-getp", 6, "getp", 2, -1, st_oob_c);
  add("struct-oob-gstruct", 6, "gstruct", 2, -1, st_oob_c);
  add("struct-oob-size-c", 6, "size", 2, -1, st_oob_c);
  add("struct-oob-copy-c", 6, "copy", 2, -1, st_oob_c);

  // 7 scalar list bounds. 8 pointer list bounds. 9 composite bounds.
  add_root_ops("byte-oob", 7, 2, -1, byte_oob, {"root", "rlist"});
  add("byte-oob-rstruct", 14, "rstruct", 2, -1, byte_oob);
  add("byte-oob-getp", 7, "getp", 2, -1, byte_oob_c);
  add("byte-oob-glist", 7, "glist", 2, -1, byte_oob_c);
  add("byte-oob-size-c", 7, "size", 2, -1, byte_oob_c);
  add("byte-oob-copy-c", 7, "copy", 2, -1, byte_oob_c);

  add_root_ops("ptr-oob", 8, 2, -1, ptr_oob, {"root", "rlist"});
  add("ptr-oob-getp", 8, "getp", 2, -1, ptr_oob_c);
  add("ptr-oob-size-c", 8, "size", 2, -1, ptr_oob_c);
  add("ptr-oob-copy-c", 8, "copy", 2, -1, ptr_oob_c);

  add_root_ops("comp-oob", 9, 2, -1, comp_oob, {"root", "rlist"});
  add("comp-oob-getp", 9, "getp", 2, -1, comp_oob_c);
  add("comp-oob-size-c", 9, "size", 2, -1, comp_oob_c);
  add("comp-oob-copy-c", 9, "copy", 2, -1, comp_oob_c);

  // 10 overrun. 11 non-struct tag.
  add_root_ops("over", 10, 2, -1, over, {"root", "rlist"});
  add("over-getp", 10, "getp", 2, -1, over_c);
  add("over-glist", 10, "glist", 2, -1, over_c);
  add("over-size-c", 10, "size", 2, -1, over_c);
  add("over-copy-c", 10, "copy", 2, -1, over_c);

  add_root_ops("nonstr", 11, 2, -1, nonstr, {"root", "rlist", "copy"});
  add("nonstr-getp", 11, "getp", 2, -1, nonstr_c);
  add("nonstr-glist", 11, "glist", 2, -1, nonstr_c);
  add("nonstr-size-c", 11, "size", 2, -1, nonstr_c);
  add("nonstr-copy-c", 11, "copy", 2, -1, nonstr_c);

  // 12 unknown type.
  add("unk-root", 12, "root", 2, -1, unk);
  add("unk-rstruct", 14, "rstruct", 2, -1, unk);
  add("unk-rlist", 15, "rlist", 2, -1, unk);
  add("unk-size", 12, "size", 2, -1, unk_c);
  add("unk-copy", 12, "copy", 2, -1, unk_c);
  add("unk-getp", 12, "getp", 2, -1, unk_c);
  add("unk-gstruct", 14, "gstruct", 2, -1, unk_c);
  add("unk-glist", 15, "glist", 2, -1, unk_c);

  // 13 invalid capability is copy's missing cap-table entry.
  add("cap-copy", 13, "copy", 2, -1, cap);
  add("cap-copy-c", 13, "copy", 2, -1, cap_c);

  // 14 expected struct. 15 expected list. Covered above where the image is the other kind.
  add("want-struct-list", 14, "rstruct", 2, -1, byte_ok);
  add("want-struct-g", 14, "gstruct", 2, -1, byte_ok_c);
  add("want-list-struct", 15, "rlist", 2, -1, nest);
  add("want-list-g", 15, "glist", 2, -1, nest_child);

  // 16 bit list where a struct list was expected. 17 the other way.
  add("bit-u32", 16, "rlist", 2, 4, bit);
  add("bit-u32-g", 16, "glist", 2, 4, bit_c);
  add("comp-bit", 17, "rlist", 2, 1, ptr_only);
  add("comp-bit-g", 17, "glist", 2, 1, ptr_only_c);

  // 18 pointer-only composite. 19 data-only composite.
  add("need-data", 18, "rlist", 2, 4, ptr_only);
  add("need-data-g", 18, "glist", 2, 4, ptr_only_c);
  add("need-ptr", 19, "rlist", 2, 6, data_only);
  add("need-ptr-g", 19, "glist", 2, 6, data_only_c);

  // 20 data bits. 21 pointer count.
  add("elem-bits", 20, "rlist", 2, 4, byte_ok);
  add("elem-bits-g", 20, "glist", 2, 4, byte_ok_c);
  add("elem-ptrs", 21, "rlist", 2, 6, byte_ok);
  add("elem-ptrs-g", 21, "glist", 2, 6, byte_ok_c);

  // 22 no root. 23 traversal. 24 unexpected far.
  add_root_ops("no-root", 22, 2, -1, empty, {"root", "rstruct", "rlist"});
  add("trav-root", 23, "root", 2, -1, void_big, 4);
  add("trav-size", 23, "size", 2, -1, wide, 4);
  add("trav-copy", 23, "copy", 2, -1, void_big, 4);
  add("trav-rlist", 23, "rlist", 2, -1, void_big, 4);
  // getPointerType reports "far pointer not followed?" for this pad.
  // totalSize and copyPointer report "Unexpected FAR pointer."
  add_root_ops("unexp", 24, 2, -1, unexp, {"size", "copy"});
  add("unexp-size-c", 24, "size", 2, -1, unexp_c);
  add("unexp-copy-c", 24, "copy", 2, -1, unexp_c);

  // 25 null. 26 capability accepted.
  add_root_ops("null", 25, 0, -1, nullw, {"root", "rstruct", "rlist", "size", "copy"});
  add("null-getp", 25, "getp", 1, -1, null_c);
  add("cap-root", 26, "root", 2, -1, cap);
  add("cap-size", 26, "size", 2, -1, cap);
  add("cap-getp", 26, "getp", 2, -1, cap_c);
  add("cap-size-c", 26, "size", 2, -1, cap_c);

  std::ofstream out(argv[1]);
  if (!out) {
    std::cerr << "cannot write " << argv[1] << "\n";
    return 2;
  }
  std::set<int> sites;
  int kept = 0;
  int missed = 0;
  std::vector<std::string> body;
  for (const auto& r : pairs) {
    Hit h = run_op(r.words, r.op, r.limit, r.trav, r.expect);
    if (!site_ok(r.site, r.op, h)) {
      std::cerr << "MISS " << r.name << " site " << r.site << " op " << r.op
                << " kind " << h.kind << "\n  [" << h.text << "]\n";
      ++missed;
      continue;
    }
    if (h.text.find('\n') != std::string::npos) {
      std::cerr << "newline in " << r.name << "\n";
      return 1;
    }
    sites.insert(r.site);
    ++kept;
    body.push_back(std::to_string(r.site) + " " + r.op + " " + std::to_string(r.limit) + " " +
                   std::to_string(r.trav) + " " + std::to_string(r.expect) + " " +
                   std::to_string(h.kind) + " " + std::to_string(r.words.size()) + " " +
                   std::to_string(h.text.size()) + " " + r.name);
    body.push_back(h.text);
    std::string ws;
    for (size_t i = 0; i < r.words.size(); ++i) {
      if (i) ws += " ";
      ws += std::to_string(r.words[i]);
    }
    body.push_back(ws);
  }
  if (missed != 0 || sites.size() != 26) {
    std::cerr << "missed " << missed << " sites " << sites.size() << "\n";
    return 1;
  }
  out << "26 " << kept << "\n";
  for (const auto& line : body) out << line << "\n";
  std::cout << "rows 26\npairs " << kept << "\n";
  if (argc >= 3 && !write_prec(argv[2])) return 1;
  if (argc >= 4 && !write_why(argv[3])) return 1;
  if (argc >= 5 && !write_copies(argv[4])) return 1;
  return 0;
}
