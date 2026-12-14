// Depth goldens for Cap'n Proto C++ 1.4.0. Writes depth-totals.bin (word
// counts of chains 1024, 1025, 1026 and 5000), depth-copy-1026.bin, and
// depth-blob.txt (getAs<Text> and getAs<Data> at nesting limits 1 and 2).
// A chain of n structs is one data word and one pointer each. The root
// value is 1 and the leaf value is n. totalSize counts object words and
// skips far landing pads. The copy flat array is messageToFlatArray.
#include <capnp/any.h>
#include <capnp/message.h>
#include <capnp/serialize.h>
#include <kj/exception.h>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <iostream>
#include <string>

static void set_i32(kj::ArrayPtr<capnp::byte> data, int32_t v) {
  std::memcpy(data.begin(), &v, sizeof(v));
}

static void build_chain(capnp::MallocMessageBuilder& msg, int n) {
  capnp::AnyPointer::Builder slot = msg.getRoot<capnp::AnyPointer>();
  for (int i = 1; i <= n; i++) {
    auto s = slot.initAsAnyStruct(1, 1);
    set_i32(s.getDataSection(), i);
    slot = s.getPointerSection()[0];
  }
}

static uint64_t chain_words(int n) {
  capnp::MallocMessageBuilder msg;
  build_chain(msg, n);
  return msg.getRoot<capnp::AnyPointer>().getAs<capnp::AnyStruct>().asReader().totalSize().wordCount;
}

static void write_bytes(const std::string& path, const void* data, size_t nbytes) {
  FILE* f = std::fopen(path.c_str(), "wb");
  if (f == nullptr) {
    std::perror(path.c_str());
    std::exit(1);
  }
  if (std::fwrite(data, 1, nbytes, f) != nbytes) {
    std::cerr << "short write " << path << "\n";
    std::exit(1);
  }
  std::fclose(f);
}

// A struct with text "hi" and three data bytes. readTextPointer and
// readDataPointer do not check nestingLimit, so limit 1 returns both.
static void write_blob(const std::string& path) {
  capnp::MallocMessageBuilder msg;
  auto root = msg.getRoot<capnp::AnyPointer>().initAsAnyStruct(0, 2);
  root.getPointerSection()[0].setAs<capnp::Text>("hi");
  unsigned char raw[3] = {1, 2, 3};
  root.getPointerSection()[1].setAs<capnp::Data>(capnp::Data::Reader(raw, 3));
  auto flat = capnp::messageToFlatArray(msg);
  std::ofstream out(path);
  if (!out) {
    std::perror(path.c_str());
    std::exit(1);
  }
  for (int limit : {1, 2}) {
    capnp::ReaderOptions opt;
    opt.nestingLimit = limit;
    capnp::FlatArrayMessageReader reader(flat, opt);
    try {
      auto s = reader.getRoot<capnp::AnyStruct>();
      auto text = s.getPointerSection()[0].getAs<capnp::Text>();
      auto data = s.getPointerSection()[1].getAs<capnp::Data>();
      out << limit << " ok " << text.cStr() << " " << data.size();
      for (size_t i = 0; i < data.size(); i++) out << " " << int(data[i]);
      out << "\n";
    } catch (const kj::Exception& e) {
      out << limit << " err " << e.getDescription().cStr() << "\n";
    }
  }
}

int main(int argc, char** argv) {
  if (argc != 2) {
    std::cerr << "usage: depth-parity <fixture-dir>\n";
    return 2;
  }
  std::string dir = argv[1];
  const int depths[] = {1024, 1025, 1026, 5000};
  uint64_t words[4];
  for (int i = 0; i < 4; i++) {
    words[i] = chain_words(depths[i]);
  }
  write_bytes(dir + "/depth-totals.bin", words, sizeof(words));

  capnp::MallocMessageBuilder msg;
  build_chain(msg, 1026);
  capnp::MallocMessageBuilder dst;
  dst.setRoot(msg.getRoot<capnp::AnyPointer>().asReader());
  auto flat = capnp::messageToFlatArray(dst);
  write_bytes(dir + "/depth-copy-1026.bin", flat.begin(), flat.size() * sizeof(capnp::word));
  write_blob(dir + "/depth-blob.txt");
  return 0;
}
