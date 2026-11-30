// Canonical and framed bytes of builder upgrades, Cap'n Proto C++ 1.4.0.
// schema/upgrade.capnp is compiled to upgrade.capnp.h beside this file.
// The first argument is the directory that receives the fixtures.
#include "upgrade.capnp.h"
#include <capnp/message.h>
#include <capnp/serialize.h>
#include <kj/io.h>
#include <fcntl.h>
#include <unistd.h>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <iostream>
#include <string>

static void write_file(const std::string& path, kj::ArrayPtr<const capnp::word> words) {
  auto bytes = words.asBytes();
  int fd = ::open(path.c_str(), O_CREAT | O_TRUNC | O_WRONLY, 0644);
  if (fd < 0) {
    std::cerr << "open " << path << " failed\n";
    std::_Exit(1);
  }
  auto n = ::write(fd, bytes.begin(), bytes.size());
  ::close(fd);
  if (n != static_cast<ssize_t>(bytes.size())) {
    std::cerr << "short write " << path << "\n";
    std::_Exit(1);
  }
}

template <typename Reader>
static void dump_canon(const std::string& dir, const char* tag, Reader reader) {
  write_file(dir + "/upgrade-" + tag + ".canonical.bin", capnp::canonicalize(reader));
}

static void dump_framed(const std::string& dir, const char* tag, capnp::MessageBuilder& b) {
  write_file(dir + "/upgrade-" + tag + ".framed.bin", capnp::messageToFlatArray(b));
}

int main(int argc, char** argv) {
  std::string dir = argc > 1 ? argv[1] : "test/fixtures";

  {
    capnp::MallocMessageBuilder b;
    auto old = b.initRoot<Old>();
    old.setA(42);
    old.setT("hi");
    auto neu = b.getRoot<New>();
    neu.setB(5);
    neu.setU("zz");
    dump_canon(dir, "struct", b.getRoot<New>().asReader());
    dump_framed(dir, "struct", b);
  }

  {
    capnp::MallocMessageBuilder b;
    auto xs = b.initRoot<OldWrap>().initXs(2);
    xs.set(0, 10);
    xs.set(1, 20);
    auto els = b.getRoot<NewWrap>().getXs();
    els[0].setB(3);
    els[1].setB(4);
    dump_canon(dir, "list", b.getRoot<NewWrap>().asReader());
    dump_framed(dir, "list", b);
  }

  {
    capnp::MallocMessageBuilder b;
    b.initRoot<VoidWrap>().initXs(3);
    b.getRoot<ElWrap>().getXs()[1].setA(9);
    dump_canon(dir, "void", b.getRoot<ElWrap>().asReader());
    dump_framed(dir, "void", b);
  }

  {
    capnp::MallocMessageBuilder b;
    auto xs = b.initRoot<TinyList>().initXs(2);
    xs[0].setA(10);
    xs[1].setA(20);
    b.getRoot<WideList>().getXs()[0].setC(99);
    dump_canon(dir, "wide", b.getRoot<WideList>().asReader());
    dump_framed(dir, "wide", b);
  }

  {
    capnp::MallocMessageBuilder b;
    b.initRoot<Host>().getP().setX(3);
    dump_canon(dir, "null", b.getRoot<Host>().asReader());
    dump_framed(dir, "null", b);
  }

  {
    // Root plus the old struct fill the segment, so the text is already far.
    capnp::MallocMessageBuilder b(3);
    auto old = b.initRoot<Old>();
    old.setA(42);
    old.setT("hi");
    auto neu = b.getRoot<New>();
    neu.setB(5);
    neu.setU("zz");
    dump_framed(dir, "far", b);
  }

  {
    // The text fits, and the segment is then full. The widened struct's
    // text pointer is a double-far landing pad.
    capnp::MallocMessageBuilder b(4);
    auto old = b.initRoot<Old>();
    old.setA(42);
    old.setT("hi");
    // setB touches only the new data word. setU would allocate another
    // text into the landing-pad segment; that allocation is not the upgrade.
    b.getRoot<New>().setB(5);
    dump_framed(dir, "dfar", b);
  }
  return 0;
}
