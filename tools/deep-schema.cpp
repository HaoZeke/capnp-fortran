// Deep schemas that Cap'n Proto C++ 1.6.1 can no longer compile from source,
// since its lexer stops at 64 nesting levels, and the 1.6.1 results on them.
//
//   deep-schema expand IN.cgr CHAIN N MODE OUT.cgr
//     IN.cgr is `capnp compile -o-` of a schema whose group chain is 2 deep.
//     CHAIN is the display name suffix of the first group. Its one field
//     is a group whose node holds the leaf fields. OUT.cgr repeats the
//     first group until the chain is N groups deep. MODE "same" keeps the
//     field name at every level; "numN" names the field of level j "g<j+N>".
//     Every other node, field and layout value is the compiler's.
//   deep-schema json IN.cgr TYPE JSON
//     Prints what `capnp convert json:text --short` prints for JSON as TYPE.
//   deep-schema value N OUT.bin
//     Writes the json.capnp Value (array = [...]) nested N deep around
//     (number = 1), copied as `capnp convert text:binary` copies its root.

#include <capnp/compat/json.capnp.h>
#include <capnp/compat/json.h>
#include <capnp/message.h>
#include <capnp/schema-loader.h>
#include <capnp/schema.capnp.h>
#include <capnp/serialize-text.h>
#include <capnp/serialize.h>
#include <kj/exception.h>

#include <fcntl.h>
#include <unistd.h>

#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <string>
#include <vector>

namespace sch = capnp::schema;

static capnp::ReaderOptions opts() {
  capnp::ReaderOptions o;
  o.traversalLimitInWords = 1ull << 40;
  o.nestingLimit = 1 << 20;
  return o;
}

static bool endsWith(const std::string& s, const std::string& t) {
  return s.size() >= t.size() && s.compare(s.size() - t.size(), t.size(), t) == 0;
}

static void writeOut(capnp::MessageBuilder& built, const char* path) {
  capnp::MallocMessageBuilder flat(1u << 20);
  flat.setRoot(built.getRoot<capnp::AnyStruct>().asReader());
  int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0644);
  if (fd < 0) {
    std::cerr << "deep-schema: cannot write " << path << "\n";
    std::exit(1);
  }
  capnp::writeMessageToFd(fd, flat);
  close(fd);
}

static int expand(const char* in, const std::string& chain, int n, const std::string& mode,
                  const char* out) {
  int fd = open(in, O_RDONLY);
  if (fd < 0) {
    std::cerr << "deep-schema: cannot read " << in << "\n";
    return 1;
  }
  capnp::StreamFdMessageReader reader(fd, opts());
  auto req = reader.getRoot<sch::CodeGeneratorRequest>();
  auto nodes = req.getNodes();

  int first = -1;
  for (unsigned i = 0; i < nodes.size(); i++) {
    if (endsWith(nodes[i].getDisplayName(), chain)) first = i;
  }
  if (first < 0 || n < 2) {
    std::cerr << "deep-schema: no group " << chain << "\n";
    return 1;
  }
  auto f = nodes[first];
  auto ffields = f.getStruct().getFields();
  if (!f.getStruct().getIsGroup() || ffields.size() != 1 ||
      ffields[0].which() != sch::Field::GROUP) {
    std::cerr << "deep-schema: " << chain << " is not a 1-field group chain\n";
    return 1;
  }
  uint64_t lastId = ffields[0].getGroup().getTypeId();
  int last = -1;
  for (unsigned i = 0; i < nodes.size(); i++) {
    if (nodes[i].getId() == lastId) last = i;
  }
  if (last < 0) {
    std::cerr << "deep-schema: missing inner group\n";
    return 1;
  }

  int offset = 0;
  bool same = mode == "same";
  if (!same) {
    if (mode.rfind("num", 0) != 0) {
      std::cerr << "deep-schema: mode is same or numN\n";
      return 1;
    }
    offset = std::atoi(mode.c_str() + 3);
  }
  std::string keep = ffields[0].getName();
  auto fieldName = [&](int j) { return same ? keep : "g" + std::to_string(j + offset); };
  if (fieldName(0) != keep) {
    std::cerr << "deep-schema: first field is " << keep << ", not " << fieldName(0) << "\n";
    return 1;
  }

  std::vector<uint64_t> ids(n);
  ids[0] = f.getId();
  ids[n - 1] = lastId;
  for (int j = 1; j < n - 1; j++) {
    ids[j] = (f.getId() ^ (0x9e3779b97f4a7c15ull * (uint64_t)j)) | (1ull << 63);
    for (auto node : nodes) {
      if (node.getId() == ids[j]) {
        std::cerr << "deep-schema: id collision\n";
        return 1;
      }
    }
  }

  capnp::MallocMessageBuilder msg(1u << 20);
  auto root = msg.initRoot<sch::CodeGeneratorRequest>();
  root.setCapnpVersion(req.getCapnpVersion());
  auto outNodes = root.initNodes(nodes.size() + n - 2);
  unsigned k = 0;
  std::string name = f.getDisplayName();
  for (unsigned i = 0; i < nodes.size(); i++) {
    if ((int)i == last) continue;
    outNodes.setWithCaveats(k++, nodes[i]);
    if ((int)i != first) continue;
    for (int j = 1; j < n; j++) {
      name += "." + fieldName(j - 1);
      outNodes.setWithCaveats(k, j == n - 1 ? nodes[last] : f);
      auto b = outNodes[k++];
      b.setId(ids[j]);
      b.setDisplayName(name);
      b.setDisplayNamePrefixLength(name.size() - fieldName(j - 1).size());
      b.setScopeId(ids[j - 1]);
    }
  }
  for (unsigned i = 0; i < outNodes.size(); i++) {
    auto b = outNodes[i];
    for (int j = 0; j < n - 1; j++) {
      if (b.getId() != ids[j]) continue;
      auto fld = b.getStruct().getFields()[0];
      fld.setName(fieldName(j));
      fld.getGroup().setTypeId(ids[j + 1]);
    }
  }
  root.setRequestedFiles(req.getRequestedFiles());
  auto info = req.getSourceInfo();
  int finfo = -1;
  for (unsigned i = 0; i < info.size(); i++) {
    if (info[i].getId() == f.getId()) finfo = i;
  }
  auto outInfo = root.initSourceInfo(info.size() + (finfo < 0 ? 0 : n - 2));
  k = 0;
  for (unsigned i = 0; i < info.size(); i++) {
    outInfo.setWithCaveats(k++, info[i]);
    if ((int)i != finfo) continue;
    for (int j = 1; j < n - 1; j++) {
      outInfo.setWithCaveats(k, info[i]);
      outInfo[k++].setId(ids[j]);
    }
  }
  writeOut(msg, out);
  return 0;
}

static int json(const char* in, const std::string& type, const char* text) {
  int fd = open(in, O_RDONLY);
  if (fd < 0) {
    std::cerr << "deep-schema: cannot read " << in << "\n";
    return 1;
  }
  capnp::StreamFdMessageReader reader(fd, opts());
  capnp::SchemaLoader loader;
  uint64_t id = 0;
  for (auto node : reader.getRoot<sch::CodeGeneratorRequest>().getNodes()) {
    loader.load(node);
    if (endsWith(node.getDisplayName(), ":" + type)) id = node.getId();
  }
  auto schema = loader.get(id).asStruct();
  capnp::MallocMessageBuilder message;
  capnp::JsonCodec codec;
  codec.setPrettyPrint(false);
  codec.handleByAnnotation(schema);
  auto root = message.initRoot<capnp::DynamicStruct>(schema);
  codec.decode(kj::StringPtr(text).asArray(), root);
  capnp::TextCodec tc;
  tc.setPrettyPrint(false);
  std::cout << tc.encode(root.asReader()).cStr() << "\n";
  return 0;
}

static int value(int n, const char* out) {
  capnp::MallocMessageBuilder msg;
  auto v = msg.initRoot<capnp::json::Value>();
  for (int i = 0; i < n; i++) v = v.initArray(1)[0];
  v.setNumber(1);
  writeOut(msg, out);
  return 0;
}

int main(int argc, char** argv) {
  std::string cmd = argc > 1 ? argv[1] : "";
  try {
    if (cmd == "expand" && argc == 7) {
      return expand(argv[2], argv[3], std::atoi(argv[4]), argv[5], argv[6]);
    }
    if (cmd == "json" && argc == 5) return json(argv[2], argv[3], argv[4]);
    if (cmd == "value" && argc == 4) return value(std::atoi(argv[2]), argv[3]);
  } catch (const kj::Exception& e) {
    std::cerr << e.getDescription().cStr() << "\n";
    return 1;
  }
  std::cerr << "usage: deep-schema expand IN CHAIN N MODE OUT | json IN TYPE JSON | value N OUT\n";
  return 2;
}
