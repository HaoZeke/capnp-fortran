// Reference values for test/test_reflect.f90 from Cap'n Proto C++.
//
// Usage: reflect_oracle <reflect.cgr.bin> <outdir>
//
// Loads the CodeGeneratorRequest with SchemaLoader and prints, on stdout,
// the annotation lists, the wire kind checks of DynamicStruct::Reader::get,
// the brand resolution of nested and inherited generic scopes, and the
// load result of mutated brands. It writes into <outdir>:
//   reflect-holder-any.bin   Holder built through DynamicStruct init
//   reflect-holder-noany.bin the same without the AnyPointer field
//   reflect-kinds.bin        one framed message per wire kind case
//   reflect-brand-*.cgr.bin  the mutated requests
// scripts/gen-reflect.sh builds and runs it.

#include <capnp/dynamic.h>
#include <capnp/message.h>
#include <capnp/schema-loader.h>
#include <capnp/schema.capnp.h>
#include <capnp/serialize.h>
#include <capnp/capability.h>
#include <capnp/any.h>
#include <kj/exception.h>
#include <kj/function.h>
#include <kj/io.h>
#include <kj/string.h>

#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <fcntl.h>
#include <string>
#include <unistd.h>
#include <vector>

namespace {

using capnp::word;

kj::Array<word> readWords(const char* path) {
  int fd = open(path, O_RDONLY);
  KJ_REQUIRE(fd >= 0, "cannot open", path);
  kj::FdInputStream in{kj::AutoCloseFd(fd)};
  auto bytes = in.readAllBytes();
  auto words = kj::heapArray<word>(bytes.size() / sizeof(word));
  memcpy(words.begin(), bytes.begin(), words.size() * sizeof(word));
  return words;
}

void writeBytes(const std::string& path, kj::ArrayPtr<const kj::byte> bytes) {
  FILE* f = fopen(path.c_str(), "wb");
  KJ_REQUIRE(f != nullptr, "cannot write", path);
  fwrite(bytes.begin(), 1, bytes.size(), f);
  fclose(f);
}

void writeMessage(const std::string& path, capnp::MessageBuilder& b) {
  auto flat = capnp::messageToFlatArray(b);
  writeBytes(path, flat.asBytes());
}

kj::String clean(kj::StringPtr s) {
  auto out = kj::heapString(s);
  for (auto& ch: out) {
    if ((unsigned char)ch < 0x20) ch = '?';
  }
  return out;
}

uint64_t findNode(capnp::schema::CodeGeneratorRequest::Reader req, kj::StringPtr leaf) {
  for (auto n: req.getNodes()) {
    kj::StringPtr dn = n.getDisplayName();
    auto colon = dn.findFirst(':');
    kj::StringPtr tail = dn;
    KJ_IF_MAYBE(c, colon) { tail = dn.slice(*c + 1); }
    if (tail == leaf) return n.getId();
  }
  KJ_FAIL_REQUIRE("node not found", leaf);
}

void printValue(capnp::SchemaLoader& loader, capnp::schema::Type::Reader type,
                capnp::schema::Value::Reader v) {
  switch (v.which()) {
    case capnp::schema::Value::VOID: printf("void"); break;
    case capnp::schema::Value::BOOL: printf("bool %s", v.getBool() ? "true" : "false"); break;
    case capnp::schema::Value::INT8: printf("int8 %d", (int)v.getInt8()); break;
    case capnp::schema::Value::INT32: printf("int32 %d", (int)v.getInt32()); break;
    case capnp::schema::Value::UINT64: printf("uint64 %" PRIu64, v.getUint64()); break;
    case capnp::schema::Value::FLOAT64: printf("float64 %.17g", v.getFloat64()); break;
    case capnp::schema::Value::TEXT: printf("text \"%s\"", v.getText().cStr()); break;
    case capnp::schema::Value::STRUCT: {
      auto s = loader.get(type.getStruct().getTypeId()).asStruct();
      auto r = v.getStruct().getAs<capnp::DynamicStruct>(s);
      printf("struct %s", kj::str(r).cStr());
      break;
    }
    case capnp::schema::Value::LIST: {
      auto lt = capnp::ListSchema::of(loader.getType(type.getList().getElementType()));
      auto r = v.getList().getAs<capnp::DynamicList>(lt);
      printf("list %s", kj::str(r).cStr());
      break;
    }
    default: printf("which %u", (unsigned)v.which()); break;
  }
}

void printAnnotations(capnp::SchemaLoader& loader, const char* target,
                      capnp::List<capnp::schema::Annotation>::Reader anns) {
  printf("ann %s count %u\n", target, anns.size());
  for (auto a: anns) {
    auto decl = loader.get(a.getId()).getProto();
    printf("ann %s id 0x%016" PRIx64 " ", target, a.getId());
    printValue(loader, decl.getAnnotation().getType(), a.getValue());
    printf("\n");
  }
}

void annotations(capnp::SchemaLoader& loader, capnp::schema::CodeGeneratorRequest::Reader req) {
  auto st = loader.get(findNode(req, "Annotated")).asStruct();
  printAnnotations(loader, "struct", st.getProto().getAnnotations());
  printAnnotations(loader, "field:plain", st.getFieldByName("plain").getProto().getAnnotations());
  printAnnotations(loader, "field:flag", st.getFieldByName("flag").getProto().getAnnotations());
  printAnnotations(loader, "field:grp", st.getFieldByName("grp").getProto().getAnnotations());
  auto grp = st.getFieldByName("grp").getType().asStruct();
  printAnnotations(loader, "group:inner", grp.getFieldByName("inner").getProto().getAnnotations());

  auto en = loader.get(findNode(req, "Color")).asEnum();
  printAnnotations(loader, "enum", en.getProto().getAnnotations());
  for (auto e: en.getEnumerants()) {
    auto t = kj::str("enumerant:", e.getProto().getName());
    printAnnotations(loader, t.cStr(), e.getProto().getAnnotations());
  }

  auto iface = loader.get(findNode(req, "Svc")).asInterface();
  printAnnotations(loader, "interface", iface.getProto().getAnnotations());
  for (auto m: iface.getMethods()) {
    auto t = kj::str("method:", m.getProto().getName());
    printAnnotations(loader, t.cStr(), m.getProto().getAnnotations());
    for (auto f: m.getParamType().getFields()) {
      auto pt = kj::str("param:", m.getProto().getName(), ".", f.getProto().getName());
      printAnnotations(loader, pt.cStr(), f.getProto().getAnnotations());
    }
    for (auto f: m.getResultType().getFields()) {
      auto rt = kj::str("result:", m.getProto().getName(), ".", f.getProto().getName());
      printAnnotations(loader, rt.cStr(), f.getProto().getAnnotations());
    }
  }
}

void buildHolder(capnp::StructSchema holder, capnp::StructSchema point,
                 const std::string& path, bool withAny) {
  capnp::MallocMessageBuilder b;
  auto root = b.initRoot<capnp::DynamicStruct>(holder);
  auto child = root.init("child").as<capnp::DynamicStruct>();
  child.set("x", 5);
  child.set("y", -6);
  auto ints = root.init("ints", 3).as<capnp::DynamicList>();
  ints.set(0, 1);
  ints.set(1, -2);
  ints.set(2, 2147483647);
  auto texts = root.init("texts", 3).as<capnp::DynamicList>();
  texts.set(0, "one");
  texts.set(1, "");
  texts.set(2, "three");
  auto pts = root.init("points", 2).as<capnp::DynamicList>();
  auto p0 = pts[0].as<capnp::DynamicStruct>();
  p0.set("x", 1);
  p0.set("y", 2);
  auto p1 = pts[1].as<capnp::DynamicStruct>();
  p1.set("x", 3);
  p1.set("y", 4);
  auto name = root.init("name", 6).as<capnp::Text>();
  memcpy(name.begin(), "holder", 6);
  auto blob = root.init("blob", 5).as<capnp::Data>();
  const kj::byte raw[5] = {0xde, 0xad, 0xbe, 0xef, 0x00};
  memcpy(blob.begin(), raw, 5);
  if (withAny) {
    auto any = root.init("any").as<capnp::AnyPointer>();
    auto ap = any.initAs<capnp::DynamicStruct>(point);
    ap.set("x", 7);
    ap.set("y", 8);
  }
  root.set("count", 9);
  writeMessage(path, b);
}

// Wire kind cases. Kinds has no data words and 8 pointers:
// child 0, ints 1, name 2, blob 3, svc 4, any 5, points 6, texts 7.
struct KindCase {
  const char* name;
  const char* field;
  std::vector<std::vector<uint64_t>> segs;
};

uint64_t structPtr(int32_t off, uint16_t dw, uint16_t pw) {
  return (uint64_t)(uint32_t)(off << 2) | ((uint64_t)dw << 32) | ((uint64_t)pw << 48);
}
uint64_t listPtr(int32_t off, unsigned esz, uint32_t n) {
  return (uint64_t)(uint32_t)((off << 2) | 1) | ((uint64_t)((n << 3) | esz) << 32);
}
uint64_t farPtr(uint32_t padWord, uint32_t seg, bool dbl) {
  return (uint64_t)((padWord << 3) | (dbl ? 4u : 0u) | 2u) | ((uint64_t)seg << 32);
}
uint64_t capPtr(uint32_t idx) { return 3u | ((uint64_t)idx << 32); }

// Root struct at word 1 with 8 pointer slots at words 1..8. Targets start
// at word 9. A slot at word s pointing at word t has offset t - s - 1.
std::vector<uint64_t> base(int slot, uint64_t ptr, std::vector<uint64_t> tail) {
  std::vector<uint64_t> w(9, 0);
  w[0] = structPtr(0, 0, 8);
  w[1 + slot] = ptr;
  for (auto x: tail) w.push_back(x);
  return w;
}
int32_t toTail(int slot) { return 9 - (1 + slot) - 1; }

std::vector<KindCase> kindCases() {
  std::vector<KindCase> cs;
  uint64_t hi = 0x0000000000006968ull;  // "hi\0"
  // A struct field whose pointer is a byte list.
  cs.push_back({"struct-has-list", "child", {base(0, listPtr(toTail(0), 2, 3), {hi})}});
  // A list field whose pointer is a struct.
  cs.push_back({"list-has-struct", "ints", {base(1, structPtr(toTail(1), 1, 0), {7})}});
  // Text and Data fields whose pointer is a struct.
  cs.push_back({"text-has-struct", "name", {base(2, structPtr(toTail(2), 1, 0), {7})}});
  cs.push_back({"data-has-struct", "blob", {base(3, structPtr(toTail(3), 1, 0), {7})}});
  // Data whose list has 4-byte elements.
  cs.push_back({"data-has-i32-list", "blob", {base(3, listPtr(toTail(3), 4, 2), {0x0000000200000001ull})}});
  // Text without its NUL.
  cs.push_back({"text-no-nul", "name", {base(2, listPtr(toTail(2), 2, 2), {hi})}});
  // List(Int32) holding bytes, pointers, a bit list, and a composite list.
  cs.push_back({"i32-has-bytes", "ints", {base(1, listPtr(toTail(1), 2, 3), {hi})}});
  cs.push_back({"i32-has-ptrs", "ints", {base(1, listPtr(toTail(1), 6, 1), {0})}});
  cs.push_back({"i32-has-bits", "ints", {base(1, listPtr(toTail(1), 1, 3), {5})}});
  cs.push_back({"i32-has-composite", "ints",
                {base(1, listPtr(toTail(1), 7, 2), {(uint64_t)(2u << 2) | (1ull << 32), 11, 12})}});
  // List(Point) holding a primitive list (upgrade) and a bit list.
  cs.push_back({"points-has-i64", "points", {base(6, listPtr(toTail(6), 5, 1), {42})}});
  cs.push_back({"points-has-bits", "points", {base(6, listPtr(toTail(6), 1, 3), {5})}});
  // List(Text) holding data-only structs.
  cs.push_back({"texts-has-dataonly", "texts",
                {base(7, listPtr(toTail(7), 7, 1), {(uint64_t)(1u << 2) | (1ull << 32), 0})}});
  // Far pointers: landing on a list and on a struct.
  cs.push_back({"far-to-list", "child",
                {base(0, farPtr(0, 1, false), {}), {listPtr(0, 2, 3), hi}}});
  cs.push_back({"far-to-struct", "child",
                {base(0, farPtr(0, 1, false), {}), {structPtr(0, 1, 0), 0x0000000600000005ull}}});
  // Double far whose tag is a list for a struct field.
  cs.push_back({"dfar-to-list", "child",
                {base(0, farPtr(0, 1, true), {}), {farPtr(0, 2, false), listPtr(0, 2, 3)}, {hi}}});
  // Capability pointers.
  cs.push_back({"struct-has-cap", "child", {base(0, capPtr(0), {})}});
  cs.push_back({"list-has-cap", "ints", {base(1, capPtr(0), {})}});
  cs.push_back({"text-has-cap", "name", {base(2, capPtr(0), {})}});
  cs.push_back({"cap-in-range", "svc", {base(4, capPtr(0), {})}});
  cs.push_back({"cap-out-of-range", "svc", {base(4, capPtr(5), {})}});
  cs.push_back({"cap-has-struct", "svc", {base(4, structPtr(toTail(4), 1, 0), {7})}});
  cs.push_back({"any-has-list", "any", {base(5, listPtr(toTail(5), 2, 3), {hi})}});
  cs.push_back({"any-has-cap", "any", {base(5, capPtr(9), {})}});
  // Far and double-far pointers to a capability word.
  cs.push_back({"far-to-cap", "svc", {base(4, farPtr(0, 1, false), {}), {capPtr(0)}}});
  cs.push_back({"dfar-to-cap", "svc",
                {base(4, farPtr(0, 1, true), {}), {farPtr(0, 2, false), capPtr(0)}, {0}}});
  cs.push_back({"any-far-to-cap", "any", {base(5, farPtr(0, 1, false), {}), {capPtr(0)}}});
  return cs;
}

kj::Array<word> frame(const std::vector<std::vector<uint64_t>>& segs) {
  size_t hdr = (segs.size() + 2) / 2;  // header words
  size_t total = hdr;
  for (auto& s: segs) total += s.size();
  auto out = kj::heapArray<word>(total);
  memset(out.begin(), 0, total * sizeof(word));
  uint32_t* h = reinterpret_cast<uint32_t*>(out.begin());
  h[0] = segs.size() - 1;
  for (size_t i = 0; i < segs.size(); i++) h[1 + i] = segs[i].size();
  size_t at = hdr;
  for (auto& s: segs) {
    memcpy(out.begin() + at, s.data(), s.size() * 8);
    at += s.size();
  }
  return out;
}

void kinds(capnp::StructSchema kindsSchema, const std::string& outdir) {
  std::vector<kj::byte> all;
  for (auto& c: kindCases()) {
    auto words = frame(c.segs);
    auto bytes = words.asBytes();
    all.insert(all.end(), bytes.begin(), bytes.end());
    kj::Maybe<kj::Exception> e = kj::runCatchingExceptions([&]() {
      capnp::FlatArrayMessageReader reader(words);
      kj::Vector<kj::Maybe<kj::Own<capnp::ClientHook>>> caps;
      caps.add(capnp::newBrokenCap("table entry 0"));
      capnp::ReaderCapabilityTable table(caps.releaseAsArray());
      auto root = table.imbue(reader.getRoot<capnp::AnyPointer>())
                       .getAs<capnp::DynamicStruct>(kindsSchema);
      auto v = root.get(c.field);
      switch (v.getType()) {
        case capnp::DynamicValue::LIST: v.as<capnp::DynamicList>().size(); break;
        default: break;
      }
    });
    KJ_IF_MAYBE(ex, e) {
      printf("kind %s %s throw %s\n", c.name, c.field, clean(ex->getDescription()).cStr());
    } else {
      printf("kind %s %s ok\n", c.name, c.field);
    }
  }
  writeBytes(outdir + "/reflect-kinds.bin", kj::arrayPtr(all.data(), all.size()));
}

const char* typeName(capnp::Type t) {
  switch (t.which()) {
    case capnp::schema::Type::TEXT: return "Text";
    case capnp::schema::Type::DATA: return "Data";
    case capnp::schema::Type::LIST: return "List";
    case capnp::schema::Type::STRUCT: return "Struct";
    case capnp::schema::Type::ANY_POINTER: return "AnyPointer";
    case capnp::schema::Type::INT32: return "Int32";
    default: return "other";
  }
}

void printType(const char* path, capnp::Type t) {
  printf("type %s %s", path, typeName(t));
  if (t.isStruct()) {
    auto proto = t.asStruct().getProto();
    printf(" %s", proto.getDisplayName().cStr());
  }
  if (t.isList()) printf(" of %s", typeName(t.asList().getElementType()));
  printf("\n");
}

void generics(capnp::SchemaLoader& loader, capnp::schema::CodeGeneratorRequest::Reader req) {
  auto use = loader.get(findNode(req, "GenUse")).asStruct();
  auto outer = use.getFieldByName("outer").getType().asStruct();
  auto pair = outer.getFieldByName("pair").getType();
  printType("outer.pair", pair);
  printType("outer.pair.first", pair.asStruct().getFieldByName("first").getType());
  printType("outer.pair.second", pair.asStruct().getFieldByName("second").getType());
  auto mixed = outer.getFieldByName("mixed").getType().asStruct();
  printType("outer.mixed.first", mixed.getFieldByName("first").getType());
  printType("outer.mixed.second", mixed.getFieldByName("second").getType());
  auto inner = outer.getFieldByName("inner").getType().asStruct();
  printType("outer.inner.t", inner.getFieldByName("t").getType());
  auto bt = inner.getFieldByName("bt").getType().asStruct();
  printType("outer.inner.bt.value", bt.getFieldByName("value").getType());
  printType("outer.val", outer.getFieldByName("val").getType());
  auto boxed = outer.getFieldByName("boxed").getType().asStruct();
  auto bv = boxed.getFieldByName("value").getType();
  printType("outer.boxed.value", bv);
  printType("outer.boxed.value.value", bv.asStruct().getFieldByName("value").getType());
  auto boxT = outer.getFieldByName("boxT").getType().asStruct();
  printType("outer.boxT.value", boxT.getFieldByName("value").getType());
  auto nested = use.getFieldByName("nested").getType().asStruct();
  auto nv = nested.getFieldByName("value").getType();
  printType("nested.value", nv);
  printType("nested.value.value", nv.asStruct().getFieldByName("value").getType());
  // Generic nodes read without a brand bind every parameter to AnyPointer.
  auto plainInner = loader.get(findNode(req, "Outer.Inner")).asStruct();
  printType("Inner.t", plainInner.getFieldByName("t").getType());
}

// Mutate the brand on GenUse.outer and report whether SchemaLoader takes it.
void fieldCase(const char* name, kj::ArrayPtr<const word> cgr, const std::string& outdir,
               kj::Function<void(capnp::schema::Field::Builder)> mutate);

void brandCase(const char* name, kj::ArrayPtr<const word> cgr, const std::string& outdir,
               kj::Function<void(capnp::schema::Brand::Builder)> mutate) {
  fieldCase(name, cgr, outdir, [&](capnp::schema::Field::Builder f) {
    if (f.getName().asReader() == "outer") mutate(f.getSlot().getType().getStruct().getBrand());
  });
}

void fieldCase(const char* name, kj::ArrayPtr<const word> cgr, const std::string& outdir,
               kj::Function<void(capnp::schema::Field::Builder)> mutate) {
  capnp::FlatArrayMessageReader in(cgr);
  capnp::MallocMessageBuilder b;
  b.setRoot(in.getRoot<capnp::schema::CodeGeneratorRequest>());
  auto req = b.getRoot<capnp::schema::CodeGeneratorRequest>();
  uint64_t useId = findNode(req.asReader(), "GenUse");
  for (auto n: req.getNodes()) {
    if (n.getId() != useId) continue;
    for (auto f: n.getStruct().getFields()) mutate(f);
  }
  writeMessage(outdir + "/reflect-brand-" + name + ".cgr.bin", b);
  auto flat = capnp::messageToFlatArray(b);
  capnp::FlatArrayMessageReader r(flat);
  capnp::SchemaLoader loader;
  auto rq = r.getRoot<capnp::schema::CodeGeneratorRequest>();
  kj::Maybe<kj::Exception> e = kj::runCatchingExceptions([&]() {
    for (auto n: rq.getNodes()) loader.load(n);
  });
  KJ_IF_MAYBE(ex, e) {
    printf("brand %s load throw %s\n", name, clean(ex->getDescription()).cStr());
    return;
  }
  printf("brand %s load ok\n", name);
  e = kj::runCatchingExceptions([&]() {
    auto use = loader.get(useId).asStruct();
    auto outer = use.getFieldByName("outer").getType().asStruct();
    auto path = kj::str("brand-", name, ".outer.val");
    printType(path.cStr(), outer.getFieldByName("val").getType());
  });
  KJ_IF_MAYBE(ex, e) {
    printf("brand %s val throw %s\n", name, clean(ex->getDescription()).cStr());
  }
}

void setU16(capnp::AnyStruct::Builder s, unsigned byteOff, uint16_t v) {
  auto data = s.getDataSection();
  data[byteOff] = v & 0xff;
  data[byteOff + 1] = v >> 8;
}

void brands(kj::ArrayPtr<const word> cgr, const std::string& outdir) {
  using capnp::schema::Brand;
  auto scopeDisc = capnp::Schema::from<Brand::Scope>().getProto().getStruct()
                       .getDiscriminantOffset() * 2;
  auto bindDisc = capnp::Schema::from<Brand::Binding>().getProto().getStruct()
                      .getDiscriminantOffset() * 2;
  auto typeDisc = capnp::Schema::from<capnp::schema::Type>().getProto().getStruct()
                      .getDiscriminantOffset() * 2;
  brandCase("scope-tag", cgr, outdir, [&](Brand::Builder br) {
    setU16(capnp::toAny(br.getScopes()[0]), scopeDisc, 7);
  });
  brandCase("binding-tag", cgr, outdir, [&](Brand::Builder br) {
    setU16(capnp::toAny(br.getScopes()[0].getBind()[0]), bindDisc, 5);
  });
  brandCase("binding-type-tag", cgr, outdir, [&](Brand::Builder br) {
    setU16(capnp::toAny(br.getScopes()[0].getBind()[0].getType()), typeDisc, 40);
  });
  auto anyDisc = capnp::Schema::from<capnp::schema::Type::AnyPointer>().getProto().getStruct()
                     .getDiscriminantOffset() * 2;
  brandCase("binding-anyptr-tag", cgr, outdir, [&](Brand::Builder br) {
    auto t = br.getScopes()[0].getBind()[0].getType();
    t.initAnyPointer().initUnconstrained().setAnyKind();
    setU16(capnp::toAny(t), anyDisc, 6);
  });
  brandCase("binding-list-elem-tag", cgr, outdir, [&](Brand::Builder br) {
    auto t = br.getScopes()[0].getBind()[0].getType();
    auto e = t.initList().initElementType();
    e.setText();
    setU16(capnp::toAny(e), typeDisc, 40);
  });
  brandCase("binding-int32", cgr, outdir, [&](Brand::Builder br) {
    br.getScopes()[0].getBind()[0].getType().setInt32();
  });
  brandCase("scope-inherit", cgr, outdir, [&](Brand::Builder br) {
    br.getScopes()[0].setInherit();
  });
  // Not a brand: the slot type of GenUse.nested itself carries the tag.
  fieldCase("field-type-tag", cgr, outdir, [&](capnp::schema::Field::Builder f) {
    if (f.getName().asReader() == "nested") setU16(capnp::toAny(f.getSlot().getType()), typeDisc, 40);
  });
}

}  // namespace

int main(int argc, char** argv) {
  if (argc != 3) {
    fprintf(stderr, "usage: %s reflect.cgr.bin outdir\n", argv[0]);
    return 2;
  }
  auto words = readWords(argv[1]);
  std::string outdir = argv[2];
  capnp::FlatArrayMessageReader reader(words);
  auto req = reader.getRoot<capnp::schema::CodeGeneratorRequest>();
  capnp::SchemaLoader loader;
  for (auto n: req.getNodes()) loader.load(n);

  annotations(loader, req);
  auto holder = loader.get(findNode(req, "Holder")).asStruct();
  auto point = loader.get(findNode(req, "Point")).asStruct();
  buildHolder(holder, point, outdir + "/reflect-holder-any.bin", true);
  buildHolder(holder, point, outdir + "/reflect-holder-noany.bin", false);
  kinds(loader.get(findNode(req, "Kinds")).asStruct(), outdir);
  generics(loader, req);
  brands(words, outdir);
  return 0;
}
