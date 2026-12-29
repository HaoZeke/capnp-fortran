#include <capnp/any.h>
#include <capnp/compat/json.h>
#include <capnp/message.h>
#include <capnp/schema-parser.h>
#include <capnp/serialize-text.h>
#include <kj/exception.h>
#include <kj/string.h>

#include <cstdint>
#include <cstdio>
#include <cstring>
#include <cstdlib>

namespace {

class RecoverCatcher : public kj::ExceptionCallback {
public:
  void onRecoverableException(kj::Exception&& e) override {
    if (seen) return;
    seen = true;
    desc = kj::str(e.getDescription());
  }

  bool seen = false;
  kj::String desc;
};

struct Sha {
  uint32_t s[8];
  uint64_t bits;
  uint8_t buf[64];
  unsigned n;
};

uint32_t rotr(uint32_t x, unsigned k) {
  return (x >> k) | (x << (32 - k));
}

void sha_init(Sha* h) {
  h->s[0] = 0x6a09e667u;
  h->s[1] = 0xbb67ae85u;
  h->s[2] = 0x3c6ef372u;
  h->s[3] = 0xa54ff53au;
  h->s[4] = 0x510e527fu;
  h->s[5] = 0x9b05688cu;
  h->s[6] = 0x1f83d9abu;
  h->s[7] = 0x5be0cd19u;
  h->bits = 0;
  h->n = 0;
}

void sha_block(Sha* h, const uint8_t* p) {
  static const uint32_t k[64] = {
      0x428a2f98u, 0x71374491u, 0xb5c0fbcfu, 0xe9b5dba5u, 0x3956c25bu, 0x59f111f1u,
      0x923f82a4u, 0xab1c5ed5u, 0xd807aa98u, 0x12835b01u, 0x243185beu, 0x550c7dc3u,
      0x72be5d74u, 0x80deb1feu, 0x9bdc06a7u, 0xc19bf174u, 0xe49b69c1u, 0xefbe4786u,
      0x0fc19dc6u, 0x240ca1ccu, 0x2de92c6fu, 0x4a7484aau, 0x5cb0a9dcu, 0x76f988dau,
      0x983e5152u, 0xa831c66du, 0xb00327c8u, 0xbf597fc7u, 0xc6e00bf3u, 0xd5a79147u,
      0x06ca6351u, 0x14292967u, 0x27b70a85u, 0x2e1b2138u, 0x4d2c6dfcu, 0x53380d13u,
      0x650a7354u, 0x766a0abbu, 0x81c2c92eu, 0x92722c85u, 0xa2bfe8a1u, 0xa81a664bu,
      0xc24b8b70u, 0xc76c51a3u, 0xd192e819u, 0xd6990624u, 0xf40e3585u, 0x106aa070u,
      0x19a4c116u, 0x1e376c08u, 0x2748774cu, 0x34b0bcb5u, 0x391c0cb3u, 0x4ed8aa4au,
      0x5b9cca4fu, 0x682e6ff3u, 0x748f82eeu, 0x78a5636fu, 0x84c87814u, 0x8cc70208u,
      0x90befffau, 0xa4506cebu, 0xbef9a3f7u, 0xc67178f2u};
  uint32_t w[64];
  for (int i = 0; i < 16; i++) {
    w[i] = (uint32_t)p[4 * i] << 24 | (uint32_t)p[4 * i + 1] << 16 |
           (uint32_t)p[4 * i + 2] << 8 | (uint32_t)p[4 * i + 3];
  }
  for (int i = 16; i < 64; i++) {
    uint32_t s0 = rotr(w[i - 15], 7) ^ rotr(w[i - 15], 18) ^ (w[i - 15] >> 3);
    uint32_t s1 = rotr(w[i - 2], 17) ^ rotr(w[i - 2], 19) ^ (w[i - 2] >> 10);
    w[i] = w[i - 16] + s0 + w[i - 7] + s1;
  }
  uint32_t a = h->s[0], b = h->s[1], c = h->s[2], d = h->s[3];
  uint32_t e = h->s[4], f = h->s[5], g = h->s[6], hh = h->s[7];
  for (int i = 0; i < 64; i++) {
    uint32_t S1 = rotr(e, 6) ^ rotr(e, 11) ^ rotr(e, 25);
    uint32_t ch = (e & f) ^ (~e & g);
    uint32_t t1 = hh + S1 + ch + k[i] + w[i];
    uint32_t S0 = rotr(a, 2) ^ rotr(a, 13) ^ rotr(a, 22);
    uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
    uint32_t t2 = S0 + maj;
    hh = g;
    g = f;
    f = e;
    e = d + t1;
    d = c;
    c = b;
    b = a;
    a = t1 + t2;
  }
  h->s[0] += a;
  h->s[1] += b;
  h->s[2] += c;
  h->s[3] += d;
  h->s[4] += e;
  h->s[5] += f;
  h->s[6] += g;
  h->s[7] += hh;
}

void sha_update(Sha* h, const uint8_t* p, size_t n) {
  h->bits += (uint64_t)n * 8;
  while (n > 0) {
    unsigned take = 64 - h->n;
    if (take > n) take = (unsigned)n;
    std::memcpy(h->buf + h->n, p, take);
    h->n += take;
    p += take;
    n -= take;
    if (h->n == 64) {
      sha_block(h, h->buf);
      h->n = 0;
    }
  }
}

void sha_final(Sha* h, uint8_t out[32]) {
  unsigned i = h->n;
  h->buf[i++] = 0x80;
  if (i > 56) {
    while (i < 64) h->buf[i++] = 0;
    sha_block(h, h->buf);
    i = 0;
  }
  while (i < 56) h->buf[i++] = 0;
  uint64_t bits = h->bits;
  for (int s = 7; s >= 0; s--) h->buf[56 + (7 - s)] = (uint8_t)(bits >> (s * 8));
  sha_block(h, h->buf);
  for (int w = 0; w < 8; w++) {
    out[4 * w] = (uint8_t)(h->s[w] >> 24);
    out[4 * w + 1] = (uint8_t)(h->s[w] >> 16);
    out[4 * w + 2] = (uint8_t)(h->s[w] >> 8);
    out[4 * w + 3] = (uint8_t)h->s[w];
  }
}

void sha_hex(const uint8_t* p, size_t n, char out[65]) {
  Sha h;
  sha_init(&h);
  sha_update(&h, p, n);
  uint8_t dig[32];
  sha_final(&h, dig);
  static const char* hexd = "0123456789abcdef";
  for (int i = 0; i < 32; i++) {
    out[2 * i] = hexd[dig[i] >> 4];
    out[2 * i + 1] = hexd[dig[i] & 15];
  }
  out[64] = 0;
}

void check_sha() {
  char hex[65];
  sha_hex(reinterpret_cast<const uint8_t*>(""), 0, hex);
  if (std::strcmp(hex, "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855") != 0) {
    std::fprintf(stderr, "sha256 empty mismatch %s\n", hex);
    std::exit(2);
  }
  sha_hex(reinterpret_cast<const uint8_t*>("abc"), 3, hex);
  if (std::strcmp(hex, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad") != 0) {
    std::fprintf(stderr, "sha256 abc mismatch %s\n", hex);
    std::exit(2);
  }
}

__attribute__((noinline)) uint64_t cast_u64(double d) {
  return static_cast<uint64_t>(d);
}

void probe_cast() {
  const char* text = "18446744073709551616";
  char* end = nullptr;
  double d = std::strtod(text, &end);
  uint64_t u = cast_u64(d);
  std::printf(
      "cast_u64(strtod)=%llu end=%ld\n",
      static_cast<unsigned long long>(u),
      static_cast<long>(end - text));
}

struct Row {
  const char* name;
  char schema;
  const char* type;
  char format;
  const char* input;
};

const Row kRows[] = {
    {"u8-256-tag", 'N', "Num", 't', "(u8 = 256, tag = 7)"},
    {"u8-256-i8", 'N', "Num", 't', "(u8 = 256, i8 = 42)"},
    {"u8-neg-tag", 'N', "Num", 't', "(u8 = -1, tag = 7)"},
    {"i8-float-tag", 'N', "Num", 't', "(i8 = 1.5, tag = 7)"},
    {"u8-1e20-tag", 'N', "Num", 't', "(u8 = 1e20, tag = 7)"},
    {"i64-overflow-tag", 'N', "Num", 't', "(i64 = 9223372036854775808, tag = 7)"},
    {"u8s-three", 'N', "Num", 't', "(u8s = [256, 257, 9223372036854775808])"},
    {"u8s-neg", 'N', "Num", 't', "(u8s = [-1, 256, 1])"},
    {"i8s-three", 'N', "Num", 't', "(i8s = [128, -129, 9223372036854775808])"},
    {"u16s-three", 'N', "Num", 't', "(u16s = [65536, 65537, 18446744073709551615])"},
    {"scores-two", 'N', "Num", 't', "(scores = [9223372036854775808, 4])"},
    {"u8-foo", 'N', "Num", 't', "(u8 = foo)"},
    {"u8-1x", 'N', "Num", 't', "(u8 = 1x)"},
    {"f64-NaN", 'N', "Num", 't', "(f64 = NaN)"},
    {"f64-nan", 'N', "Num", 't', "(f64 = nan)"},
    {"u8-inf", 'N', "Num", 't', "(u8 = inf)"},
    {"u8-nan", 'N', "Num", 't', "(u8 = nan)"},
    {"u8-junk", 'N', "Num", 't', "(u8 = 256 junk)"},
    {"u8-junk-tag", 'N', "Num", 't', "(u8 = 256 junk, tag = 7)"},
    {"u8s-foo", 'N', "Num", 't', "(u8s = [foo, 1])"},
    {"u64-two64-text", 'N', "Num", 't', "(u64 = 18446744073709551616)"},
    {"u64-neg-two64", 'N', "Num", 't', "(u64 = -18446744073709551616)"},
    {"def-u16-neg1", 'D', "Def", 't', "(u16 = -1)"},
    {"def-u16-neg0", 'D', "Def", 't', "(u16 = -0)"},
    {"def-u16-too-big", 'D', "Def", 't', "(u16 = -9223372036854775809)"},
    {"def-u16-min", 'D', "Def", 't', "(u16 = -9223372036854775808)"},
    {"def-u8-neg1", 'D', "Def", 't', "(u8 = -1)"},
    {"def-u64-neg1", 'D', "Def", 't', "(u64 = -1)"},
    {"def-u64-neg-two64", 'D', "Def", 't', "(u64 = -18446744073709551616)"},
    {"def-u16-hex", 'D', "Def", 't', "(u16 = -0x10)"},
    {"def-u16-oct", 'D', "Def", 't', "(u16 = -010)"},
    {"def-where-neg1", 'D', "Def", 't', "(where = (zip = -1))"},
    {"def-junk", 'D', "Def", 't', "(u8 = 256 junk)"},
    {"def-empty", 'D', "Def", 't', "()"},
    {"narrow-is", 'W', "Narrow", 't', "(is = [128, 1])"},
    {"narrow-is-big", 'W', "Narrow", 't', "(is = [-9223372036854775809, 1])"},
    {"narrow-us", 'W', "Narrow", 't', "(us = [65536, 1])"},
    {"narrow-us-neg", 'W', "Narrow", 't', "(us = [-1, 65536, 1])"},
    {"u8list-tag", 'U', "U8List", 't', "(us = [256, 1], tag = 7)"},
    {"u8list-foo", 'U', "U8List", 't', "(us = [foo, 1], tag = 7)"},
    {"outer-nested", 'O', "Outer", 't', "(i = (v = 2147483648, tag = 4), tag = 7)"},
    {"outer-inf", 'O', "Outer", 't', "(v = inf, tag = 7)"},
    {"outer-float-inf", 'O', "Outer", 't', "(f = inf, tag = 7)"},
    {"sample-where-title", 'S', "Sample", 't', "(where = (zip = -1), title = \"later\")"},
    {"sample-where-city-title", 'S', "Sample", 't',
     "(where = (zip = 65536, city = \"x\"), title = \"t\")"},
    {"num-u8s-tag", 'N', "Num", 't', "(u8s = [256, 1], tag = 7)"},
    {"sample-where-neg1", 'S', "Sample", 't', "(where = (zip = -1))"},
    {"sample-where-neg0", 'S', "Sample", 't', "(where = (zip = -0))"},
    {"sample-where-too-big", 'S', "Sample", 't', "(where = (zip = -9223372036854775809))"},
    {"sample-ubig-text-two64", 'S', "Sample", 't', "(ubig = 18446744073709551616)"},
    {"sample-json-zip-two64", 'S', "Sample", 'j', "{\"where\":{\"zip\":18446744073709551616}}"},
    {"sample-json-zip-q65536", 'S', "Sample", 'j', "{\"where\":{\"zip\":\"65536\"}}"},
    {"sample-json-zip-q65537", 'S', "Sample", 'j', "{\"where\":{\"zip\":\"65537\"}}"},
    {"sample-json-ubig-max", 'S', "Sample", 'j', "{\"ubig\":18446744073709551615}"},
    {"sample-json-ubig-two64", 'S', "Sample", 'j', "{\"ubig\":18446744073709551616}"},
    {"sample-json-ubig-qmax", 'S', "Sample", 'j', "{\"ubig\":\"18446744073709551615\"}"},
    {"num-json-u8-q257", 'N', "Num", 'j', "{\"u8\":\"257\"}"},
    {"num-json-u16-q65537", 'N', "Num", 'j', "{\"u16\":\"65537\"}"},
    {"num-json-i8-q128", 'N', "Num", 'j', "{\"i8\":\"128\"}"},
    {"num-json-ubig-two64", 'N', "Num", 'j', "{\"ubig\":18446744073709551616}"},
};

void one_line(const char* in, char* out, size_t cap) {
  size_t j = 0;
  if (in == nullptr) in = "";
  for (size_t i = 0; in[i] != 0 && j + 1 < cap; i++) {
    char c = in[i];
    if (c == '\n' || c == '\r') c = ' ';
    out[j++] = c;
  }
  out[j] = 0;
}

void run_row(const Row& row, capnp::StructSchema schema) {
  capnp::MallocMessageBuilder message;
  auto root = message.initRoot<capnp::DynamicStruct>(schema);
  bool fatal = false;
  kj::String fatal_desc = nullptr;
  bool recoverable = false;
  kj::String rec_desc = nullptr;
  {
    RecoverCatcher catcher;
    try {
      if (row.format == 'j') {
        capnp::JsonCodec codec;
        codec.setPrettyPrint(false);
        codec.handleByAnnotation(schema);
        codec.decode(kj::StringPtr(row.input), root);
      } else {
        capnp::TextCodec codec;
        codec.setPrettyPrint(false);
        codec.decode(kj::StringPtr(row.input), root);
      }
    } catch (const kj::Exception& e) {
      fatal = true;
      fatal_desc = kj::str(e.getDescription());
    }
    recoverable = catcher.seen;
    if (recoverable) rec_desc = kj::mv(catcher.desc);
  }

  const char* kind = "ok";
  const char* desc_src = "";
  if (fatal) {
    kind = "fatal";
    desc_src = fatal_desc.cStr();
  } else if (recoverable) {
    kind = "recoverable";
    desc_src = rec_desc.cStr();
  }
  char desc[400];
  one_line(desc_src, desc, sizeof(desc));
  std::printf("CASE %s kind=%s\n", row.name, kind);
  std::printf("input %s\n", row.input);
  std::printf("desc %s\n", desc);

  if (fatal) {
    std::printf("text -\ncanon_n 0\ncanon_hex -\ncanon_sha -\n");
    return;
  }

  capnp::TextCodec text;
  text.setPrettyPrint(false);
  kj::String encoded = text.encode(root.asReader());
  std::printf("text %s\n", encoded.cStr());

  capnp::AnyStruct::Reader any = root.asReader();
  auto canon = any.canonicalize();
  auto bytes = canon.asBytes();
  std::printf("canon_n %zu\n", bytes.size());
  std::printf("canon_hex ");
  for (size_t i = 0; i < bytes.size(); i++) std::printf("%02x", bytes[i]);
  std::printf("\n");
  char hex[65];
  sha_hex(bytes.begin(), bytes.size(), hex);
  std::printf("canon_sha %s\n", hex);
}

}  // namespace

int main(int argc, char** argv) {
  if (argc != 4) {
    std::fprintf(stderr, "usage: cpp14_text_oracle <text-schema> <codec-schema> <import-dir>\n");
    return 2;
  }
  check_sha();
  probe_cast();

  kj::StringPtr imports[1] = {kj::StringPtr(argv[3])};
  capnp::SchemaParser parser;
  capnp::ParsedSchema text_file = parser.parseDiskFile("text_oracle.capnp", argv[1], imports);
  capnp::ParsedSchema codec_file = parser.parseDiskFile("codec.capnp", argv[2], imports);
  capnp::StructSchema num = text_file.getNested("Num").asStruct();
  capnp::StructSchema def = text_file.getNested("Def").asStruct();
  capnp::StructSchema narrow = text_file.getNested("Narrow").asStruct();
  capnp::StructSchema u8list = text_file.getNested("U8List").asStruct();
  capnp::StructSchema outer = text_file.getNested("Outer").asStruct();
  capnp::StructSchema sample = codec_file.getNested("Sample").asStruct();

  std::printf("rows %zu\n", sizeof(kRows) / sizeof(kRows[0]));
  for (const Row& row : kRows) {
    capnp::StructSchema schema = num;
    if (row.schema == 'D') schema = def;
    else if (row.schema == 'W') schema = narrow;
    else if (row.schema == 'U') schema = u8list;
    else if (row.schema == 'O') schema = outer;
    else if (row.schema == 'S') schema = sample;
    run_row(row, schema);
  }
  return 0;
}
