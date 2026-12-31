@0xb1a2c3d4e5f60718;
using Json = import "/capnp/compat/json.capnp";
struct DeepAudit {
  union {
    simple @0 :UInt32;
    nest :group $Json.flatten() {
      g0 :group $Json.flatten() {
      v @1 :UInt32;
    }
    }
  }
}
