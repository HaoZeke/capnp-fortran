@0xd1e2f30415263748;
using Json = import "/capnp/compat/json.capnp";
struct DFUD70 $Json.discriminator(name = "kind") {
  union {
    none @0 :Void;
    g0 :group $Json.flatten() {
    g1 :group $Json.flatten() {
      v @1 :UInt32;
    }
    }
  }
}
