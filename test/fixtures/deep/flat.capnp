@0x9c8b7a6f5e4d3c2b;
using Json = import "/capnp/compat/json.capnp";
struct DeepFlat {
  g0 :group $Json.flatten() {
  g1 :group $Json.flatten() {
  v @0 :UInt32;
}
}
}
