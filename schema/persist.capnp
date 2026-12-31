@0xfe990cdf32550caa;
# Persistent.save against a C++ vat. Thing is saveable, Plain is not.
# Vault.restore turns a Ref back into a live Thing when the owner
# matches the one the Ref was sealed for.

using Persistent = import "/capnp/persistent.capnp".Persistent;

struct Ref {
  token @0 :Text;
  serial @1 :UInt64;
}

interface Thing extends(Persistent(Ref, Text)) {
  name @0 () -> (name :Text);
}

interface Plain {
  name @0 () -> (name :Text);
}

interface Vault {
  thing @0 () -> (cap :Thing);
  plain @1 () -> (cap :Plain);
  restore @2 (ref :Ref, owner :Text) -> (cap :Thing);
}
