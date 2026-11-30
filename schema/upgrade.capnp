@0x8123456789abcdef;

struct Old {
  a @0 :Int64;
  t @1 :Text;
}

struct New {
  a @0 :Int64;
  t @1 :Text;
  b @2 :Int64 = 987;
  u @3 :Text = "baz";
}

struct Inner {
  x @0 :Int32 = 5;
}

struct Host {
  p @0 :Inner;
  q @1 :Inner = (x = 8);
}

struct El {
  a @0 :Int32;
  b @1 :Int32;
}

struct OldWrap {
  xs @0 :List(Int32);
}

struct NewWrap {
  xs @0 :List(El);
}

struct VoidWrap {
  xs @0 :List(Void);
}

struct ElWrap {
  xs @0 :List(El);
}

struct Tiny {
  a @0 :Int32;
}

struct Wide {
  a @0 :Int32;
  b @1 :Int32;
  c @2 :Int64;
}

struct TinyList {
  xs @0 :List(Tiny);
}

struct WideList {
  xs @0 :List(Wide);
}

struct Share {
  left @0 :Text;
  right @1 :Text;
}

struct ShareWide {
  left @0 :Text;
  right @1 :Text;
  n @2 :Int64;
}

struct Loop {
  a @0 :Int64;
  next @1 :Loop;
}

struct LoopWide {
  a @0 :Int64;
  next @1 :LoopWide;
  b @2 :Int64;
}

struct Hop {
  p @0 :Cycle;
}

struct Cycle {
  a @0 :Int64;
  xs @1 :List(Hop);
}
