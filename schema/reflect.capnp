@0xc5a1e7b2d3f40001;
# Dynamic reflection cases checked against Cap'n Proto C++ 1.6.1:
# annotation lists on every target, pointer fields built from the
# schema alone, and brands inherited from an enclosing generic scope.

struct Point {
  x @0 :Int32;
  y @1 :Int32;
}

annotation note @0xd1b2c3d4e5f60001 (*) :Text;
annotation weight @0xd1b2c3d4e5f60002 (*) :Int32;
annotation huge @0xd1b2c3d4e5f60003 (*) :UInt64;
annotation small @0xd1b2c3d4e5f60004 (*) :Int8;
annotation marker @0xd1b2c3d4e5f60005 (*) :Void;
annotation spot @0xd1b2c3d4e5f60006 (*) :Point;
annotation codes @0xd1b2c3d4e5f60007 (*) :List(Int32);
annotation words @0xd1b2c3d4e5f60008 (*) :List(Text);
annotation ratio @0xd1b2c3d4e5f60009 (*) :Float64;
annotation on @0xd1b2c3d4e5f6000a (*) :Bool;

struct Annotated $note("struct") $weight(-7) $marker {
  plain @0 :Int32 $note("field") $spot((x = 3, y = -4)) $codes([1, -2, 300000]);
  flag @1 :Bool $huge(0xfedcba9876543210) $small(-128) $ratio(2.5) $on(true);
  grp :group $note("group") {
    inner @2 :Text $words(["a", "bc", ""]);
  }
}

enum Color $note("enum") $huge(0xffffffffffffffff) {
  red @0 $note("red") $weight(1);
  green @1 $marker;
  blue @2;
}

interface Svc $note("iface") {
  call @0 (x :Int32 $note("param x"), y :Text $marker)
      -> (r :Text $weight(42)) $note("method") $words(["m"]);
  idle @1 ();
}

struct Holder {
  child @0 :Point;
  ints @1 :List(Int32);
  texts @2 :List(Text);
  points @3 :List(Point);
  name @4 :Text;
  blob @5 :Data;
  any @6 :AnyPointer;
  count @7 :UInt16;
}

struct Kinds {
  child @0 :Point;
  ints @1 :List(Int32);
  name @2 :Text;
  blob @3 :Data;
  svc @4 :Svc;
  any @5 :AnyPointer;
  points @6 :List(Point);
  texts @7 :List(Text);
}

struct Pair(A, B) {
  first @0 :A;
  second @1 :B;
}

struct Box(T) {
  value @0 :T;
}

struct Outer(T) {
  struct Inner {
    t @0 :T;
    bt @1 :Box(T);
  }
  pair @0 :Pair(Text, List(Int32));
  mixed @1 :Pair(T, Text);
  inner @2 :Inner;
  val @3 :T;
  boxed @4 :Box(Box(Text));
  boxT @5 :Box(T);
}

struct GenUse {
  outer @0 :Outer(Data);
  nested @1 :Box(Box(Text));
}
