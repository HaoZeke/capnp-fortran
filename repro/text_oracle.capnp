@0x9a1b2c3d4e5f6071;

struct Num {
  big @0 :Int64;
  ubig @1 :UInt64;
  i8 @2 :Int8;
  u8 @3 :UInt8;
  u16 @4 :UInt16;
  scores @5 :List(Int64);
  people @6 :List(Text);
  u8s @7 :List(UInt8);
  i8s @8 :List(Int8);
  u16s @9 :List(UInt16);
  i16s @10 :List(Int16);
  us @11 :List(UInt16);
  is @12 :List(Int16);
  tag @13 :Int32;
  i16 @14 :Int16;
  i32 @15 :Int32;
  u32 @16 :UInt32;
  i64 @17 :Int64;
  u64 @18 :UInt64;
  f32 @19 :Float32;
  f64 @20 :Float64;
  later @21 :Int32;
}

struct Def {
  u8 @0 :UInt8 = 7;
  u16 @1 :UInt16 = 411;
  u32 @2 :UInt32 = 411;
  u64 @3 :UInt64 = 411;
  i8 @4 :Int8 = 7;
  i16 @5 :Int16 = 7;
  i32 @6 :Int32 = 7;
  i64 @7 :Int64 = 7;
  tag @8 :Int32 = 9;
  where :group {
    city @9 :Text = "Reykjavik";
    zip @10 :UInt16 = 411;
  }
  f64 @11 :Float64 = 1.5;
}

struct Narrow {
  is @0 :List(Int8);
  us @1 :List(UInt16);
}

struct U8List {
  us @0 :List(UInt8);
  tag @1 :Int32;
}

struct Inner {
  v @0 :Int32;
  tag @1 :Int32;
}

struct Outer {
  i @0 :Inner;
  tag @1 :Int32;
  v @2 :Int32;
  f @3 :Float64;
}
