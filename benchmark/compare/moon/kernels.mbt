///|
extern "wasm" fn read32(p : Int32) -> Int32 =
  #|(func (param i32) (result i32) local.get 0 i32.load)

///|
fn observe(x : Int32) -> Unit = "host" "observe"

///|
#export_name("mix")
pub fn mix(x : Int32) -> Int32 {
  (x * 31) ^ 19
}

///|
#export_name("run")
pub fn run(x : Int32, count : Int32) -> Int32 {
  let mut y = x
  for i = 0; i < count; i = i + 1 {
    y = mix(y)
  }
  y
}

///|
#export_name("report")
pub fn report(x : Int32, count : Int32) -> Int32 {
  let mut y = x
  for i = 0; i < count; i = i + 1 {
    y = mix(y)
    observe(y)
  }
  y
}

///|
#export_name("fold")
pub fn fold(seed : Int32, count : Int32, ptr : Int32) -> Int32 {
  let mut acc = seed
  for i = 0; i < count; i = i + 1 {
    let y = read32(ptr + i * 4) * 3 + 7
    let z = y & 65535
    acc = acc + (z & ((y >> 31) ^ -1) & ((z - 50000) >> 31))
  }
  acc
}
