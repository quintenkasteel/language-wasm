@external("host", "observe")
declare function observe(x: i32): void

export function mix(x: i32): i32 { return (x * 31) ^ 19 }

export function run(x: i32, count: i32): i32 {
  for (let i=0; i<count; i++) x = mix(x)
  return x
}

export function report(x: i32, count: i32): i32 {
  for (let i=0; i<count; i++) {
    x = mix(x)
    observe(x)
  }
  return x
}

export function fold(seed: i32, count: i32, ptr: i32): i32 {
  if (ASC_FEATURE_SIMD && count>=4) {
    let acc = i32x4.splat(0)
    while (count>=4) {
      const y = i32x4.add(i32x4.mul(v128.load(ptr), i32x4.splat(3)), i32x4.splat(7))
      const z = v128.and(y, i32x4.splat(65535))
      const keep = v128.and(i32x4.gt_s(y,i32x4.splat(0)),i32x4.lt_s(z,i32x4.splat(50000)))
      acc = i32x4.add(acc,v128.and(z,keep))
      ptr += 16
      count -= 4
    }
    seed += i32x4.extract_lane(acc,0) + i32x4.extract_lane(acc,1)
          + i32x4.extract_lane(acc,2) + i32x4.extract_lane(acc,3)
  }
  for (let i=0; i<count; i++) {
    const y = load<i32>(ptr+4*i)*3+7
    const z = y & 65535
    seed += z & ~(y>>31) & ((z-50000)>>31)
  }
  return seed
}
