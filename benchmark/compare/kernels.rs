#![no_std]
#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! { core::arch::wasm32::unreachable() }

#[link(wasm_import_module = "host")]
extern "C" { fn observe(x: i32); }

#[no_mangle]
pub static mut INPUT: [i32; 262144] = [0; 262144];

#[no_mangle]
pub extern "C" fn mix(x: i32) -> i32 { x.wrapping_mul(31) ^ 19 }

#[no_mangle]
pub extern "C" fn run(mut x: i32, count: i32) -> i32 {
    for _ in 0..count { x = mix(x); }
    x
}

#[no_mangle]
pub extern "C" fn report(mut x: i32, count: i32) -> i32 {
    for _ in 0..count {
        x = mix(x);
        unsafe { observe(x); }
    }
    x
}

#[no_mangle]
pub extern "C" fn fold(mut seed: i32, count: i32, ptr: usize) -> i32 {
    if count <= 0 { return seed; }
    assert!(count <= 262144 && ptr == core::ptr::addr_of!(INPUT) as usize);
    for i in 0..count as usize {
        // The driver populates INPUT before each suite, with no callbacks in fold.
        let y = unsafe { INPUT[i] }.wrapping_mul(3).wrapping_add(7);
        let z = y & 65535;
        seed = seed.wrapping_add(z & !(y >> 31) & ((z-50000) >> 31));
    }
    seed
}
