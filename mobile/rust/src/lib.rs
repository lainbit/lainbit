#![no_std]

use core::ffi::{c_char, c_int, c_void};
use core::ptr::{addr_of_mut, null_mut};

const JNI_VERSION_1_6: i32 = 0x0001_0006;

static mut NAME: [u8; 8] = *b"lainbit\0";
static mut ARGV: [*mut c_char; 2] = [null_mut(), null_mut()];
static mut ARGS: *mut *mut c_char = null_mut();
static mut ARGC: c_int = 1;

extern "C" {
    fn hs_init(argc: *mut c_int, argv: *mut *mut *mut c_char);
}

#[no_mangle]
pub extern "C" fn JNI_OnLoad(_vm: *mut c_void, _reserved: *mut c_void) -> i32 {
    unsafe {
        ARGV[0] = addr_of_mut!(NAME) as *mut c_char;
        ARGS = addr_of_mut!(ARGV) as *mut *mut c_char;
        hs_init(addr_of_mut!(ARGC), addr_of_mut!(ARGS));
    }
    JNI_VERSION_1_6
}

#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! {
    loop {}
}
