mod repl;
#[cfg(feature = "stand")]
pub mod stand;
#[cfg(not(feature = "no_self_update"))]
pub mod update;

pub use repl::{PRESSED_CTRL_C, color_code, color_prim, repl};
