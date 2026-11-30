// We need to forward routine registration from C to Rust
// to avoid the linker removing the static library.

void R_init_plyxp_zig(void *dll);

void R_init_plyxp(void *dll) {
    R_init_plyxp_zig(dll);
}
