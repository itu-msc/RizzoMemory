/* Feasibility comparison only. The compiler does not emit this.
 * The borrowed Int arguments still enter through the boxed ABI. Keep the
 * original first failing operand diagnostics; all intermediate results are
 * Int. Arithmetic uses the same signed int64_t operations as the builtins.
 * Inputs must be in the domain where all original operations are defined.
 */
static inline int64_t tb_raw_affine(int64_t x, int64_t y) {
    return x * 3 + y;
}
rz_box_t rizz_tb_direct(size_t _, rz_box_t* args) {
    int64_t x = rz_builtin_expect_int("mul", 0, args[0]);
    int64_t y = rz_builtin_expect_int("add", 1, args[1]);
    int64_t a = tb_raw_affine(x, y);
    return rz_make_int(tb_raw_affine(a, x) - y);
}
