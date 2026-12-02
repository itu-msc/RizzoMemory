/* Manual comparison only. Keep the outer borrowed boxed ABI and the
 * original add operand checks. Preserve the signed arithmetic sequence
 * on inputs where all the original operations are defined.
 */
static inline int64_t tb_raw_wide(int64_t a, int64_t b, int64_t c, int64_t d,
                                  int64_t e, int64_t f, int64_t g, int64_t h) {
    int64_t ab = a * b;
    int64_t cd = c * d;
    int64_t sum = ab + cd;
    int64_t ef = e * f;
    int64_t delta = sum - ef;
    int64_t gh = g * h;
    return delta + gh;
}
rz_box_t rizz_tb_wide_call(size_t _, rz_box_t* args) {
    int64_t x = rz_builtin_expect_int("add", 0, args[0]);
    int64_t c = x + 1;
    int64_t y = rz_builtin_expect_int("add", 0, args[1]);
    int64_t d = y + 2;
    int64_t e = x - 3;
    int64_t f = y - 4;
    int64_t g = x + 5;
    int64_t h = y + 6;
    return rz_make_int(tb_raw_wide(x, y, c, d, e, f, g, h));
}
