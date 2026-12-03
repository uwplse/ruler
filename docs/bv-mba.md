# Validating small polynomial bit-vector rewrites

For up to two variables and degree at most four, validation evaluates the two expressions on a fixed list of word pairs. The result is exact at the width of the language, including for rules valid at just a few widths. Other candidates use the existing SMT path.

Let the inputs be x and y. The three words a = x & ~y, b = y & ~x and c = x & y have disjoint set bits. The fourth bit pattern, ~x & ~y, equals −1−a−b−c modulo the word modulus. Each uniform bitwise Boolean function of x and y is a sum of some of these four words. Consequently arithmetic combinations of such functions are integer polynomials in a,b,c. Addition takes the maximum of the degree bounds, multiplication adds them, and complementation sends p to −1−p. A literal is a bitwise atom only for the all-zero or all-one word. This accounts for the syntactic checks in `src/bv.rs`.

## Checking the table

Run `python3 scripts/check-bv-mba.py` from the source tree. It checks the actual Rust table using standard-library rational arithmetic. Degree d has C(3+d,d) monomials and the same number of listed points. Let v(x,y) be the row of those monomials evaluated at a,b,c. The test matrix V has one row per point. The script inverts V and verifies that, for each point and each choice of bits i,j, every entry of v(2x+i,2y+j) V⁻¹ has odd denominator.

Why does this cover arbitrary inputs? Appending two bits sends the triple (a,b,c) to twice the triple plus either zero or a coordinate unit vector. Substituting these affine functions acts by a single integer matrix on degree-d monomial rows. The verified equations therefore make the span of the listed rows over odd-denominator rationals closed under all four substitutions. It contains v(0,0). Reading the bits of any input pair proves that its row belongs to the span. Odd denominators are invertible modulo every power of two, so zero on the listed rows implies zero on every word pair at that width. Reducing table coordinates modulo the word width preserves these evaluations. Degree 0 through 4 use separately verified prefixes of length 1, 4, 10, 20 and 35.
