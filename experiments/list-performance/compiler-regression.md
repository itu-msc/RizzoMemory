# Compiler list optimization regression

Run the existing compiler executable against the source fixture, then compile the
unmodified emitted C with ASan, UBSan and leak detection:

```sh
python3 experiments/list-performance/compiler-regression.py --build \
  --output experiments/list-performance/compiler-regression-verification.json
```

Omit `--build` if the current compiler has already been built. Pass
`--compiler /path/to/main.exe` to select that executable explicitly.

The matrix checks four list-performance modes, Perceus off and both-stores,
and eager and disabled constructor reuse. Every generated C fixture runs with
scheduler 0 and 4, and destination off and on. The native driver supplies only
well-typed constructor layouts, managed strings, immediate integers, PAPs and
signals. It does not use static Boolean references or fabricate malformed owners.

The C checks require full two-field projection and acquisition sequences, the
ordinary-object guard, unique reset or free, shared direct decrement,
ordinary fallback and reset-token consumption. They require retained unary
map and binary fold application in callback modes. Signal projections,
three-field constructors and borrowed record projections must not take the
two-field transfer. The nonterminal application retains the intervening
effectful call. The escaping intermediate remains a callable and must not
use the binary helper. Owned terminal application retains its original ABI.

The driver checks result values and object identities, unique and shared
lists, a unique prefix with a retained suffix, aliased records and list
elements, self-append, managed PAP captures with retained external
references, exact-arity and curried callbacks, effect order, and pending
destination state. It verifies signal payload references, retirement before
an effectful callback, indexed heap cleanup and no candidate visit for a
retired channel. Signal heap size and live edges must both return to zero.

The JSON evidence stores the executable and input hashes, emitted C and RC
hashes, the exact positive emitted sequences and excluded function bodies,
native binary hashes and every native result. No timing is collected.
