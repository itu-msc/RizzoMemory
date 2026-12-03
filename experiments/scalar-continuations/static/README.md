# Actual scalar formula code

The read-only static study generated final RC and C with the pinned
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`
compiler and d6bd48a sources, then compiled with GCC 14.2 O2 and
Emscripten 4.0.10 O2. Final RC is identical in typed off and int.
The successful dense formula path adds two immediate signed 64-bit
values. It does not allocate or mutate an input integer reference count.

The generic retained callback application misses the zero-capture path.
Its saturated call copies two boxes and retains and consumes the PAP.
The all-owned wrapper invokes the original borrowed formula and
decrements both immediate arguments. The existing typed helper changes
the formula body but leaves this wrapper and the generic call intact.

| Successful wrapper plus formula path | Typed off | Typed int |
|---|---:|---:|
| Native instructions | 47 | 49 |
| Copied argument array, bytes | 32 | 32 |
| Internal formula calls | 1 | 1 |
| Wasm temporary 64-bit stack stores | 6 | 12 |
| Wasm generic decrements | 2 | 2 |
| Integer allocations or actual RC writes | 0 | 0 |

A disposable C control adds the existing raw helper guard directly to
the exact all-owned wrapper. It reduces the successful native path to 29
instructions, removes the copied argument array and internal formula
call, and removes the Wasm temporary box stores and two generic
decrements. This is static evidence, not an optimized compiler or
measured speedup. It removes no heap requests or actual RC mutations.
The source-generated specialized continuation is a stronger distinct
candidate because it eliminates the persistent callback itself.

The archive contains generated C, RC and linked native/Wasm
disassemblies in off, int and scratch wrapper variants. Member hashes
are retained in evidence.sha256. The original scratch location is
`/tmp/rizzo-scalar-static.199CAD`. The static experiment did not run
a timing campaign or edit product source.
