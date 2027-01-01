# CANTO

> **We make your code rhyme against its will.**

**CANTO** (*CANTO Ain't No Toy Organon*) is a native **C89 / C99 / C11-to-x86-64 compiler** written in ~12K lines of pure ANSI Common Lisp with **zero external Lisp dependencies**.

Feed it arbitrary, unmodified C—DOOM, Lua 5.4.7, or the entire `c-testsuite`—and CANTO forces every basic block into **metered, IPA-rhyming iambic dimeter**, executes live poetic padding instructions on your CPU, voices every stanza as **4-part Baroque counterpoint on a Neo-Riemannian $D_{12}$ Tonnetz**, and embeds the resulting **tamper-evident MIDI proof** directly inside your ELF binary.

### What CANTO Forces Your Code to Do

- **Adaptive multi-meter hardware prosody:** Every basic block is dependency-DAG scheduled into the minimum-pad Stage-1-verified classical meter—**4/4 Iambic Dimeter** (`0 1 0 1`), **4/4 Choriambic** (`1 0 0 1`, load-first), or **6/8 Anapestic Gigue** (`0 0 1 0 0 1`, 48B ALU-dense couplets)—and packed into AABB/AA end-rhyming stanzas verified against an embedded CMU Pronouncing Dictionary IPA kernel (`canto-stage1.lisp`). When the DAG cannot fill a beat, `--meter=strict` emits real, executed x86-64 instructions on `%r11d` (`xorl %r11d, %r11d` for `da`, `imull $1, %r11d, %r11d` for `DUM`)—**32.1%** of the instructions executing on your CPU in the C89 torture suite are literal poetic meter.
- **Tamper-evident $D_{12}$ Tonnetz & Baroque counterpoint attestation:** Every stanza is hashed into a closed Neo-Riemannian walk (`P`, `L`, `R`, `H = LPL`) on the 24-triad $D_{12}$ Tonnetz and voiced in 4-part Fuxian Species II counterpoint with meter-driven Baroque instrumentation (**Harpsichord** for 4/4 Iambic, **Positiv Organ** for 4/4 Choriambic, **Baroque Lute** for 6/8 Anapestic Gigue), octave-aware 5-limit Euler *Gradus Suavitatis* (`10.43` mean / `14` peak vs. `9.00` pure triad), Tymoczko parsimonious voice-leading (`3.17` semitones average $L_1$), Bjorklund Euclidean continuo rhythms ($E(k,8)$ in 4/4, $E(k,6)$ in 6/8), Clough–Douthett maximally even scales $\text{ME}(d,12)$, and an active Fuxian parallel 5th/8ve veto. Flip a single integer constant in a stanza and the $D_{12}$ harmonic seal fails to close (`dc != 0`). With `CANTO_EMBED_MIDI=1`, multi-TU stanzas are merged into a single Standard MIDI File and stamped into a `.canto.harmony` ELF section.
- **6-layer nanopass grammar isolation (`E0501 TowerLeakage`):** `canto-stage4.lisp` enforces strict `+`/`-` grammar deltas across layers (`MiniSurface` $\to$ `MiniX86`), blocking abolished forms like raw `goto` from leaking upward or being resurrected.
- **Real C, not toy snippets—and faster than `gcc -O0` across real workloads:** Passes **220 / 220 (`100%`) `c-testsuite` (`single-exec`)** (C11 `_Generic`, GNU statement expressions, 80-bit x87 `long double`, full System V AMD64 ABI, `-fPIC -shared`), compiles all **81 translation units of [`doomgeneric`](https://github.com/ozkl/doomgeneric)** (playable DOOM on Linux X11) and all **33 translation units of Lua 5.4.7** (full IEEE-754 SSE2 FPU, `libm`, closures, coroutines, `setjmp`/`longjmp`). Across a 5-workload benchmark suite (crypto, branch-heavy, byte-sieve memory, SSE2 `double` DGEMM, recursive quicksort), `--meter=soft` achieves a **1.37× geometric-mean speedup over `gcc -O0`** (beating `gcc -O0` on 4 of 5 workloads, up to **2.38×** on ChaCha20 QR and **1.72×** on Sieve)—and **even `--meter=strict` (executing live poetic padding) beats `gcc -O0` by 1.85×** on ChaCha20 QR and matches it on Sieve.

## Architecture

Pipeline per translation unit (`canto-cc-native.sh -c` or single-step compile+link):

```text
foo.c ──▶ gcc -E -std=gnu11 ──▶ Vacietis C89/C99/C11 parser ──▶ 6-Layer Nanopass Tower (L6..L1)
                                                                   ├── MiniCFG optimizer (fold, strength-red, copy-prop, DCE)
                                                                   ├── DAG iambic scheduler (0 1 0 1) & auto-rhymer
                                                                   ├── Stage 1 scansion, 64B P-IR & IPA rhyme verifier
                                                                   ├── Stage 5 D_12 Tonnetz seal, Gradus & SMF MIDI emitter
                                                                   └── Callee-saved GPR regalloc + PIE/PIC x86-64 emitter
                                                                       ──▶ GNU as ──▶ foo.o [──▶ gcc link + .canto.harmony]
```

| Component | File | Role |
| :--- | :--- | :--- |
| **Stage 1** | [`canto-stage1.lisp`](canto-stage1.lisp) | Scansion, fixed-width 64B P-IR byte-budget, and IPA end-rhyme verifier backed by an embedded ~90-word CMU Pronouncing Dictionary kernel (extensible via external JSON). |
| **Stage 4** | [`canto-stage4.lisp`](canto-stage4.lisp) | Nanopass tower engine (`define-canto-layer`, `+`/`-` grammar inheritance, `E0501 TowerLeakage` enforcement, `compile-tower`). |
| **Stage 5** | [`canto-stage5.lisp`](canto-stage5.lisp) | Acoustic attestation & Standard MIDI File (SMF) encoder: Neo-Riemannian $D_{12}$ Tonnetz walks (`P`, `L`, `R`, `H = LPL`), Tymoczko $L_1$ voice-leading distance, octave-aware 5-limit Euler *Gradus Suavitatis*, Bjorklund Euclidean rhythms $E(k,8)$, Clough–Douthett maximally even scales $\text{ME}(d,12)$, and Fuxian parallel 5th/8ve veto. |
| **Compiler & Backend** | [`canto-mini.lisp`](canto-mini.lisp) | 6-layer nanopass compiler (`MiniSurface` $\to$ `MiniTyped` $\to$ `MiniCFG` $\to$ `MiniScheduled` $\to$ `MiniPIR` $\to$ `MiniX86`): `MiniCFG` optimizer, dependency-DAG prosodic scheduler, auto-rhyming stanza packer, callee-saved GPR allocator (`%rbx`, `%r12`–`%r15`), SSE2 + x87 FPU, and PIE/PIC x86-64 emitter. |
| **C Frontend** | [`canto-c-frontend.lisp`](canto-c-frontend.lisp) | Lowers Vacietis C89/C99/C11 ASTs (spiral-rule declarators, anonymous structs/unions, bitfields, designated/brace-elided initializers, compound literals, `_Generic`, GNU `({ ... })`, `switch` with $O(\log N)$ binary-search dispatch & Duff's device, `va_list`, multi-TU `static`/`inline` linkage) into Layer 6 `MiniSurface`. |
| **C Parser** | [`vendor/vacietis/`](vendor/vacietis/) | Vendored, dependency-free LLGPL Vacietis C reader, extended for LP64 SysV ABI types, spiral-rule declarators, `_Generic`, GNU extensions, `long double`, and C23 `true`/`false`/`nullptr`. |
| **Driver** | [`canto-cc-native.sh`](canto-cc-native.sh) | Drop-in `CC` wrapper supporting `-c`, `-S`, `-E`, `-fPIC`/`-shared`, `-MD`/`-MMD`/`-MF`/`-MT`/`-MQ`/`-MP`, `--meter=strict\|soft`, single-step compile+link (zero silent `gcc` fallback), and `.canto.harmony` ELF section merging. |

## What Is Actually Happening in the Binary

No hand-waving—here is what `objdump -d` and `objcopy --dump-section .canto.harmony` show on CANTO-compiled code:

- **Executed iambic meter:** `schedule-block-to-stanzas` performs real dependency-DAG lookahead to pack instructions into iambic dimeter (`da DUM da DUM`: unstressed ALU = `0`, stressed MEM/MUL/CALL/CTRL = `1`). When the dependency graph cannot fill a beat, `--meter=strict` emits real executed scratch instructions on `%r11d`—`xorl %r11d, %r11d` (`da`) and `imull $1, %r11d, %r11d` (`DUM`).
- **Rhyming & $D_{12}$ sealing:** Every stanza is packed into 2-line (couplet) or 4-line (quatrain) P-IR blocks with AABB/AA end-rhyme tags checked by Stage 1 (`verify-pir`) and hashed into unforced $D_{12}$ Tonnetz seals by Stage 5 (`build-stanza-chords`) on every compilation. In `.s`, rhyme words appear as `# rhyme: <word>` annotations; in the linked ELF (with `CANTO_EMBED_MIDI=1`), the full polyphonic SMF proof lives in `.canto.harmony` (`readonly,noload`).
- **Meter modes (`--meter=strict|soft`):** `--meter=strict` (default) emits live executed `%r11d` iambic padding ops; `--meter=soft` (`CANTO_METER=soft` or `--meter=soft`) preserves DAG scheduling, Stage 1 rhyme/scansion verification, Stage 5 $D_{12}$ sealing, and single-use `cmp+jcc` macro-fusion while eliding `%r11d` padding instructions.
- **Optimization & register allocation:** `optimize-cfg-blocks` runs unreachable block elimination, address-taken analysis, constant folding, algebraic identities, power-of-two multiply strength reduction (`* 8` $\to$ `shl 3`), copy propagation, and 2-pass dead-temp elimination. `allocate-callee-saved-gprs` promotes up to 5 hot non-address-taken locals per function into `%rbx` and `%r12`–`%r15` (with remaining locals/spills in `-N(%rbp)` stack slots).
- **IEEE-754 SSE2 + 80-bit x87 FPU & SysV AMD64 ABI:** Full scalar `float`/`double` (`:f32`/`:f64`) SSE2 codegen, 80-bit x87 `long double` (`:f80`, 16B/16B-aligned `fldt`/`fstpt`), 6 GP + 8 XMM register passing, stack spill, variadic `float -> double` promotion (`%al = n_xmm`), 176-byte `va_list` FP save area, SysV struct-by-value pass/return (`INTEGER`/`SSE`/`MEMORY` + hidden `sret` for `> 16B`), struct `va_arg`, and `@GOTPCREL`/`@PLT` shared libraries.
- **Explicit scope & diagnostics:** Preprocessing uses `gcc -E`, assembly uses GNU `as`, and linking uses `gcc`. Unsupported constructs (`_Static_assert(0)`, GNU inline `__asm__`, unknown `__builtin_*`) fail loudly at compile time rather than silently miscompiling or falling back to `gcc`. Computed-goto (`&&label`), `__int128`, `_Complex`, VLAs, and `_Atomic` are outside the current subset (e.g., Lua 5.4.7 builds cleanly with standard `-DLUA_USE_JUMPTABLE=0`).

## Microarchitecture Notes: OoO vs. In-Order & Cache-Line Scaling

- **Why `--meter=soft` and `cmp + br` fusion matter on OoO cores:** On modern out-of-order x86-64 cores (Zen, Golden Cove, etc.), hardware register renaming hides independent `%r11d` padding on straight-line ALU code, so `--meter=strict` pays its tax in decode width, ROB/uop-cache capacity, and I-cache footprint. Eliding `%r11d` padding and fusing `cmp + jcc` reclaims those front-end resources directly.
- **In-order & VLIW trade-offs:**
  - On **interlocked in-order CPUs** (e.g., ARM Cortex-A53/A55, RISC-V C906/SiFive U74), `--meter=soft` keeps DAG interleaving (`ALU` / `MEM`) intact to hide load-use latency without wasting issue slots on dead work.
  - On **exposed-pipeline / VLIW / DSP targets** (e.g., Hexagon, TI C6x, MIPS-I delay slots) where NOPs are architecturally required for hazard resolution or bundle alignment, `--meter=strict` maps directly to explicit delay-slot / VLIW-bundle filling rather than ornamental padding.
- **Scaling poetic form to L1i cache-line size:** Stage 1 verifies P-IR stanzas against a 64-byte fixed-width model (`:fixed32`, 16 ops $\times$ 4B = one 4-line iambic dimeter quatrain) and emits `.p2align 6` (64B) on x86-64. Because x86-64 instructions are variable-length, actual `.text` stanzas exceed 64 bytes; on a true fixed-width 32-bit ISA, the natural poetic form scales with L1i line size:
  - **32B L1i** (embedded MCUs): 8 ops = 1 couplet (2 lines of dimeter).
  - **64B L1i** (x86-64, Cortex-A, standard RISC-V): 16 ops = 1 quatrain (4 lines of dimeter).
  - **128B L1i** (Apple Silicon M-series): 32 ops = 1 octave or 4 lines of iambic tetrameter.

## Measured Benchmarks & Acoustic Attestation

Measured on **Linux x86-64 (AMD Ryzen 5 3600 6-Core, GCC 16.2.0, SBCL 2.4.5)** via [`./bench.sh`](bench.sh):

### Stage 5 v4 Acoustic Attestation

| Suite | Stanzas | Meter & Timbre Profile (4/4 Iambic · 4/4 Choriambic · 6/8 Gigue) | Mean / Peak Gradus (Triad = 9.00) | Avg VL $L_1$ | Ornaments | Status |
| :--- | ---: | :--- | :---: | ---: | ---: | :---: |
| **5-Workload Bench Suite** | 97 | `53` Harpsichord · `22` Positiv Organ · `22` Baroque Lute | `10.57` / `14` | `3.09` st | `2.7%` | `Q.E.D.` |
| **C89 Torture Suite** | 119 | `81` Harpsichord · `12` Positiv Organ · `26` Baroque Lute | `10.43` / `14` | `3.17` st | `1.5%` | `Q.E.D.` |

All stanzas close their $D_{12}$ Tonnetz walk (`dc = 0`); flipping a single integer constant breaks closure (`dc != 0`).

### C89 Torture Suite — Meter & Codegen (119 verified stanzas)

| Mode | `.text` Size | Emitted Insns | `%r11d` Pad Ops | Fused `cmp+jcc` | `setcc` Materializations | Callee-Saved GPR Refs |
| :--- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--meter=strict` (default) | 12,843 B | 2,005 | 643 (32.1%) | 6 | 44 | 313 |
| `--meter=soft` | **10,587 B** (-17.6%) | **1,236** (-38.4%) | **0** (0.0%) | **33** | **17** | 313 |

### Multi-Workload Runtime Benchmarks (best / median of 5 runs)

All 4 builds produce bit-for-bit identical checksums (`0x22dd874f`, `0x435378f2`, `0x0011f77e`, `0x0bdd8000`, `0xfee895eb`):

| Workload (Regime) | CANTO `--meter=strict` | CANTO `--meter=soft` | `gcc -O0` | `gcc -O2` | `soft` vs `gcc -O0` |
| :--- | ---: | ---: | ---: | ---: | ---: |
| **ChaCha20 QR 20M** (ALU / Bitwise) | **0.1575s** / 0.1582s | **0.1226s** / 0.1230s | 0.2918s / 0.2924s | 0.0589s / 0.0591s | **2.38×** |
| **Sieve 1M × 15** (Memory / Byte Array) | **0.1027s** / 0.1081s | **0.0599s** / 0.0677s | 0.1030s / 0.1049s | 0.0130s / 0.0133s | **1.72×** |
| **Branch Sum 50M** (Control Flow) | 0.4473s / 0.4483s | **0.2253s** / 0.2276s | 0.2851s / 0.2860s | 0.0648s / 0.0650s | **1.27×** |
| **Quicksort 200K** (Recursive Calls) | 0.0270s / 0.0271s | **0.0183s** / 0.0184s | 0.0225s / 0.0228s | 0.0131s / 0.0134s | **1.23×** |
| **DGEMM 192×192** (SSE2 `double` FPU) | 0.0335s / 0.0336s | 0.0264s / 0.0265s | 0.0200s / 0.0200s | 0.0017s / 0.0018s | 0.76× |
| **Geometric Mean vs `gcc -O0`** | **0.90×** | **1.37×** (3.73× of `-O2`) | 1.00× | 5.11× | **1.37×** |

`.text` size across all 5 kernels: `CANTO strict = 10,243 B`, `CANTO soft = 9,263 B` (`-9.6%`), `gcc -O0 = 2,088 B`, `gcc -O2 = 2,610 B`. DGEMM lags `gcc -O0` because CANTO's register allocator currently promotes GPR locals (`%rbx`, `%r12`–`%r15`) while keeping scalar SSE2 `double` locals in stack slots (and `gcc -O2` auto-vectorizes with SIMD/FMA).

## Verification & Benchmarks

Requires SBCL (or ECL/CLISP), GCC, and GNU `as` on Linux x86-64:

```bash
./verify-all.sh     # Full 5-stage verification + live x86-64 C89/FPU/C99/C11/-fPIC proofs
./bench.sh          # Reproduce Stage 5 attestation, static meter, and runtime benchmarks
```

Individual suites:

```bash
sbcl --script canto-stage1.lisp                 # Stage 1 scansion & IPA rhyme verifier
sbcl --script canto-stage4.lisp --trace         # Stage 4 nanopass tower & E0501 isolation
sbcl --script canto-stage5.lisp --test          # Stage 5 D12 canary, Gradus & Fuxian veto
sbcl --script canto-mini.lisp --test            # Canto-Mini v2 (ChaCha20 + standalone ELF)
sbcl --script canto-c-frontend.lisp --test      # Vacietis C89/C99/C11 torture suite
```

## Building Real-World Targets

### `doomgeneric` (81 TUs)

```bash
git clone https://github.com/ozkl/doomgeneric.git
cd doomgeneric/doomgeneric
CANTO_EMBED_MIDI=1 make -f Makefile.xlib CC=/path/to/canto/canto-cc-native.sh
./doomgeneric -iwad /path/to/doom1.wad
```

Provide your own shareware or registered `doom1.wad` (not included in this repository). With `CANTO_EMBED_MIDI=1`, you can extract the musical proof straight out of the DOOM binary via `objcopy --dump-section .canto.harmony=doom.mid doomgeneric`.

### Lua 5.4.7 (33 TUs)

```bash
CANTO_EMBED_MIDI=1 make -C lua-5.4.7/src posix CC=/path/to/canto/canto-cc-native.sh MYCFLAGS="-DLUA_USE_JUMPTABLE=0"
```

### Driver Toggles (`canto-cc-native.sh`)

- `CANTO_METER=strict|soft` (or `--meter=strict|soft`; default `strict`) — toggle live `%r11d` iambic padding while preserving verified P-IR, $D_{12}$ sealing, and `cmp+jcc` fusion.
- `CANTO_EMBED_MIDI=1` — emit Stage 5 `.mid` and embed merged `.canto.harmony` SMF section into the final ELF via `objcopy`.
- `CANTO_ALLOW_C_GOTO=1` (default `1` for legacy C89 codebases like Doom; set `0` for strict `E0501 TowerLeakage`).
- `CANTO_KEEP_TEMPS=1` — preserve `.i`, `.s`, and `.pir` alongside each `.o`.

## License

MIT — see [`LICENSE`](LICENSE). Vendored Vacietis C parser in [`vendor/vacietis/`](vendor/vacietis/) is licensed under the LLGPL ([`vendor/vacietis/LICENSE`](vendor/vacietis/LICENSE)).
