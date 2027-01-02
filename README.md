# CANTO

> **We make your code rhyme against its will.**

**CANTO** (*CANTO Ain't No Toy Organon*) is a native C89/C99/C11-to-x86-64 compiler written from scratch in pure ANSI Common Lisp, with zero external Lisp dependencies.

Every basic block it compiles is scheduled into classical poetic meter and checked for IPA end-rhymes. When a block falls short of a beat, `--meter=strict` fills the gap with real, executed x86-64 instructions so the CPU literally runs on rhythm. Each stanza is voiced as 4-part Baroque counterpoint and embedded inside a `.canto.harmony` ELF section bound to the binary's `.text` SHA-256 (`CANTO-ELF-BIND v1` SMF meta-event, verifiable via `./canto-verify-elf.sh`), while Stage 5 hashes every P-IR stanza into an algebraic $D_{12}$ Tonnetz seal (`--verify-seal`, ~90–92% single-line tamper sensitivity compounding across chained lines).

It compiles real C (`220/220` `c-testsuite`, `doomgeneric`, Lua 5.4.7) with no silent `gcc` fallback.

## Quick Start

Requires SBCL (or ECL/CLISP), GCC (preprocessing/linking), and GNU `as` on Linux x86-64.

```bash
git clone --recurse-submodules https://github.com/leocura/canto.git
cd canto

./canto-cc-native.sh foo.c -o foo
./canto-verify-elf.sh foo                           # verify .text SHA-256 against .canto.harmony
objcopy --dump-section .canto.harmony=foo.mid foo

./verify-all.sh     # 5-stage verification + live x86-64 test suite
./bench.sh          # Stage 5 attestation, meter stats & runtime benchmarks
```

*(If you already cloned without `--recurse-submodules`, run `git submodule update --init` first.)*

- **`--meter=strict` (default):** Executes live `%r11d` padding instructions to hold strict 4/4 and 6/8 bars in both the binary and the embedded MIDI.
- **`--meter=soft`:** Keeps the same scheduling, rhyming, and tamper-evident harmonic seals, drops the `%r11d` padding, and emits honest odd-meter MIDI (`1/4`–`3/4`, `1/8`–`5/8`) matching only the real instructions executed.

---

## Deep Dive: Technical Architecture & Verification

### Technical Highlights

- **Adaptive multi-meter hardware prosody, Stichomythia & Ritornello:** Every basic block is dependency-DAG scheduled into the minimum-pad Stage-1-verified classical meter—**4/4 Iambic Dimeter** (`0 1 0 1`), **4/4 Choriambic** (`1 0 0 1`, load-first), or **6/8 Anapestic Gigue** (`0 0 1 0 0 1`, 48B ALU-dense couplets). **Stichomythia** pairs adjacent single-line basic blocks (loop headers + bodies, `then` + `else` branches) into shared `AA` rhyming couplets with strict-meter `cmp+jcc` right-alignment, while **Ritornello** deduplicates repeated return/epilogue tails across branches and `switch` arms into a shared refrain stanza pinned to the function's home end-rhyme—all verified against an embedded CMU Pronouncing Dictionary IPA kernel (`canto-stage1.lisp`). When the DAG cannot fill a beat, `--meter=strict` emits real, executed x86-64 instructions on `%r11d` (`xorl %r11d, %r11d` for `da`, `imull $1, %r11d, %r11d` for `DUM`)—**31.2%** of the instructions executing on your CPU in the C89 torture suite are literal poetic meter.
- **Tamper-evident $D_{12}$ Tonnetz, Baroque counterpoint, SIMD double stops, Ritornello tutti & multi-core polyphony:** Every stanza is hashed into a closed Neo-Riemannian walk (`P`, `L`, `R`, `H = LPL`) on the 24-triad $D_{12}$ Tonnetz and voiced in 4-part Fuxian Species II counterpoint with meter-driven Baroque instrumentation (**Harpsichord** for 4/4 Iambic, **Positiv Organ** for 4/4 Choriambic, **Baroque Lute** for 6/8 Anapestic Gigue), recurring **Ritornello tutti** refrain gestures in the function's home key, 2-wide SSE2 SIMD ops (`vload`/`vstore`/`vadd`/`vsub`/`vmul`/`vmov`) voiced as **Baroque double stops** on the lead voice, and `#pragma canto canon` / `#pragma canto fugue` / **Automatic DSWP & PS-DSWP** multi-core workers voiced as a staggered contrapuntal **Track 4 Solo Violin Answer** (strict canon at the 5th / fugal stretto resolving at the closing cadence), alongside octave-aware 5-limit Euler *Gradus Suavitatis* (`10.63`–`10.69` mean vs. `9.00` pure triad), Tymoczko parsimonious voice-leading (`2.94`–`3.05` semitones average $L_1$), Bjorklund Euclidean continuo rhythms ($E(k,8)$ in 4/4, $E(k,6)$ in 6/8), Clough–Douthett maximally even scales $\text{ME}(d,12)$, and an active Fuxian parallel 5th/8ve veto. Each line's 32-bit FNV-1a opcode/operand digest maps to 12 non-canceling 2-move words over `{P, L, R, H}` (11 distinct elements of $C_{12} \subset D_{12}$), yielding **probabilistic single-line tamper detection** (~8.3–9.7% single-line collision rate) that compounds across multi-line stanza chains (`dc != 0` on mismatch). By default (`--midi=current`), multi-TU stanzas are merged into a single Standard MIDI File and stamped into a `.canto.harmony` ELF section.
- **6-layer nanopass grammar isolation (`E0501 TowerLeakage`):** `canto-stage4.lisp` enforces strict `+`/`-` grammar deltas across layers (`MiniSurface` $\to$ `MiniX86`), blocking abolished forms like raw `goto` from leaking upward or being resurrected.
- **Full C89/C99/C11 compatibility:** Passes **220 / 220 (`100%`) `c-testsuite` (`single-exec`)** (C99 VLAs, C11 `_Generic`, GNU statement expressions, 80-bit x87 `long double`, full System V AMD64 ABI, `-fPIC -shared`), compiles all **81 translation units of [`doomgeneric`](https://github.com/ozkl/doomgeneric)** (playable DOOM on Linux X11), **Anarch** (320×200 software raycaster), and all **33 translation units of Lua 5.4.7** (full IEEE-754 SSE2 FPU, `libm`, closures, coroutines, `setjmp`/`longjmp`).

### Architecture

Pipeline per translation unit (`canto-cc-native.sh -c` or single-step compile+link):

```text
foo.c ──▶ gcc -E -std=gnu11 ──▶ Vacietis C89/C99/C11 parser ──▶ 6-Layer Nanopass Tower (L6..L1)
                                                                   ├── MiniCFG optimizer (fold, rotate, TCO, LICM, if-conv, Ritornello, copy-prop, coalesce, DCE)
                                                                   ├── DAG adaptive multi-meter scheduler, Stichomythia & auto-rhymer
                                                                   ├── Stage 1 scansion, 64B P-IR & IPA rhyme verifier
                                                                   ├── Stage 5 D_12 Tonnetz seal, Gradus & SMF MIDI emitter
                                                                   └── GPR + XMM regalloc, SIB addressing, peephole & PIE/PIC x86-64 emitter
                                                                       ──▶ GNU as ──▶ foo.o [──▶ gcc link + .canto.harmony]
```

| Component | File | Role |
| :--- | :--- | :--- |
| **Stage 1** | [`canto-stage1.lisp`](canto-stage1.lisp) | Scansion, fixed-width 64B P-IR byte-budget, and IPA end-rhyme verifier backed by an embedded ~90-word CMU Pronouncing Dictionary kernel (extensible via external JSON). |
| **Stage 4** | [`canto-stage4.lisp`](canto-stage4.lisp) | Nanopass tower engine (`define-canto-layer`, `+`/`-` grammar inheritance, `E0501 TowerLeakage` enforcement, `compile-tower`). |
| **Stage 5** | [`canto-stage5.lisp`](canto-stage5.lisp) | Acoustic attestation & Standard MIDI File (SMF) encoder: Neo-Riemannian $D_{12}$ Tonnetz walks (`P`, `L`, `R`, `H = LPL`), Tymoczko $L_1$ voice-leading distance, octave-aware 5-limit Euler *Gradus Suavitatis*, Bjorklund Euclidean rhythms $E(k,8)$, Clough–Douthett maximally even scales $\text{ME}(d,12)$, Ritornello tutti refrains, and Fuxian parallel 5th/8ve veto. |
| **Baroque Synth** | [`canto-synth.lisp`](canto-synth.lisp) | Zero-dependency pure ANSI CL SMF-to-stereo-16-bit-WAV renderer (Karplus–Strong harpsichord/lute, additive organ pipes, bowed strings/cello/violin) invoked via `--wav` / `CANTO_WAV=1` or standalone. |
| **Compiler & Backend** | [`canto-mini.lisp`](canto-mini.lisp) (`mini-*.lisp`) | 6-layer nanopass compiler (`MiniSurface` $\to$ `MiniTyped` $\to$ `MiniCFG` $\to$ `MiniScheduled` $\to$ `MiniPIR` $\to$ `MiniX86`), modularized into `mini-ast`, `mini-cfg-lower`, `mini-cfg-opt`, `mini-regalloc`, `mini-codegen-x86-64`, and `mini-driver`: `MiniCFG` optimizer (dominator GVN, dominator-based LICM, branchless if-conversion, Ritornello, small-function inlining), dependency-DAG prosodic scheduler, Stichomythia couplet packer, graph-coloring GPR + XMM allocators, SSE2 + x87 FPU, x86-64 peephole optimizer, and PIE/PIC x86-64 emitter. |
| **C Frontend** | [`canto-c-frontend.lisp`](canto-c-frontend.lisp) | Lowers Vacietis C89/C99/C11 ASTs (spiral-rule declarators, VLAs, anonymous structs/unions, bitfields, designated/brace-elided initializers, compound literals, `_Generic`, GNU `({ ... })`, `switch` with $O(\log N)$ binary-search dispatch & Duff's device, `va_list`, multi-TU `static`/`inline` linkage, explicit `#pragma canto canon/fugue` outlining, and **100% automatic DSWP / PS-DSWP** loop parallelization) into Layer 6 `MiniSurface`. |
| **C Parser** | [`vendor/vacietis/`](https://github.com/leocura/vacietis-continued) | Submodule of [`leocura/vacietis-continued`](https://github.com/leocura/vacietis-continued) (fork of [`vsedach/Vacietis`](https://github.com/vsedach/Vacietis), LLGPL) — dependency-free pure ANSI CL C89/C99/C11 reader. |
| **Driver & Core Cache** | [`canto-cc-native.sh`](canto-cc-native.sh) (`canto-run-lisp.sh`, `canto-build-core.lisp`) | Drop-in `CC` wrapper supporting `-c`, `-S`, `-E`, `-fPIC`/`-shared`, `-MD`/`-MMD`/`-MF`/`-MT`/`-MQ`/`-MP`, `--meter=strict\|soft`, `--midi=current\|all\|omit`, `--wav`, single-step compile+link (zero silent `gcc` fallback), auto-invalidating precompiled SBCL core cache, `.canto.pir` object embedding (zero `.o.pir`/`.o.mid` disk sidecars by default, stripped at link time), automatic on-demand linking of `runtime/canto_polyphony.c` (`-lpthread`), and `.canto.harmony` ELF section merging with `.text` SHA-256 SMF binding. |
| **ELF Verifier** | [`canto-verify-elf.sh`](canto-verify-elf.sh) | Verifies an ELF binary's `.text` bytes against the `CANTO-ELF-BIND v1` SHA-256 meta-event embedded in `.canto.harmony` (plus optional `--expected-sha256` external anchor and `--pir`/`--verify-seal` Stage 5 $D_{12}$ attestation). |
| **Polyphony Runtime** | [`runtime/canto_polyphony.c`](runtime/canto_polyphony.c) | Persistent POSIX `pthread` worker pool (`CANTO_VOICES=N`, default = online CPUs) with deterministic chunk partitioning (`__canto_canon_run`), task-parallel voice dispatch (`__canto_fugue_run`), batched ring-buffer DSWP / PS-DSWP pipeline (`__canto_dswp_push`, `__canto_dswp_run`), and deadlock-free nested fallback. |

### What Is Actually Happening in the Binary

No hand-waving—here is what `objdump -d` and `objcopy --dump-section .canto.harmony` show on CANTO-compiled code:

- **Executed iambic meter, heat-aware Stichomythia & Ritornello:** `schedule-fn-blocks-to-stanzas` performs dependency-DAG lookahead to pack instructions into classical meters (`da DUM da DUM`: unstressed ALU = `0`, stressed MEM/MUL/CALL/CTRL = `1`), while **heat-aware Stichomythia** packs up to 4 consecutive 1-line basic blocks of matching CFG loop depth (loop headers + bodies, `then` + `else` branches) into shared `AABB` rhyming quatrains (falling back to `AA` couplets when 6-op lines would exceed the 16-op/64B stanza cap) with per-line jump labels—never fusing cold straight-line blocks into hot loop stanzas, eliminating ghost second lines, and right-aligning single-use `cmp+br` pairs so x86-64 `cmp+jcc` macro-fusion fires even in `--meter=strict`. **Ritornello** (`apply-ritornello-cfg`) merges duplicate return/epilogue tails across branches and `switch` arms into shared refrain blocks pinned to the function's home rhyme. When the dependency graph cannot fill a beat, `--meter=strict` emits real executed scratch instructions on `%r11d`—`xorl %r11d, %r11d` (`da`) and `imull $1, %r11d, %r11d` (`DUM`).
- **Ciclo Cantabile (Phases A–C — `@meta` P-IR & CFG-guided musical form):** `MiniScheduled` emits a structured `; @meta fn=<name> depth=<d> role=<entry|loop|body|epilogue|ritornello> calls=<n> [poly=<canon|fugue|dswp-prod|ps-dswp-cons|dswp-2stage-cons>]` metadata comment per stanza in P-IR. Stage 5 reads `@meta` without altering $D_{12}$ hashing to drive musical form directly from CFG structure: **Phase A** differentiates DSWP/PS-DSWP producer vs. consumer Track-4 counterpoint; **Phase B** maps loop depth to ostinato/rhythmic diminution, call-graph fan-out (`calls`) to chamber/concertino/tutti orchestration, and loop exits (`depth >= 1 -> 0`) to half-cadences on the dominant; **Phase C** enforces loop-depth heat boundaries during Stichomythia packing so hot loops keep clean rhythmic and `.p2align 6` cache-line boundaries.
- **Rhyming, $D_{12}$ P-IR sealing & ELF `.text` binding:** Every stanza is packed into 2-line (couplet) or 4-line (quatrain) P-IR blocks using first-class P-IR opcodes (`neg`/`fneg`/`not`/`bswap`, `cast`/`fcvt`, `memcpy`/`memzero`, `f80*`, and full branch-target/return-operand tokens), checked for AABB/AA end-rhymes by Stage 1 (`verify-pir`), and hashed into unforced $D_{12}$ Tonnetz seals by Stage 5 (`build-stanza-chords`) on every compilation. Because `line-to-plr-word` hashes each line onto 12 non-canceling 2-move words generating 11 distinct elements of $C_{12} \subset D_{12}$, single-line P-IR edits carry a ~8.3–9.7% algebraic collision rate while multi-line edits compound across the stanza chain when re-verified with `--verify-seal`. When embedding `.canto.harmony` (`readonly,noload`), `canto-cc-native.sh` stamps a non-musical Track 0 `FF 01` text meta-event (`CANTO-ELF-BIND v1 .text-sha256=<hex> .text-bytes=<N>`) into the SMF file so `canto-verify-elf.sh` detects `.text` patching (and can additionally verify against an external `--expected-sha256` anchor and `--pir` / `--verify-seal`).
- **Meter modes (`--meter=strict|soft`) & honest MIDI:** `--meter=strict` (default) emits live executed `%r11d` iambic padding ops and realizes Stage 5 MIDI in strict 4/4 & 6/8 bars. `--meter=soft` (`CANTO_METER=soft` or `--meter=soft`) preserves DAG scheduling, Stage 1 rhyme/scansion verification, Stage 5 $D_{12}$ sealing, and single-use `cmp+jcc` macro-fusion while eliding `%r11d` padding instructions—and emits **honest spliced/odd-meter Stage 5 MIDI** (`1/4`, `2/4`, `3/4`, `1/8`–`5/8`, skipping empty padded bars) reflecting only the non-pad operations actually executed.
- **MIDI output levels (`--midi=current|all|omit`):** `current` (**default**) emits the MIDI matching the active `--meter` (`<out>.mid` + `.canto.harmony`); `all` emits **both** strict and honest proofs (`<out>.strict.mid` + `<out>.honest.mid`, plus `.canto.harmony.strict` and `.canto.harmony.honest`); `omit` disables MIDI file output and `.canto.harmony` embedding.
- **Optimization, Branchless If-Conversion, SIMD Chords, Multi-Core Polyphony & Automatic DSWP / PS-DSWP:** `MiniCFG` runs self-tail-call optimization (`apply-self-tco`), unreachable block elimination, address-taken analysis, constant folding, algebraic identities, power-of-two multiply strength reduction (`* 8` $\to$ `shl 3`), bitwise rotate idiom recognition (`(x << k) | (x >> (W - k))` $\to$ `roll`/`rolq`), copy propagation, 2-pass dead-temp elimination, single-use temp-to-register destination coalescing, dominator-tree GVN (`dominator-gvn-cfg`), dominator-based natural inner-loop invariant code motion (`apply-inner-licm`), small-function inlining (`inline-small-fns-cfg`), **intra-core 2-wide SSE2 SIMD Chord vectorization** (`apply-chord-vectorization`, triggered automatically on provably disjoint unit-stride `double` inner loops or explicitly via `#pragma canto chord`, with overflow-safe scalar epilogues), **branchless CFG if-conversion** (`apply-if-conversion-cfg`, lowering pure non-trapping integer/pointer diamond & half-diamond branches into `:select` $\to$ `testq` + `cmovneq`), and **Ritornello** refrain tail-merging. For **multi-core polyphony**, `canto-c-frontend.lisp` outlines explicit `#pragma canto canon` loops (data-parallel loop chunking, with explicit stderr fallback diagnostics when preconditions fail) and `#pragma canto fugue` / `#pragma canto voice` blocks (task-parallel independent voices), and also runs **100% automatic DSWP / PS-DSWP** (`outline-auto-dswp`, zero pragmas; disable via `CANTO_AUTO_DSWP=0`): it builds a field-sensitive, `union`-safe PDG, partitions the Producer spine via Tarjan SCC, and automatically promotes pointer-chasing / `while (...)` + `break` loops to parallel-stage PS-DSWP (with thread-local associative reductions) or 2-stage FIFO DSWP over a batched ring buffer (`__canto_dswp_run`), attested as Track 4 `:fugue` counterpoint in Stage 5. GCC/Clang ignore `#pragma canto ...` so source remains 100% standard C. `MiniX86` uses graph-coloring GPR (`%rbx`, `%r12`–`%r15`, `%r8`–`%r10`, `%rsi`, `%rdi`, respecting `%r11d` for `--meter=strict` padding) and XMM (`%xmm8`–`%xmm15`) register allocators, direct-to-GPR ALU/shift/mul/LEA lowering, direct SIB addressing (`(%base,%idx,scale)`), 2-address/immediate x86-64 instruction selection, and `peephole-optimize-x86-64`.
- **IEEE-754 SSE2 + 80-bit x87 FPU & SysV AMD64 ABI:** Full scalar `float`/`double` (`:f32`/`:f64`) SSE2 codegen, 80-bit x87 `long double` (`:f80`, 16B/16B-aligned `fldt`/`fstpt`), C99 VLAs (`__builtin_alloca` / stack-frame dynamic allocation), 6 GP + 8 XMM register passing, stack spill, variadic `float -> double` promotion (`%al = n_xmm`), 176-byte `va_list` FP save area, SysV struct-by-value pass/return (`INTEGER`/`SSE`/`MEMORY` + hidden `sret` for `> 16B`), struct `va_arg`, and `@GOTPCREL`/`@PLT` shared libraries.
- **Explicit scope & diagnostics:** Preprocessing uses `gcc -E`, assembly uses GNU `as`, and linking uses `gcc`. Unsupported constructs (`_Static_assert(0)`, GNU inline `__asm__`, unknown `__builtin_*`) fail loudly at compile time rather than silently miscompiling or falling back to `gcc`. Computed-goto (`&&label`), `__int128`, `_Complex`, and `_Atomic` are outside the current subset (e.g., Lua 5.4.7 builds cleanly with standard `-DLUA_USE_JUMPTABLE=0`).

### Microarchitecture Notes: OoO vs. In-Order & Cache-Line Scaling

- **Why `--meter=soft` and `cmp + br` fusion matter on OoO cores:** On modern out-of-order x86-64 cores (Zen, Golden Cove, etc.), hardware register renaming hides independent `%r11d` padding on straight-line ALU code, so `--meter=strict` pays its tax in decode width, ROB/uop-cache capacity, and I-cache footprint. Eliding `%r11d` padding and fusing `cmp + jcc` reclaims those front-end resources directly.
- **In-order & VLIW trade-offs:**
  - On **interlocked in-order CPUs** (e.g., ARM Cortex-A53/A55, RISC-V C906/SiFive U74), `--meter=soft` keeps DAG interleaving (`ALU` / `MEM`) intact to hide load-use latency without wasting issue slots on dead work.
  - On **exposed-pipeline / VLIW / DSP targets** (e.g., Hexagon, TI C6x, MIPS-I delay slots) where NOPs are architecturally required for hazard resolution or bundle alignment, `--meter=strict` maps directly to explicit delay-slot / VLIW-bundle filling rather than ornamental padding.
- **Scaling poetic form to L1i cache-line size & poetic hierarchy alignment:** Stage 1 verifies P-IR stanzas against a 64-byte fixed-width model (`:fixed32`, 16 ops $\times$ 4B = one 4-line iambic dimeter quatrain). On x86-64, CANTO aligns **Canto/movement entries**—function entries and loop-entry stanzas—to `.p2align 6` (64B), while packing consecutive short basic blocks into 4-line Stichomythia `AABB` quatrains without inserting redundant `.p2align 6` NOP padding after prologues or between straight-line fallthrough stanzas. On a true fixed-width 32-bit ISA, the natural poetic form scales with L1i line size:
  - **32B L1i** (embedded MCUs): 8 ops = 1 couplet (2 lines of dimeter).
  - **64B L1i** (x86-64, Cortex-A, standard RISC-V): 16 ops = 1 quatrain (4 lines of dimeter).
  - **128B L1i** (Apple Silicon M-series): 32 ops = 1 octave or 4 lines of iambic tetrameter.

## Measured Benchmarks & Acoustic Attestation

Measured on **Linux x86-64 (AMD Ryzen 5 3600 6-Core, GCC 16.2.0, SBCL 2.4.5)** via [`./bench.sh`](bench.sh):

### Stage 5 v4 Acoustic Attestation

| Suite | Stanzas | Meter & Timbre Profile (4/4 Iambic · 4/4 Choriambic · 6/8 Gigue) | Mean / Peak Gradus (Triad = 9.00) | Avg VL $L_1$ | Status |
| :--- | ---: | :--- | :---: | ---: | :---: |
| **5-Workload Bench Suite** | 68 | `22` Harpsichord · `24` Positiv Organ · `22` Baroque Lute | `10.65` / `19` | `3.06` st | `Q.E.D.` |
| **C89 Torture Suite** | 51 | `21` Harpsichord · `12` Positiv Organ · `18` Baroque Lute | `10.72` / `19` | `3.01` st | `Q.E.D.` |

All stanzas close their $D_{12}$ Tonnetz walk (`dc = 0`). Because `line-to-plr-word` maps each line's FNV-1a token digest onto 12 non-canceling 2-move words (11 distinct elements of $C_{12} \subset D_{12}$), single-line edits have a ~8.3–9.7% collision probability, while multi-line tampering compounds across the chained stanza walk (`dc != 0` on mismatch). In `--meter=soft` honest mode, Stage 5 elides the exact `%pad` instructions (`349` pads on the 5-workload suite; `260` pads on the C89 torture suite) and emits dynamic spliced odd-meter time signatures (`1/4`–`4/4`, `1/8`–`6/8`) while keeping identical $D_{12}$ seals.

### C89 Torture Suite — Meter & Codegen (51 verified stanzas)

| Mode | `.text` Size | Emitted Insns | `%r11d` Pad Ops | Fused `cmp+jcc` | `setcc` Materializations | Callee-Saved GPR Refs |
| :--- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--meter=strict` (default) | 3,626 B | 826 | 260 (31.5%) | 24 | 21 | 60 |
| `--meter=soft` | **2,955 B** (-18.5%) | **568** (-31.2%) | **0** (0.0%) | **24** | **21** | 60 |

### Multi-Workload Runtime Benchmarks (best / median of 5 runs)

All 4 builds produce bit-for-bit identical checksums (`0x22dd874f`, `0x435378f2`, `0x0011f77e`, `0x0bdd8000`, `0xfee895eb`):

| Workload (Regime) | CANTO `--meter=strict` | CANTO `--meter=soft` | `gcc -O0` | `gcc -O2` | `soft` vs `gcc -O0` |
| :--- | ---: | ---: | ---: | ---: | ---: |
| **ChaCha20 QR 20M** (ALU / Bitwise) | **0.0659s** / 0.0664s | **0.0600s** / 0.0606s | 0.3007s / 0.3028s | 0.0603s / 0.0606s | **5.01×** |
| **DGEMM 192×192** (SSE2 Chords) | **0.0049s** / 0.0049s | **0.0016s** / 0.0016s | 0.0205s / 0.0206s | 0.0017s / 0.0018s | **12.81×** |
| **Branch Sum 50M** (Control Flow / `cmov`) | **0.1015s** / 0.1031s | **0.0668s** / 0.0672s | 0.2919s / 0.2931s | 0.0660s / 0.0661s | **4.37×** |
| **Sieve 1M × 15** (Memory / Byte Array) | **0.0225s** / 0.0226s | **0.0189s** / 0.0192s | 0.0868s / 0.1053s | 0.0132s / 0.0133s | **4.59×** |
| **Quicksort 200K** (Recursive Calls) | **0.0152s** / 0.0155s | **0.0142s** / 0.0142s | 0.0230s / 0.0234s | 0.0134s / 0.0136s | **1.62×** |
| **Geometric Mean vs `gcc -O0`** | **3.17×** | **4.61×** (`93.0%` of `-O2`) | 1.00× | 4.96× | **4.61×** |

`.text` size across all 5 kernels: `CANTO strict = 4,108 B`, `CANTO soft = 2,993 B` (`1.15×` of `gcc -O2`), `gcc -O0 = 2,088 B`, `gcc -O2 = 2,610 B`. Remaining gap to `gcc -O2` on Sieve is byte-array unrolling/scheduling (`CANTO` emits portable 128-bit SSE2 `movupd`/`mulpd`/`addpd` on DGEMM).

### Real-World Benchmark: Anarch 320×200 Software Raycaster (300 frames)

| Build | Time (300 frames) | FPS | vs `gcc -O0` | `.text` Size |
| :--- | ---: | ---: | ---: | ---: |
| CANTO `--meter=strict` | `0.4428s` | **677.5 FPS** | **1.16×** | `188,170 B` |
| CANTO `--meter=soft` | **`0.3443s`** | **871.3 FPS** | **1.49×** | `162,422 B` |

### Automatic DSWP / PS-DSWP Scaling (40,000-Node Linked List, Zero Pragmas)

Pointer-chasing `while (p != NULL)` with `break`, `p->out = x`, and associative `total += ...` reduction compiled with **zero `#pragma` annotations** (bit-for-bit identical output across all configurations):

| Configuration | Voices | Time | Scaling vs Own 1V | vs `gcc -O2` |
| :--- | :---: | ---: | ---: | ---: |
| `gcc -O2` | 1 | `14.45 ms` | — | 1.00× |
| CANTO `--meter=soft` | 1V | `15.19 ms` | 1.00× | 0.95× |
| CANTO `--meter=soft` | 6V | **`3.46 ms`** | **4.39×** | **4.18×** |
| CANTO `--meter=strict` | 6V | **`3.35 ms`** | **4.62×** | **4.31×** |

### Multi-Core Polyphony Scaling (`#pragma canto canon` + `#pragma canto chord`, 384×384 DGEMM)

Measured on the same 6-core Ryzen 5 3600 (best / median of 5 warm runs; bit-for-bit identical checksum `0x8fea9339` across all 6 runs; single-thread and 6-thread baselines kept separate):

| Configuration | Threads | Best / Median | Scaling vs Own 1T | Notes |
| :--- | :---: | ---: | ---: | :--- |
| CANTO `--meter=strict` | 1T | `0.0573s` / `0.0574s` | 1.00× | Live `%r11d` meter + SSE2 Chords |
| CANTO `--meter=strict` | 6T | **`0.0106s`** / `0.0143s` | **5.41×** | Beats 1T `gcc -O2` while executing live poetic padding |
| CANTO `--meter=soft` | 1T | `0.0307s` / `0.0309s` | 1.00× | Honest soft meter + SSE2 Chords |
| CANTO `--meter=soft` | 6T | **`0.0052s`** / `0.0057s` | **5.90×** | **98.4%** 6-core efficiency; within `1.49×` of 6T `gcc -O2 -fopenmp` |
| `gcc -O2` | 1T | `0.0197s` / `0.0197s` | — | Single-thread GCC reference |
| `gcc -O2 -fopenmp` | 6T | `0.0035s` / `0.0039s` | 5.63× | Multi-thread GCC OpenMP reference |

## Verification & Individual Suites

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
make -f Makefile.xlib CC=/path/to/canto/canto-cc-native.sh
./doomgeneric -iwad /path/to/doom1.wad
```

Provide your own shareware or registered `doom1.wad` (not included in this repository). By default (`CANTO_MIDI=current`), CANTO writes `doomgeneric.mid` and embeds the merged musical proof inside the DOOM binary (`objcopy --dump-section .canto.harmony=doom.mid doomgeneric`); pass `CANTO_MIDI=all` for both strict and honest proofs, or `CANTO_MIDI=omit` to skip MIDI generation.

### Lua 5.4.7 (33 TUs)

```bash
make -C lua-5.4.7/src posix CC=/path/to/canto/canto-cc-native.sh MYCFLAGS="-DLUA_USE_JUMPTABLE=0"
```

### Driver Toggles (`canto-cc-native.sh`)

- `CANTO_METER=strict|soft` (or `--meter=strict|soft`; default `strict`) — toggle live `%r11d` iambic padding while preserving verified P-IR, $D_{12}$ sealing, and `cmp+jcc` fusion.
- `CANTO_MIDI=current|all|omit` (or `--midi=current|all|omit`; default `current`) — control Stage 5 MIDI output & `.canto.harmony` embedding: `current` matches active `--meter` (`strict` 4/4 & 6/8 or `soft` honest spliced/odd-meter), `all` emits both `.strict.mid` and `.honest.mid`, and `omit` skips MIDI output (`CANTO_EMBED_MIDI=0|1` remains supported as a legacy alias when `CANTO_MIDI` is unset).
- `CANTO_WAV=1` (or `--wav`; default `0`) — also synthesize stereo 16-bit Baroque WAV audio alongside emitted MIDI via `canto-synth.lisp`.
- `CANTO_ALLOW_C_GOTO=1` (default `1` for legacy C89 codebases like Doom; set `0` for strict `E0501 TowerLeakage`).
- `CANTO_AUTO_DSWP=1|0` (default `1`) — enable or disable 100% automatic DSWP / PS-DSWP loop parallelization (`0` forces sequential lowering unless explicit `#pragma canto canon/fugue` pragmas are present).
- `CANTO_VOICES=N` (runtime env var; default = online CPUs, max `64`) — control the persistent `pthread` worker pool size for binaries compiled with `#pragma canto canon`, `#pragma canto fugue`, or automatic DSWP / PS-DSWP.
- `CANTO_KEEP_TEMPS=1` — preserve `.i`, `.s`, `.o.pir`, and `.o.mid` sidecars alongside each `.o` (by default `0`, `-c` embeds P-IR inside a `readonly,noload` `.canto.pir` ELF section on `.o` and strips it from the final linked binary after merging `.canto.harmony`).
- `CANTO_NO_CACHE=1` / `CANTO_CACHE_DIR=<dir>` — disable or relocate the auto-invalidating precompiled SBCL core (`${XDG_CACHE_HOME:-$HOME/.cache}/canto/canto-core.sbcl`, rebuilt automatically whenever any `.lisp` source changes; ECL and CLISP run scripts directly).

## License

MIT — see [`LICENSE`](LICENSE).

The C parser at `vendor/vacietis/` is a submodule of [`leocura/vacietis-continued`](https://github.com/leocura/vacietis-continued) (LLGPL, [`vendor/vacietis/LICENSE`](vendor/vacietis/LICENSE)) — huge thanks to Vladimir Sedach and the original [Vacietis](https://github.com/vsedach/Vacietis) contributors.
