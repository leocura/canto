# CANTO

**CANTO** (*CANTO Ain't No Toy Organon*) is a native **C89 / C99 / C11-to-x86-64 compiler** written in ~12K lines of pure ANSI Common Lisp with **zero external Lisp dependencies**.

It compiles real C codebases through a 6-layer nanopass tower into metered, end-rhyming Prosodic IR (P-IR), optimizes the CFG and allocates hot locals into System V callee-saved GPRs, emits PIE/PIC-safe x86-64 assembly that executes live iambic padding instructions in hardware, and seals every stanza on a Neo-Riemannian $D_{12}$ Tonnetz with tamper-evident polyphonic MIDI attestation.

### Proven on Real C, Not Toy Snippets

- **220 / 220 (`100%`) `c-testsuite` (`single-exec`)** — passes every single-file execution test, including C11 `_Generic`, GNU statement expressions (`({ ... })`), `[lo ... hi]` range designators, spiral-rule C99 declarators, brace-elided aggregate initializers, empty structs, wide string literals, and 80-bit x87 `long double`.
- **DOOM live on Linux x86-64** — compiles all **81 translation units** of [`doomgeneric`](https://github.com/ozkl/doomgeneric) (including `doomgeneric_xlib.c`) directly to playable native x86-64.
- **Lua 5.4.7 live on Linux x86-64** — compiles all **33 translation units** (`-DLUA_USE_POSIX -DLUA_USE_JUMPTABLE=0`), running full IEEE-754 SSE2 floating-point, `libm`, closures, coroutines, `setjmp`/`longjmp`, and binary `string.pack`/`unpack`.
- **Faster than `gcc -O0` on hot loops** — in `--meter=soft` mode, CANTO's `MiniCFG` optimizer + callee-saved GPR register allocator (`%rbx`, `%r12`–`%r15`) runs **2.41× faster than `gcc -O0`** (and within **2.07× of `gcc -O2`**) on 20M RFC 8439 ChaCha20 quarter-rounds, and **1.26× faster than `gcc -O0`** on 50M branch-heavy iterations.
- **Full System V AMD64 ABI & `-fPIC -shared`** — 6 GP + 8 XMM register passing, stack spill, variadic `float -> double` promotion (`%al = n_xmm`), 176-byte `va_list` FP save area, struct-by-value pass/return (`INTEGER`/`SSE`/`MEMORY` eightbyte classification + hidden `sret` for `> 16B`), struct `va_arg`, 16-byte stack alignment for 80-bit x87 `long double`, and `@GOTPCREL`/`@PLT` shared library generation.

## Architecture

Pipeline per translation unit (`canto-cc-native.sh -c` or single-step compile+link):

```text
foo.c ──▶ gcc -E -std=gnu11 ──▶ Vacietis C89/C99/C11 parser ──▶ 6-Layer Nanopass Tower (L6..L1)
                                                                   ├── MiniCFG optimizer (fold, strength-red, copy-prop, DCE)
                                                                   ├── DAG iambic scheduler (0 1 0 1)
                                                                   ├── Stage 1 scansion & IPA rhyme verifier
                                                                   ├── Stage 5 D_12 Tonnetz seal & MIDI emitter
                                                                   └── Callee-saved GPR regalloc + PIE/PIC x86-64 emitter
                                                                       ──▶ GNU as ──▶ foo.o [──▶ gcc link]
```

| Component | File | Role |
| :--- | :--- | :--- |
| **Driver** | [`canto-cc-native.sh`](canto-cc-native.sh) | Drop-in `CC` wrapper supporting `-c`, `-S`, `-E`, `-fPIC`/`-shared`, `-MD`/`-MMD`/`-MF`/`-MT`/`-MQ`/`-MP`, `--meter=strict\|soft`, single-step compile+link (zero silent `gcc` fallback), and `.canto.harmony` ELF section merging. |
| **C Frontend** | [`canto-c-frontend.lisp`](canto-c-frontend.lisp) | Lowers Vacietis C89/C99/C11 ASTs (nested declarators, anonymous structs/unions, bitfields, designated/brace-elided initializers, compound literals, `_Generic`, GNU `({ ... })`, `switch` with $O(\log N)$ binary-search dispatch & Duff's device, `va_list`, multi-TU `static`/`inline` linkage) into Layer 6 `MiniSurface`. |
| **C Parser** | [`vendor/vacietis/`](vendor/vacietis/) | Vendored, dependency-free LLGPL Vacietis C reader, extended for LP64 SysV ABI types, spiral-rule declarators, `_Generic`, GNU extensions, `long double`, and C23 `true`/`false`/`nullptr`. |
| **Compiler & Backend** | [`canto-mini.lisp`](canto-mini.lisp) | 6-layer nanopass compiler (`MiniSurface` $\to$ `MiniTyped` $\to$ `MiniCFG` $\to$ `MiniScheduled` $\to$ `MiniPIR` $\to$ `MiniX86`): `MiniCFG` optimizer, dependency-DAG prosodic scheduler, auto-rhyming stanza packer, callee-saved GPR allocator (`%rbx`, `%r12`–`%r15`), SSE2 + x87 FPU, and PIE/PIC x86-64 emitter. |
| **Stage 1** | [`canto-stage1.lisp`](canto-stage1.lisp) | Scansion, fixed-width 64B P-IR byte-budget, and IPA end-rhyme verifier backed by an embedded ~90-word CMU Pronouncing Dictionary kernel (extensible via external JSON). |
| **Stage 4** | [`canto-stage4.lisp`](canto-stage4.lisp) | Nanopass tower engine (`define-canto-layer`, `+`/`-` grammar inheritance, `E0501 TowerLeakage` enforcement, `compile-tower`). |
| **Stage 5** | [`canto-stage5.lisp`](canto-stage5.lisp) | Acoustic attestation & Standard MIDI File (SMF) encoder: Neo-Riemannian $D_{12}$ Tonnetz walks (`P`, `L`, `R`, `H = LPL`), Tymoczko $L_1$ voice-leading distance, octave-aware 5-limit Euler *Gradus Suavitatis*, Bjorklund Euclidean rhythms $E(k,8)$, Clough–Douthett maximally even scales $\text{ME}(d,12)$, and Fuxian parallel 5th/8ve veto. |

## What Is Actually Happening in the Binary

No hand-waving—here is what `objdump -d` shows on CANTO-compiled code:

- **Executed iambic meter:** `schedule-block-to-stanzas` performs real dependency-DAG lookahead to pack instructions into iambic dimeter (`da DUM da DUM`: unstressed ALU = `0`, stressed MEM/MUL/CALL/CTRL = `1`). When the dependency graph cannot fill a beat, `--meter=strict` emits real executed scratch instructions on `%r11d`—`xorl %r11d, %r11d` (`da`) and `imull $1, %r11d, %r11d` (`DUM`). Roughly a third (`33.8%`) of emitted instructions in `--meter=strict` are executed poetic padding.
- **Rhyming & $D_{12}$ sealing:** Every stanza is packed into 2-line (couplet) or 4-line (quatrain) P-IR blocks with AABB/AA end-rhyme tags checked by Stage 1 (`verify-pir`) and hashed into unforced $D_{12}$ Tonnetz seals by Stage 5 (`build-stanza-chords`) on every compilation. Modifying a single constant breaks the $D_{12}$ closure (`dc != 0`). In `.s`, rhyme words appear as `# rhyme: <word>` annotations.
- **Optimization & register allocation:** `optimize-cfg-blocks` runs unreachable block elimination, address-taken analysis, constant folding, algebraic identities, power-of-two multiply strength reduction (`* 8` $\to$ `shl 3`), copy propagation, and 2-pass dead-temp elimination. `allocate-callee-saved-gprs` promotes up to 5 hot non-address-taken locals per function into `%rbx` and `%r12`–`%r15` (with remaining locals/spills in `-N(%rbp)` stack slots), while single-use `cmp+br` pairs macro-fuse into `cmp` + `jcc`.
- **IEEE-754 SSE2 + 80-bit x87 FPU:** Full scalar `float`/`double` (`:f32`/`:f64`) SSE2 codegen (NaN-safe `ucomiss`/`ucomisd`, signed/unsigned 32/64-bit casts including `u64 <-> f32/f64`), plus 80-bit x87 `long double` (`:f80`, 16B/16B-aligned `fldt`/`fstpt`, SysV 16-byte stack argument & `va_arg` overflow alignment).
- **Meter modes (`--meter=strict|soft`):** `--meter=strict` (default) emits live executed `%r11d` iambic padding ops; `--meter=soft` (`CANTO_METER=soft` or `--meter=soft`) preserves DAG scheduling, Stage 1 rhyme/scansion verification, Stage 5 $D_{12}$ sealing, and `cmp+jcc` macro-fusion while eliding `%r11d` padding instructions.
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

## Measured Benchmarks

Measured on **Linux x86-64 (AMD Ryzen 5 3600 6-Core, GCC 16.2.0, SBCL 2.4.5)** via [`./bench.sh`](bench.sh):

### C89 Torture Suite (117 verified stanzas)

| Mode | `.text` Size | Emitted Insns | `%r11d` Pad Ops | Fused `cmp+jcc` | `setcc` Materializations | Callee-Saved GPR Refs |
| :--- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--meter=strict` (default) | 12,993 B | 2,048 | 693 (33.8%) | 7 | 43 | 315 |
| `--meter=soft` | **10,537 B** (-18.9%) | **1,238** (-39.6%) | **0** (0.0%) | **32** | **18** | 313 |

### Runtime Microbenchmarks (best / median of 5 runs, identical checksums across all builds)

| Compiler / Mode | 50M `branch_sum` (Branch-Heavy) | 20M Inline ChaCha20 QR | `.text` (Both Kernels) |
| :--- | ---: | ---: | ---: |
| CANTO `--meter=strict` | 0.4359s / 0.4371s | 0.3497s / 0.3501s | 1,709 B |
| CANTO `--meter=soft` | **0.2287s** / 0.2457s (**1.91×** vs strict, **1.26×** vs `gcc -O0`) | **0.1235s** / 0.1238s (**2.83×** vs strict, **2.41×** vs `gcc -O0`) | 1,502 B (-12.1%) |
| `gcc -O0` | 0.2879s / 0.2896s | 0.2975s / 0.2982s | 306 B |
| `gcc -O2` | 0.0656s / 0.0659s | 0.0597s / 0.0600s | 245 B |

### Stage 5 v4 Acoustic Attestation (117-stanza C89 Torture Suite)
- **Mean vertical Euler *Gradus Suavitatis* (4-voice JI):** `10.36` (peak `15`; pure triad = `9.00`).
- **Average parsimonious string voice-leading distance ($L_1$):** `2.83` semitones; **ornament density:** `1.4%`.
- **Attestation status:** `Q.E.D. (VERIFIED)` (`dc = 0` across all 117 stanzas).

## Verification & Benchmarks

Requires SBCL (or ECL/CLISP), GCC, and GNU `as` on Linux x86-64:

```bash
./verify-all.sh     # Full 5-stage verification + live x86-64 C89/FPU/C99/C11/-fPIC proofs
./bench.sh          # Reproduce static, runtime, and Stage 5 benchmarks
```

Individual suites:

```bash
sbcl --script canto-stage1.lisp                 # Stage 1 scansion & rhyme verifier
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

Provide your own shareware or registered `doom1.wad` (not included in this repository).

### Lua 5.4.7 (33 TUs)

```bash
make -C lua-5.4.7/src posix CC=/path/to/canto/canto-cc-native.sh MYCFLAGS="-DLUA_USE_JUMPTABLE=0"
```

### Driver Toggles (`canto-cc-native.sh`)

- `CANTO_METER=strict|soft` (or `--meter=strict|soft`; default `strict`) — toggle live `%r11d` iambic padding while preserving verified P-IR, $D_{12}$ sealing, and `cmp+jcc` fusion.
- `CANTO_ALLOW_C_GOTO=1` (default `1` for legacy C89 codebases like Doom; set `0` for strict `E0501 TowerLeakage`).
- `CANTO_KEEP_TEMPS=1` — preserve `.i`, `.s`, and `.pir` alongside each `.o`.
- `CANTO_EMBED_MIDI=1` — emit Stage 5 `.mid` and embed merged `.canto.harmony` SMF section into the final ELF via `objcopy`.

## License

MIT — see [`LICENSE`](LICENSE). Vendored Vacietis C parser in [`vendor/vacietis/`](vendor/vacietis/) is licensed under the LLGPL ([`vendor/vacietis/LICENSE`](vendor/vacietis/LICENSE)).
