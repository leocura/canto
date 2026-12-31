# CANTO

**CANTO** (*CANTO Ain't No Toy Organon*) is a native C89/C99-to-x86-64 compiler written in pure ANSI Common Lisp with zero external Lisp dependencies. It compiles C translation units through a 6-layer nanopass tower into metered, rhyming Prosodic IR (P-IR), emits PIE-safe System V AMD64 assembly that executes live iambic padding instructions in hardware, and seals every stanza on a Neo-Riemannian $D_{12}$ Tonnetz with polyphonic MIDI attestation.

It compiles all 81 translation units of [`doomgeneric`](https://github.com/ozkl/doomgeneric) (including `doomgeneric_xlib.c`, running DOOM live on Linux) and all 33 translation units of **Lua 5.4.7** (running full IEEE-754 floating-point, `libm`, closures, coroutines, `setjmp`/`longjmp`, and binary `string.pack`/`unpack` live on Linux).

## Architecture

Pipeline per translation unit (`canto-cc-native.sh -c`):

```text
foo.c ──▶ gcc -E -P ──▶ Vacietis C89/C99 parser ──▶ 6-Layer Nanopass Tower (L6..L1)
                                                       ├── DAG iambic scheduler (0 1 0 1)
                                                       ├── Stage 1 scansion & IPA rhyme verifier
                                                       ├── Stage 5 D_12 Tonnetz seal & MIDI emitter
                                                       └── PIE-safe SysV AMD64 x86-64 emitter
                                                           ──▶ GNU as ──▶ foo.o
```

| Component | File | Role |
| :--- | :--- | :--- |
| **Driver** | [`canto-cc-native.sh`](canto-cc-native.sh) | Drop-in `CC` wrapper. Preprocesses via `gcc -E -P`, invokes the Common Lisp compiler, assembles via GNU `as`, and delegates final linking to `gcc`. |
| **C Frontend** | [`canto-c-frontend.lisp`](canto-c-frontend.lisp) | Lowers Vacietis C89/C99 ASTs (structs, unions, packed layouts, enums, function pointers, `va_list`, `switch`, multi-TU `static` linkage) into Layer 6 `MiniSurface`. |
| **C Parser** | [`vendor/vacietis/`](vendor/vacietis/) | Vendored, dependency-free LLGPL Vacietis C reader, extended for SysV AMD64 C-ABI types, `union`, function pointers, and C23 `true`/`false`/`nullptr`. |
| **Compiler & Backend** | [`canto-mini.lisp`](canto-mini.lisp) | 6-layer nanopass compiler (`MiniSurface` $\to$ `MiniTyped` $\to$ `MiniCFG` $\to$ `MiniScheduled` $\to$ `MiniPIR` $\to$ `MiniX86`): dependency-DAG prosodic scheduler, auto-rhyming stanza packer, and PIE-safe x86-64 emitter. |
| **Stage 1** | [`canto-stage1.lisp`](canto-stage1.lisp) | Scansion, fixed-width P-IR byte-budget, and IPA end-rhyme verifier backed by an embedded ~90-word CMU Pronouncing Dictionary kernel (extensible via external JSON). |
| **Stage 4** | [`canto-stage4.lisp`](canto-stage4.lisp) | Nanopass tower engine (`define-canto-layer`, `+`/`-` grammar inheritance, `E0501 TowerLeakage` enforcement, `compile-tower`). |
| **Stage 5** | [`canto-stage5.lisp`](canto-stage5.lisp) | Acoustic attestation & Standard MIDI File (SMF) encoder: Neo-Riemannian $D_{12}$ Tonnetz walks (`P`, `L`, `R`, `H = LPL`), Tymoczko $L_1$ voice-leading distance, octave-aware 5-limit Euler *Gradus Suavitatis*, Bjorklund Euclidean rhythms $E(k,8)$, Clough–Douthett maximally even scales $\text{ME}(d,12)$, and Fuxian parallel 5th/8ve veto. |

## What Is Actually Happening in the Binary

No hand-waving—here is what `objdump -d` shows on CANTO-compiled code:

- **Executed iambic meter:** `schedule-block-to-stanzas` performs real dependency-DAG lookahead to pack instructions into iambic dimeter (`da DUM da DUM`: unstressed ALU = `0`, stressed MEM/MUL/CALL/CTRL = `1`). When the dependency graph cannot fill a beat, the x86-64 backend emits real executed scratch instructions on `%r11d`—`xorl %r11d, %r11d` (`da`) and `imull $1, %r11d, %r11d` (`DUM`). Roughly a third (~34%) of emitted instructions in the C89 torture suite are executed poetic padding.
- **Rhyming & $D_{12}$ sealing:** Every stanza is packed into 2-line (couplet) or 4-line (quatrain) P-IR blocks with AABB/AA end-rhyme tags checked by Stage 1 (`verify-pir`) and hashed into unforced $D_{12}$ Tonnetz seals by Stage 5 (`build-stanza-chords`) on every compilation. In `.s`, rhyme words appear as `# rhyme: <word>` annotations.
- **Cache alignment vs. P-IR budget:** Stage 1 verifies every P-IR stanza against a 64-byte fixed-width model (`:fixed32`, 16 ops $\times$ 4B), and the x86-64 emitter aligns every stanza entry to 64 bytes (`.p2align 6`). Because each P-IR op lowers to multiple stack-slot x86-64 instructions, actual x86-64 stanza sizes exceed 64 bytes.
- **Performance:** The backend allocates locals/temps to stack slots (`-N(%rbp)`) with zero register allocation, yet runs 20M RFC 8439 ChaCha20 quarter-rounds within **~3× of `gcc -O2`** (and faster than `gcc -O0`) because L1d store-to-load forwarding absorbs the stack traffic and the `%r11d` meter ops execute on idle ports with zero data dependency.
- **IEEE-754 SSE2 FPU & SysV AMD64 ABI:** Full scalar `float`/`double` (`:f32`/`:f64`) SSE2 codegen (`addss`/`addsd`, `subss`/`subsd`, `mulss`/`mulsd`, `divss`/`divsd`, sign-bit `xorps`/`xorpd`, NaN-safe `ucomiss`/`ucomisd`, signed/unsigned 32/64-bit conversions including `u64 <-> f32/f64`), full System V AMD64 XMM calling convention (6 GP + 8 XMM + stack spill, `%xmm0` return, variadic `float -> double` promotion + `%al = n_xmm`, 176-byte `va_list` FP save area), SysV bitfields (`: N`, `: 0` alignment), SysV struct-by-value pass/return (`INTEGER`/`SSE`/`MEMORY` eightbyte classification + hidden `sret` for `> 16B`), compound literals, nested designated initializers, `offsetof`, and FP constant folding.
- **Meter modes (`--meter=strict|soft`):** `--meter=strict` (default) emits live executed `%r11d` iambic padding ops; `--meter=soft` (`CANTO_METER=soft`) preserves DAG scheduling, rhyme/scansion verification, and single-use `cmp+jcc` macro-fusion while omitting `%r11d` padding instructions.
- **Scope & limits:** Preprocessing uses `gcc -E -P`, assembly uses GNU `as`, and linking uses `gcc`. The backend allocates locals/temps to stack slots (`-N(%rbp)`) without register allocation. GCC-specific non-standard extensions such as computed-goto (`&&label`) are outside ANSI C89/C99 (e.g., Lua 5.4 builds cleanly with standard `-DLUA_USE_JUMPTABLE=0`).

## Microarchitecture Notes: OoO vs. In-Order & Cache-Line Scaling

- **Why `--meter=soft` and `cmp + br` fusion are OoO optimizations:** On modern out-of-order x86-64 cores (Zen, Golden Cove, etc.), hardware register renaming and wide execution ports already hide independent `%r11d` padding on straight-line code, so the cost of `--meter=strict` shows up in decode width, ROB/uop-cache capacity, and I-cache footprint. Eliding `%r11d` padding and fusing `cmp + jcc` reclaims those front-end resources directly.
- **In-order & VLIW trade-offs:**
  - On **interlocked in-order CPUs** (e.g., ARM Cortex-A53/A55, RISC-V C906/SiFive U74), `--meter=soft` is still safe and strictly faster than emitting fake `imull` pads: the DAG interleaving (`ALU` / `MEM`) remains intact to hide load-use latency without wasting issue slots on dead work. Only `cmp + jcc` fusion is x86-64 specific (RISC-V natively fuses comparison and branch in `blt`/`beq`).
  - On **exposed-pipeline / VLIW / DSP targets** (e.g., Hexagon, TI C6x, MIPS-I delay slots) where NOPs are architecturally required for hazard resolution or bundle alignment, `--meter=strict` maps directly to explicit delay-slot / VLIW-bundle filling rather than ornamental padding.
- **Scaling poetic form to L1i cache-line size & decode width:** Stage 1 currently verifies P-IR stanzas against a 64-byte fixed-width model (`:fixed32`, 16 ops $\times$ 4B = one 4-line iambic dimeter quatrain) and emits `.p2align 6` (64B) on x86-64. Because x86-64 instructions are variable-length and stack-slot lowered, actual `.text` stanzas exceed 64 bytes; on a true fixed-width 32-bit ISA, the natural poetic form scales with L1i line size:
  - **32B L1i** (embedded MCUs): 8 ops = 1 couplet (2 lines of dimeter).
  - **64B L1i** (x86-64, Cortex-A, standard RISC-V): 16 ops = 1 quatrain (4 lines of dimeter).
  - **128B L1i** (Apple Silicon M-series): 32 ops = 1 octave or 4 lines of iambic tetrameter (matching 8-wide fetch/decode).

## Measured Benchmarks (Linux x86-64, GCC 12.2.0)

C89 torture suite (116 verified stanzas):

| Mode | `.text` Size | Emitted Insns | `%r11d` Pad Ops | Fused `cmp+jcc` | `setcc` Materializations |
| :--- | ---: | ---: | ---: | ---: | ---: |
| `--meter=strict` (default) | 12,189 B | 2,187 | 652 (29.8%) | 3 | 45 |
| `--meter=soft` | 10,757 B (-11.7%) | 1,485 (-32.1%) | 0 (0.0%) | 13 | 35 |

Runtime (best / median of 5 runs, identical checksums across all builds):

| Compiler / Mode | 50M `branch_sum` (Branch-Heavy) | 20M Inline ChaCha20 QR | `.text` (Both Kernels) |
| :--- | ---: | ---: | ---: |
| CANTO `--meter=strict` | 0.1702s / 0.1826s | 0.4241s / 0.4340s | 2,206 B |
| CANTO `--meter=soft` | **0.1076s** / 0.1270s (**1.58×** faster) | 0.4167s / 0.4364s | 1,862 B (-15.6%) |
| `gcc -O0` | 0.0884s / 0.0961s | 0.1729s / 0.1792s | 759 B |
| `gcc -O2` | 0.0475s / 0.0478s | 0.0703s / 0.0718s | 193 B |

Stage 5 v4 music-theory pass (116-stanza C89 torture suite, bit-for-bit identical $D_{12}$ seal vector):
- Mean vertical *Gradus Suavitatis* dropped from `11.70` (peak `21`) to `10.35` (peak `16`; pure triad = `9.00`).
- Average parsimonious string voice-leading distance: `2.92` semitones; ornament density: `1.7%` (down from `50.0%`).

## Verification

Requires SBCL (or ECL/CLISP), GCC, and GNU `as` on Linux x86-64:

```bash
./verify-all.sh
```

Individual suites:

```bash
sbcl --script canto-stage1.lisp                 # Stage 1 scansion & rhyme verifier
sbcl --script canto-stage4.lisp --trace         # Stage 4 nanopass tower & E0501 isolation
sbcl --script canto-stage5.lisp --test          # Stage 5 D12 canary, Gradus & Fuxian veto
sbcl --script canto-mini.lisp --test            # Canto-Mini v2 (ChaCha20 + standalone ELF)
sbcl --script canto-c-frontend.lisp --test      # Vacietis C89/C99 torture suite
```

## Building `doomgeneric`

```bash
git clone https://github.com/ozkl/doomgeneric.git
cd doomgeneric/doomgeneric
make -f Makefile.xlib CC=/path/to/canto/canto-cc-native.sh
./doomgeneric -iwad /path/to/doom1.wad
```

Provide your own shareware or registered `doom1.wad` (not included in this repository).

Environment toggles for `canto-cc-native.sh`:
- `CANTO_ALLOW_C_GOTO=1` (default `1` for legacy C89 codebases like Doom; set `0` for strict `E0501 TowerLeakage`).
- `CANTO_KEEP_TEMPS=1` (keep `.i`, `.s`, and `.pir` alongside each `.o`).
- `CANTO_METER=strict|soft` (default `strict`; set `soft` to omit `%r11d` padding while keeping verified P-IR and `cmp+jcc` fusion).
- `CANTO_EMBED_MIDI=1` (emit Stage 5 `.mid` and attach `.canto.harmony` via `objcopy`).

## License

MIT — see [`LICENSE`](LICENSE). Vendored Vacietis C parser in [`vendor/vacietis/`](vendor/vacietis/) is licensed under the LLGPL ([`vendor/vacietis/LICENSE`](vendor/vacietis/LICENSE)).
