# CANTO

**CANTO** (*CANTO Ain't No Toy Organon*) is a native C89/C99-to-x86-64 compiler written in pure ANSI Common Lisp with zero external Lisp dependencies. It compiles C translation units through a 6-layer nanopass tower into metered, rhyming Prosodic IR (P-IR), emits PIE-safe System V AMD64 assembly that executes live iambic padding instructions in hardware, and seals every stanza on a Neo-Riemannian $D_{12}$ Tonnetz with polyphonic MIDI attestation.

It compiles all 81 translation units of [`doomgeneric`](https://github.com/ozkl/doomgeneric) (including `doomgeneric_xlib.c`) and runs DOOM live on Linux.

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
- **Scope & limits:** Preprocessing uses `gcc -E -P`, assembly uses GNU `as`, and linking uses `gcc`. Floating-point codegen (SSE/x87) and struct-by-value ABI passing are not yet implemented—Doom runs cleanly because its engine is pure 16.16 fixed-point integer arithmetic (`fixed_t`).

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
- `CANTO_EMBED_MIDI=1` (emit Stage 5 `.mid` and attach `.canto.harmony` via `objcopy`).

## License

MIT — see [`LICENSE`](LICENSE). Vendored Vacietis C parser in [`vendor/vacietis/`](vendor/vacietis/) is licensed under the LLGPL ([`vendor/vacietis/LICENSE`](vendor/vacietis/LICENSE)).
