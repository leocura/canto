# CANTO

**CANTO** (*CANTO Ain't No Toy Organon*) is a prosodic compiler, nanopass language tower, and music-theoretic verification system implemented in pure ANSI Common Lisp with zero external dependencies. It formalizes a correspondence between low-level intermediate representation (P-IR), meter-constrained compilation, and contrapuntal harmony, culminating in the synthesis of Standard MIDI Files (SMF) embedded directly into compiled ELF binaries.

---

## Architecture

The system is structured as a five-stage pipeline accompanied by an LLVM IR bridge and a POSIX compiler driver:

| Component | File | Role |
| :--- | :--- | :--- |
| **Stage 1** | [`canto-stage1.lisp`](canto-stage1.lisp) | **Scansion & Rhyme Verifier (SPEC-0001 Rev 3).** Parses Prosodic IR (P-IR) and verifies metrical scansion, L1i byte-budget residency (`--isa fixed32\|rvc\|sh4\|vr4300`), and end-rhyme against an embedded stripped CMU Pronouncing Dictionary (IPA rhyme tails). Supports `--allow-slant-coercion`. |
| **Stage 2** | [`canto-stage2.lisp`](canto-stage2.lisp) | **Direct Prosodic ASM Emitter.** Lowers verified P-IR directly to native assembly for `aarch64`, `riscv64`, and `x86-64` using explicit scalar and pointer register banks. |
| **Stage 3** | [`canto-stage3.lisp`](canto-stage3.lisp) | **PEG Parser & Lowering.** Implements a minimal PEG parser combinator engine (`parse-canto-dsl`) and lowers surface DSL classes to P-IR (`lower-class-to-pir`). |
| **Stage 4** | [`canto-stage4.lisp`](canto-stage4.lisp) | **6-Layer Nanopass Compiler Tower.** Defines a stratified class-as-language hierarchy (`define-canto-layer`) with `+`/`-` grammar deltas, per-layer prosody verifiers (`:free-verse`, `:syllabic-count`, `:blank-verse`, `:quatrain`, `:heroic-couplets`, `:machine-code`), and `lower-to` passes. |
| **Stage 5** | [`canto-stage5.lisp`](canto-stage5.lisp) | **Acoustic Binary Attestation MIDI Emitter v3.** Implements the compiler-to-music mapping, transforming verified P-IR into polyphonic MIDI with 4-voice vertical Euler Gradus, non-overlapping mordents, and unforced $D_{12}$ Tonnetz attestation (`--verify-seal`). |
| **LLVM Bridge** | [`canto-llvm-bridge.lisp`](canto-llvm-bridge.lisp) | **LLVM IR to P-IR.** Parses LLVM `.ll` functions, maps opcodes to legalized P-IR (preserving stress classes `da=0` and `DUM=1`), verifies via Stage 1, and emits Stage 5 MIDI. |
| **Driver** | [`canto-cc.sh`](canto-cc.sh) | **C Compiler Wrapper.** Wraps `clang` (`CANTO_REAL_CC`), extracts LLVM IR, generates per-TU P-IR/MIDI, links multi-TU proofs at `--bpm 112`, and embeds the resulting SMF into a `.canto.harmony` ELF section via `objcopy`. |

---

## The Compiler-to-Music Mapping (Stage 5)

Stage 5 defines a structure-preserving mapping from verified P-IR stanzas to contrapuntal music:

- **Phonetics $\to$ Tonal Center:** IPA rhyme tails from Stage 1 map to tonic pitch classes in $\mathbb{Z}_{12}$.
- **Opcode Balance $\to$ Mode:** The ratio of compute to control operations determines Major vs. Minor modality.
- **Line Signatures $\to$ Neo-Riemannian Tonnetz (Acoustic Canary):** Line-level opcode and operand digests drive non-canceling 2-move walks in $D_{12} = \langle P, L, R, H \rangle$; BFS computes the minimal resolving seal as an algebraic integrity checksum (not a cryptographic signature) so untampered code closes ($\partial c = 0$) while tampering breaks cadence resolution ($\partial c \neq 0$).
- **Control Density $\to$ Pitch-Class Set:** Branch and division density selects a Clough–Douthett Maximally Even Scale $\text{ME}(d, 12)$.
- **Register Pressure $\to$ Continuo Rhythm:** Register allocation pressure parameterizes Bjorklund/Euclidean rhythms $E(k, 8)$.
- **Voice Leading $\to$ Counterpoint & Contour:** Melody against bass motion is constrained by a Fuxian Species II parallel fifth/octave veto, while quatrain phrase contours follow a Golden Ratio ($\phi = 0.618$) climax curve.
- **Consonance Certificate:** Harmonic validity is certified using the Tymoczko $L_1$ orbifold metric and Euler's *Gradus Suavitatis* (`gradus-suavitatis`, `vertical-gradus`).

---

## Usage

All Lisp stages are self-contained and compatible with SBCL, CLISP, or ECL.

### Running Built-in Verification Suites

```bash
# Stage 1: Scansion & rhyme verification suite
sbcl --script canto-stage1.lisp

# Stage 3: 2-layer PEG parser & E2E PoC
sbcl --script canto-stage3.lisp

# Stage 4: 6-layer nanopass tower + negative tests (with AST trace)
sbcl --script canto-stage4.lisp --trace

# Stage 5: Acoustic attestation, vertical Gradus & tamper self-test
sbcl --script canto-stage5.lisp --test

# Stage 5: Emit MIDI proof & verify against a D12 seal vector
sbcl --script canto-stage5.lisp --pir in.pir -o out.mid --verify-seal "LP"

# LLVM Bridge: Opcode parser, operand fingerprinting & multi-ISA self-test
sbcl --script canto-llvm-bridge.lisp --test

# Canto-Mini v2: Typed, structured, linkable rhyming systems compiler (structs, globals, extern libc, ChaCha20)
sbcl --script canto-mini.lisp --test
sbcl --script canto-mini.lisp --emit-standalone standalone.s --pir standalone.pir --midi standalone.mid && gcc standalone.s -o canto_standalone && ./canto_standalone

# Full end-to-end suite (Stages 1-5, LLVM bridge, Canto-Mini & live x86-64 proofs)
./verify-all.sh
```

### Compiling to Native Assembly (Stage 2 / Stage 4)

```bash
# Emit assembly for aarch64, riscv64, or x86-64
sbcl --script canto-stage2.lisp --arch riscv64 in.pir -o out.s
sbcl --script canto-stage4.lisp --arch aarch64 in.canto -o out.s
```

### Embedding `.canto.harmony` in C Binaries

Use `canto-cc.sh` as a drop-in replacement for `CC`:

```bash
./canto-cc.sh -O2 main.c -o main
```

The resulting ELF binary contains a read-only, non-loadable `.canto.harmony` section holding the linked Standard MIDI File.
