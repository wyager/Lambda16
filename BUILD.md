# Building Lambda16 with Modern Clash

This CPU was originally written for CλaSH 0.x (pre-1.0). It has been ported
to **Clash 1.8.2** with GHC 9.4.

## Requirements

- GHC 9.0–9.6 (tested with 9.4.7)
- `clash-ghc` 1.8.2
- `clash-prelude` 1.8.2 (must match `clash-ghc` exactly — Clash has a hard
  ABI check)
- The three GHC typechecker plugins Clash uses: `ghc-typelits-knownnat`,
  `ghc-typelits-natnormalise`, `ghc-typelits-extra`

Install via cabal:

```bash
cabal update
cabal install clash-ghc-1.8.2 --installdir=$HOME/.local/bin --install-method=copy
cabal install --lib clash-prelude-1.8.2 \
    ghc-typelits-knownnat ghc-typelits-natnormalise ghc-typelits-extra \
    --constraint="clash-prelude==1.8.2"
```

Or use the `fmax-hdl` Docker image which has everything pre-installed:

```bash
docker run --rm -v $PWD:/src -w /src \
    us-east1-docker.pkg.dev/gcp-taiga/envfactory/fmax-hdl:v6 \
    clash --verilog CPU/Adapter.hs
```

## Generate HDL

```bash
clash --verilog CPU/Adapter.hs -outputdir build
# or: clash --vhdl CPU/Adapter.hs
# or: clash --systemverilog CPU/Adapter.hs
```

Output goes to `verilog/Adapter.topEntity/` (or `vhdl/`, etc.).

## Simulate

```bash
clash Main.hs -outputdir build
./Main
```

This loads `mem.hex`, prints the parsed program, and runs the CPU for
10,000 cycles. Output comes from `CPU/Simulation/Testbed.hs`.

## What changed from CλaSH 0.x

The port involved these categories of changes:

- **Module rename**: `CLaSH.Prelude` → `Clash.Prelude`.
- **Clock domains**: `Signal a` → `Signal System a`. Every function that
  uses `register`/`regEn` now needs a `HiddenClockResetEnable System`
  constraint (aliased as `Clk` in `CPU/Defs.hs`).
- **NFDataX**: All types stored in registers (`Op`, `Fetched`, the caches,
  `Predictor`, the newtype wrappers in `Defs.hs`) now derive `NFDataX`
  via `Generic`.
- **topEntity**: Now has explicit `Clock System -> Reset System -> ...`
  arguments and a `Synthesize` annotation for port naming. `enableGen`
  suppresses the Enable port.
- **Semigroup**: `Sanity`'s `Monoid` instance was split into
  `Semigroup` + `Monoid` per the GHC 8.4 superclass requirement.
- **Simulation**: `signal` → `pure`; test circuits wrapped with
  `withClockResetEnable systemClockGen systemResetGen enableGen` before
  `sampleN`; `undefined` register initials → `errorX`.

See `Lambda16.patch` for the full diff.
