# Seed policy

All random seeds are fixed arbitrary integers stored in `R/config.R`.

- Mechanism simulation: `7319`
- Mechanism figure: `18427`
- Two-phase population generation: `6143`
- Two-phase verification sampling: `28711`
- Engineering population generation: `9187`
- Engineering verification sampling: `35261`
- Numerical-test population fixture: `991`
- Numerical-test sampling fixture: `992`

Seeds must never be generated from:

- calendar dates;
- clock times or timestamps;
- job identifiers;
- artifact names;
- commit hashes;
- output filenames.

Timestamps may appear in logs, but they cannot affect the random state.
