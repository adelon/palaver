# FSRS reference fixtures

[v6.3.2.jsonl](v6.3.2.jsonl) holds scheduling cases computed by the Python
FSRS package, [`fsrs` 6.3.2](https://pypi.org/project/fsrs/6.3.2/) (tag
`v6.3.2`, upstream commit `9446cb06605c597a063aeee49f7d188d42e34dc2`). The test
group `fsrs` in `palaver-test` ([test/FSRS.hs](../../FSRS.hs)) checks that Palaver's
Haskell scheduler in [src/FSRS/](../../../src/FSRS/) gives the same results.

The cases use Palaver's scheduler settings (`palaverSchedulerConfigV1` in
`src/FSRS/Types.hs`): one 10-minute learning step, one 10-minute relearning
step, desired retention 0.90, a maximum interval of 36,500 days, and no
fuzzing.

[The generator](generate_v6_3_2.py) reproduces these cases with the pinned Python package.
