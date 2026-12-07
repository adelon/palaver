# Database schema

[learning-baseline.sql](learning-baseline.sql) is the immutable DDL used by schema 10.
The [numbered migrations](migrations/) upgrade it in order. New databases follow the
same path. Startup recognizes the legacy schema by its SQLite catalogue and its single
`target-courses` version 10 row, irrespective of its content hash. Numbered databases
store their version in `PRAGMA user_version`.

Startup takes an immediate transaction, checks the catalogue against the expected
schema and verifies foreign keys before committing. A failed upgrade rolls back.
Browser identity lives in `browser_sessions` and validated FSRS schedules in
`review_schedules`. A run's revision identifies the build that can interpret its payload.
A NULL revision permanently archives the run. An archived active run becomes expired
and frees its scope. Existing outcomes, references, receipts and review events survive.

## Invariants

- A returning learner can resume an active run when its revision matches the
  serving activity revision. The run retains its saved step, cue and plan.
- A learner has at most one active run per course, kind and scope (indexes
  `one_active_scoped` and `one_active_activity`). The scope is the lesson of a
  guided run, the unit of a unit check, or the optional pool of a review. Mixed
  practice and a review can therefore be open at the same time.
- When a learner opens a lesson from a unit check, the check's `teaching_run`
  records that guided run. Opening the lesson again from the same check
  returns to that run instead of starting a new one.
- Placing a learner in a unit writes only to `unit_placements`. It never adds
  lesson completions or review events.
- Completing a run writes all its rows in one transaction.
- Retrying a completed step doesn't record it twice. Introductions, lesson
  completions and unit placements are inserted with `INSERT OR IGNORE`, and
  `review_events` has one row per attempt (`attempt_id` is its key).
