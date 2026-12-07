CREATE TABLE new_attempts (
 attempt_id TEXT PRIMARY KEY,
 run_id TEXT NOT NULL REFERENCES runs,
 position INTEGER NOT NULL CHECK(position >= 0),
 state TEXT NOT NULL,
 submission TEXT,
 evidence TEXT,
 UNIQUE(run_id, position),
 CHECK ((submission IS NULL) = (evidence IS NULL))
);
INSERT INTO new_attempts (rowid, attempt_id, run_id, position, state, submission, evidence)
 SELECT rowid, attempt_id, run_id, position, state, submission, evidence FROM attempts;
DROP TABLE attempts;
ALTER TABLE new_attempts RENAME TO attempts;
