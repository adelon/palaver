ALTER TABLE sessions RENAME TO browser_sessions;
ALTER TABLE memory RENAME TO review_schedules;
ALTER TABLE learning_attempts RENAME TO attempts;
ALTER TABLE learning_runs RENAME TO runs;

CREATE TABLE new_runs (
 run_id TEXT PRIMARY KEY, learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL,
 kind TEXT NOT NULL CHECK(kind IN ('guided','practice','review','vocabulary','unit-check')), scope TEXT,
 cue TEXT NOT NULL, plan TEXT NOT NULL, cursor INTEGER NOT NULL DEFAULT 0 CHECK(cursor >= 0),
 status TEXT NOT NULL DEFAULT 'active' CHECK(status IN ('active','completed','abandoned','needs-practice','expired')),
 teaching_run TEXT REFERENCES runs, revision TEXT,
 CHECK (kind = 'review' OR (kind IN ('guided','unit-check') AND scope IS NOT NULL) OR (kind IN ('practice','vocabulary') AND scope IS NULL)),
 CHECK (status <> 'needs-practice' OR kind = 'unit-check'),
 CHECK (teaching_run IS NULL OR (kind = 'unit-check' AND status IN ('abandoned','needs-practice'))),
 CHECK (status <> 'active' OR revision IS NOT NULL),
 CHECK (status <> 'expired' OR revision IS NULL)
);
INSERT INTO new_runs (rowid, run_id, learner_id, course, kind, scope, cue, plan, cursor, status, teaching_run)
 SELECT rowid, run_id, learner_id, course, kind, scope, cue, plan, cursor,
        CASE WHEN status = 'active' THEN 'expired' ELSE status END, teaching_run FROM runs;
DROP TABLE runs;
ALTER TABLE new_runs RENAME TO runs;
CREATE UNIQUE INDEX one_active_scoped ON runs(learner_id, course, kind, scope) WHERE status = 'active' AND scope IS NOT NULL;
CREATE UNIQUE INDEX one_active_activity ON runs(learner_id, course, kind) WHERE status = 'active' AND scope IS NULL;
CREATE INDEX runs_by_learner ON runs(learner_id,course);
DROP TABLE learning_schema;
