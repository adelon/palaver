CREATE TABLE learning_schema (family TEXT PRIMARY KEY CHECK (family = 'target-courses'), version INTEGER NOT NULL CHECK (version = 10), revision TEXT NOT NULL);
CREATE TABLE learners (learner_id TEXT PRIMARY KEY, created_at TEXT NOT NULL, last_seen_at TEXT NOT NULL);
CREATE TABLE sessions (session_id TEXT PRIMARY KEY, csrf_token TEXT NOT NULL, created_at TEXT NOT NULL, last_seen_at TEXT NOT NULL, learner_id TEXT NOT NULL REFERENCES learners);
CREATE TABLE learning_runs (
 run_id TEXT PRIMARY KEY, learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL,
 kind TEXT NOT NULL CHECK(kind IN ('guided','practice','review','vocabulary','unit-check')), scope TEXT,
 cue TEXT NOT NULL, plan TEXT NOT NULL, cursor INTEGER NOT NULL DEFAULT 0 CHECK(cursor >= 0),
 status TEXT NOT NULL DEFAULT 'active' CHECK(status IN ('active','completed','abandoned','needs-practice')),
 teaching_run TEXT REFERENCES learning_runs,
 CHECK (kind = 'review' OR (kind IN ('guided','unit-check') AND scope IS NOT NULL) OR (kind IN ('practice','vocabulary') AND scope IS NULL)),
 CHECK (status <> 'needs-practice' OR kind = 'unit-check'),
 CHECK (teaching_run IS NULL OR (kind = 'unit-check' AND status IN ('abandoned','needs-practice')))
);
CREATE UNIQUE INDEX one_active_scoped ON learning_runs(learner_id, course, kind, scope) WHERE status = 'active' AND scope IS NOT NULL;
CREATE UNIQUE INDEX one_active_activity ON learning_runs(learner_id, course, kind) WHERE status = 'active' AND scope IS NULL;
CREATE TABLE learning_attempts (
 attempt_id TEXT PRIMARY KEY, run_id TEXT NOT NULL REFERENCES learning_runs, position INTEGER NOT NULL CHECK(position >= 0),
 task TEXT NOT NULL, state TEXT NOT NULL, submission TEXT, feedback TEXT, evidence TEXT,
 UNIQUE(run_id,position), CHECK ((submission IS NULL) = (feedback IS NULL)), CHECK ((submission IS NULL) = (evidence IS NULL))
);
CREATE TABLE introductions (learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL, item TEXT NOT NULL, introduced_at TEXT NOT NULL, origin_run TEXT NOT NULL REFERENCES learning_runs, origin_position INTEGER NOT NULL, PRIMARY KEY(learner_id,course,item));
CREATE TABLE lesson_completions (learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL, lesson TEXT NOT NULL, PRIMARY KEY(learner_id,course,lesson));
CREATE TABLE unit_placements (learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL, unit TEXT NOT NULL, origin_run TEXT NOT NULL REFERENCES learning_runs, placed_at TEXT NOT NULL, PRIMARY KEY(learner_id,course,unit));
CREATE TABLE memory (learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL, card TEXT NOT NULL, schedule TEXT NOT NULL, PRIMARY KEY(learner_id,course,card));
CREATE TABLE review_events (
 attempt_id TEXT PRIMARY KEY REFERENCES learning_attempts, learner_id TEXT NOT NULL REFERENCES learners,
 course TEXT NOT NULL, card TEXT NOT NULL, submission TEXT NOT NULL, reviewed_at TEXT NOT NULL,
 rating TEXT NOT NULL CHECK(rating IN ('again','hard','good','easy')), before_schedule TEXT, after_schedule TEXT NOT NULL, scheduler_policy TEXT NOT NULL
);
CREATE INDEX runs_by_learner ON learning_runs(learner_id,course);
CREATE TABLE course_activity (learner_id TEXT NOT NULL REFERENCES learners, course TEXT NOT NULL, last_activity_at TEXT NOT NULL, PRIMARY KEY(learner_id,course));
