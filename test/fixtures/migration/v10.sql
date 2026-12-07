INSERT INTO learning_schema VALUES ('target-courses',10,'legacy-build');
INSERT INTO learners VALUES ('reader','then','now'),('stranger','then','now');
INSERT INTO sessions VALUES ('remember-me','csrf','then','now','reader');
INSERT INTO learning_runs (run_id,learner_id,course,kind,scope,cue,plan,cursor,status) VALUES
 ('teaching','reader','retired-course','guided','lesson','old-tag','old plan',0,'active'),
 ('review','reader','retired-course','review',NULL,'en','old plan',1,'completed'),
 ('abandoned','reader','retired-course','vocabulary',NULL,'en','old plan',0,'abandoned');
INSERT INTO learning_runs VALUES ('check','reader','retired-course','unit-check','unit','en','old plan',1,'needs-practice','teaching');
INSERT INTO learning_attempts VALUES ('old-attempt','teaching',0,'unreadable','unreadable',NULL,NULL,NULL),
 ('review-attempt','review',0,'old task','old state','{"kind":"answer","answer":"die"}','die Katze','{"version":1,"kind":"automatic","answer":"die","classification":"achieved"}');
INSERT INTO introductions VALUES ('reader','retired-course','lexical:cat_N','then','teaching',0);
INSERT INTO lesson_completions VALUES ('reader','retired-course','older'),('reader','retired-course','newer');
INSERT INTO unit_placements VALUES ('reader','retired-course','unit','check','then');
INSERT INTO course_activity VALUES ('reader','retired-course','2025-01-03T00:00:00.000000Z');
INSERT INTO memory VALUES ('reader','retired-course','gender:lexical:cat_N','{"phase":"review","stability":3.5,"difficulty":5,"dueAt":"2025-01-07T00:00:00.000000Z","lastReviewAt":"2025-01-03T00:00:00.000000Z","reviewCount":2,"lapseCount":0}');
INSERT INTO review_events SELECT 'review-attempt',learner_id,course,card,
 '{"request":{"kind":"answer","answer":"die"},"evidence":{"version":1,"kind":"automatic","answer":"die","classification":"achieved"}}',
 '2025-01-03T00:00:00.000000Z','good',NULL,schedule,'fsrs-palaver-v1' FROM memory;
