"""Generate the committed FSRS-6 differential fixtures.

Run from the repository root with py-fsrs 6.3.2 installed:

    python test/fixtures/fsrs/generate_v6_3_2.py

The script writes JSON to stdout so fixture replacement remains an explicit,
reviewable operation.
"""

from __future__ import annotations

import importlib.metadata
import json
from datetime import datetime, timedelta, timezone

from fsrs import Card, Rating, Scheduler


START = datetime(2026, 1, 1, tzinfo=timezone.utc)
ORACLE_VERSION = "6.3.2"
SOURCE_COMMIT = "9446cb06605c597a063aeee49f7d188d42e34dc2"


def rating(name: str) -> Rating:
    return {
        "again": Rating.Again,
        "hard": Rating.Hard,
        "good": Rating.Good,
        "easy": Rating.Easy,
    }[name]


def timestamp(value: datetime) -> str:
    return value.isoformat(timespec="microseconds").replace("+00:00", "Z")


def snapshot(card: Card) -> dict[str, object]:
    return {
        "phase": card.state.name.lower(),
        "step": card.step,
        "stability": card.stability,
        "difficulty": card.difficulty,
        "dueAt": timestamp(card.due),
        "lastReviewAt": timestamp(card.last_review),
    }


def run_case(name: str, reviews: list[tuple[timedelta, str]]) -> dict[str, object]:
    scheduler = Scheduler(
        desired_retention=0.9,
        learning_steps=(timedelta(minutes=10),),
        relearning_steps=(timedelta(minutes=10),),
        maximum_interval=36_500,
        enable_fuzzing=False,
    )
    card = Card(card_id=1, due=START)
    steps = []
    for offset, rating_name in reviews:
        reviewed_at = START + offset
        card, _ = scheduler.review_card(
            card=card,
            rating=rating(rating_name),
            review_datetime=reviewed_at,
        )
        steps.append(
            {
                "reviewedAt": timestamp(reviewed_at),
                "rating": rating_name,
                "expected": snapshot(card),
            }
        )
    return {"name": name, "steps": steps}


cases = [
    run_case("initial-again", [(timedelta(), "again")]),
    run_case("initial-hard", [(timedelta(), "hard")]),
    run_case("initial-good", [(timedelta(), "good")]),
    run_case("initial-easy", [(timedelta(), "easy")]),
    run_case(
        "learning-same-day",
        [(timedelta(), "again"), (timedelta(minutes=10), "good")],
    ),
    run_case(
        "learning-same-day-hard",
        [(timedelta(), "again"), (timedelta(minutes=10), "hard")],
    ),
    run_case(
        "review-one-day",
        [(timedelta(), "good"), (timedelta(days=1), "good")],
    ),
    run_case(
        "review-before-day-boundary",
        [
            (timedelta(), "good"),
            (timedelta(days=1) - timedelta(microseconds=1), "hard"),
        ],
    ),
    run_case(
        "review-at-day-boundary",
        [(timedelta(), "good"), (timedelta(days=1), "hard")],
    ),
    run_case(
        "review-lapse-and-relearn",
        [
            (timedelta(), "good"),
            (timedelta(days=10), "again"),
            (timedelta(days=10, minutes=10), "good"),
        ],
    ),
    run_case(
        "mixed-long-sequence",
        [
            (timedelta(), "easy"),
            (timedelta(days=9), "hard"),
            (timedelta(days=14), "good"),
            (timedelta(days=40), "easy"),
        ],
    ),
]

installed_version = importlib.metadata.version("fsrs")
if installed_version != ORACLE_VERSION:
    raise RuntimeError(
        f"expected fsrs {ORACLE_VERSION}, found {installed_version}"
    )

metadata = {
    "kind": "metadata",
    "oracle": "py-fsrs",
    "version": installed_version,
    "sourceCommit": SOURCE_COMMIT,
    "configuration": {
        "desiredRetention": 0.9,
        "learningStepsSeconds": [600],
        "relearningStepsSeconds": [600],
        "maximumIntervalDays": 36_500,
        "fuzzing": False,
    },
}

print(json.dumps(metadata, ensure_ascii=False, sort_keys=True))
for case in cases:
    print(json.dumps({"kind": "case", **case}, ensure_ascii=False, sort_keys=True))
