#!/usr/bin/env python3
"""Join the C registration census to M.org's candidate migration tasks."""
from __future__ import annotations

import argparse
import csv
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def read_tsv(path: Path) -> list[dict[str, str]]:
    with path.open(newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--census", type=Path, default=ROOT / "docs/migration/g0-registrations.tsv")
    parser.add_argument("--owners", type=Path, default=ROOT / "docs/migration/g0-source-target.tsv")
    parser.add_argument("--output", type=Path, default=ROOT / "docs/migration/g0-registration-target.tsv")
    args = parser.parse_args()

    owners = {row["current_owner_tu"]: row for row in read_tsv(args.owners)}
    registrations = read_tsv(args.census)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", newline="") as stream:
        fields = (
            "family", "registered_name", "registration_tu", "line", "handler",
            "handler_owner_tu", "candidate_m_tasks", "declared_dependencies",
            "maintainer", "deletion_gate",
        )
        writer = csv.DictWriter(stream, fieldnames=fields, delimiter="\t", lineterminator="\n")
        writer.writeheader()
        for registration in registrations:
            owner = owners.get(registration["handler_owner_tu"], {})
            writer.writerow({
                **registration,
                "candidate_m_tasks": owner.get("candidate_m_tasks", "UNMAPPED"),
                "declared_dependencies": owner.get("declared_dependencies", "UNMAPPED"),
                "maintainer": owner.get("maintainer", "UNASSIGNED"),
                "deletion_gate": owner.get("deletion_gate", "UNMAPPED"),
            })


if __name__ == "__main__":
    main()
