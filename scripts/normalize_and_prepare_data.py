#!/usr/bin/env python3
"""Normalize UCLA grade CSV exports and prepare frontend data."""

from __future__ import annotations

import argparse
import csv
import json
import re
from collections import Counter, defaultdict
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Any


ROOT = Path(__file__).resolve().parents[1]
RAW_CSV_GLOB = "Responsive Documents*.csv"
NORMALIZED_DIR = ROOT / "data" / "normalized"
NORMALIZED_MERGED = NORMALIZED_DIR / "all_classes_normalized.csv"
FRONTEND_DATA_JSON = ROOT / "frontend" / "app_data.json"

CANONICAL_COLUMNS = [
    "term_code",
    "term_label",
    "subject_code",
    "subject_name",
    "catalog_number",
    "section_number",
    "grade_code",
    "grade_count",
    "enrollment_total",
    "instructor_name",
    "instructor_role",
    "course_title",
    "internal_catalog_number",
    "internal_section_number",
    "source_file",
]

OLD_COLUMNS = {
    "ENROLLMENT TERM": "term_code",
    "SUBJECT AREA": "subject_code",
    "CATLG NBR": "catalog_number",
    "SECT NBR": "section_number",
    "GRD OFF": "grade_code",
    "GRD COUNT": "grade_count",
    "ENRL TOT": "enrollment_total",
    "INSTR NAME": "instructor_name",
    "INSTR CD": "instructor_role",
    "LONG CRSE TITLE": "course_title",
    "INTL CATL": "internal_catalog_number",
    "INTL SECT": "internal_section_number",
}

NEW_COLUMNS = {
    "enrl_term_cd": "term_code",
    "subj_area_name": "subject_name",
    "disp_catlg_no": "catalog_number",
    "disp_sect_no": "section_number",
    "grd_cd": "grade_code",
    "num_grd": "grade_count",
    "enrl_tot": "enrollment_total",
    "instr_nm": "instructor_name",
    "instr_func_cd": "instructor_role",
    "crs_long_ttl": "course_title",
    "subj_area_cd": "subject_code",
    "crs_catlg_no": "internal_catalog_number",
    "sect_no": "internal_section_number",
}

GRADE_POINTS = {
    "A+": 4.0,
    "A": 4.0,
    "A-": 3.7,
    "B+": 3.3,
    "B": 3.0,
    "B-": 2.7,
    "C+": 2.3,
    "C": 2.0,
    "C-": 1.7,
    "D+": 1.3,
    "D": 1.0,
    "D-": 0.7,
    "F": 0.0,
}

FAIL_GRADES = {"F"}
LOW_GRADES = {"C+", "C", "C-", "D+", "D", "D-", "F", "NP", "N", "NC", "U"}
HIGH_GRADES = {"A+", "A", "A-", "B+", "B", "B-"}


def normalize_text(value: Any) -> str:
    if value is None:
        return ""
    text = str(value).strip()
    return re.sub(r"\s+", " ", text)


def parse_int(value: Any) -> int:
    text = normalize_text(value)
    if not text:
        return 0
    try:
        return int(text)
    except ValueError:
        try:
            return int(float(text))
        except ValueError:
            return 0


def term_label(term_code: str) -> str:
    code = normalize_text(term_code)
    if re.fullmatch(r"\d{2}[FWSU]", code):
        year = 2000 + int(code[:2])
        quarter = {
            "F": "Fall",
            "W": "Winter",
            "S": "Spring",
            "U": "Summer",
        }.get(code[2], f"Term {code[2]}")
        return f"{quarter} {year}"

    if re.fullmatch(r"\d{3}", code):
        year = 2000 + int(code[:2])
        quarter = {
            "1": "Winter",
            "2": "Spring",
            "3": "Fall",
        }.get(code[2], f"Term {code[2]}")
        return f"{quarter} {year}"

    return code


def term_recency_key(term_code: str) -> tuple[int, float, str]:
    code = normalize_text(term_code)

    if re.fullmatch(r"\d{2}[FWSU]", code):
        year = 2000 + int(code[:2])
        season_rank = {
            "W": 1.0,
            "S": 2.0,
            "U": 2.5,
            "F": 3.0,
        }.get(code[2], 0.0)
        return year, season_rank, code

    if re.fullmatch(r"\d{3}", code):
        year = 2000 + int(code[:2])
        season_rank = {
            "1": 1.0,
            "2": 2.0,
            "3": 3.0,
        }.get(code[2], 0.0)
        return year, season_rank, code

    return 0, 0.0, code


def as_rate(numerator: int, denominator: int) -> float:
    if denominator <= 0:
        return 0.0
    return numerator / denominator


def offering_sort_key(offering: dict[str, Any]) -> tuple[Any, ...]:
    return (
        -offering["fail_rate"],
        -offering["left_skew_score"],
        -offering["total_count"],
        offering["class_code"],
        offering["instructor_name"],
        offering["term_code"],
    )


@dataclass
class NormalizedRow:
    term_code: str
    term_label: str
    subject_code: str
    subject_name: str
    catalog_number: str
    section_number: str
    grade_code: str
    grade_count: int
    enrollment_total: int
    instructor_name: str
    instructor_role: str
    course_title: str
    internal_catalog_number: str
    internal_section_number: str
    source_file: str

    def as_csv_row(self) -> dict[str, Any]:
        return {
            "term_code": self.term_code,
            "term_label": self.term_label,
            "subject_code": self.subject_code,
            "subject_name": self.subject_name,
            "catalog_number": self.catalog_number,
            "section_number": self.section_number,
            "grade_code": self.grade_code,
            "grade_count": self.grade_count,
            "enrollment_total": self.enrollment_total,
            "instructor_name": self.instructor_name,
            "instructor_role": self.instructor_role,
            "course_title": self.course_title,
            "internal_catalog_number": self.internal_catalog_number,
            "internal_section_number": self.internal_section_number,
            "source_file": self.source_file,
        }


def normalize_row(row: dict[str, str], source_file: str) -> NormalizedRow:
    keys = set(row.keys())
    mapping = OLD_COLUMNS if "ENROLLMENT TERM" in keys else NEW_COLUMNS

    normalized: dict[str, Any] = {canonical: "" for canonical in CANONICAL_COLUMNS}
    for raw_key, canonical_key in mapping.items():
        normalized[canonical_key] = normalize_text(row.get(raw_key, ""))

    if not normalized["subject_name"]:
        normalized["subject_name"] = normalized["subject_code"]
    if not normalized["subject_code"]:
        normalized["subject_code"] = normalized["subject_name"]

    normalized["term_label"] = term_label(normalized["term_code"])
    normalized["grade_count"] = parse_int(normalized["grade_count"])
    normalized["enrollment_total"] = parse_int(normalized["enrollment_total"])
    normalized["source_file"] = source_file

    return NormalizedRow(
        term_code=normalized["term_code"],
        term_label=normalized["term_label"],
        subject_code=normalized["subject_code"],
        subject_name=normalized["subject_name"],
        catalog_number=normalized["catalog_number"],
        section_number=normalized["section_number"],
        grade_code=normalized["grade_code"],
        grade_count=normalized["grade_count"],
        enrollment_total=normalized["enrollment_total"],
        instructor_name=normalized["instructor_name"],
        instructor_role=normalized["instructor_role"],
        course_title=normalized["course_title"],
        internal_catalog_number=normalized["internal_catalog_number"],
        internal_section_number=normalized["internal_section_number"],
        source_file=normalized["source_file"],
    )


def write_normalized_csv(path: Path, rows: list[NormalizedRow]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as fp:
        writer = csv.DictWriter(fp, fieldnames=CANONICAL_COLUMNS)
        writer.writeheader()
        for row in rows:
            writer.writerow(row.as_csv_row())


def build_frontend_data(rows: list[NormalizedRow], source_files: list[str]) -> dict[str, Any]:
    offerings: dict[tuple[str, str, str], dict[str, Any]] = {}

    for row in rows:
        class_code = f"{row.subject_code} {row.catalog_number}".strip()
        key = (class_code, row.instructor_name, row.term_code)

        if key not in offerings:
            offerings[key] = {
                "class_code": class_code,
                "course_titles": Counter(),
                "instructor_name": row.instructor_name,
                "term_code": row.term_code,
                "term_label": row.term_label,
                "grade_counts": defaultdict(int),
                "sections": set(),
            }

        offering = offerings[key]
        offering["course_titles"][row.course_title] += row.grade_count
        offering["grade_counts"][row.grade_code] += row.grade_count
        offering["sections"].add(row.section_number)

    summarized_offerings: list[dict[str, Any]] = []
    for offering in offerings.values():
        grade_counts = dict(sorted(offering["grade_counts"].items()))
        total_count = sum(grade_counts.values())
        fail_count = sum(
            count for grade, count in grade_counts.items() if grade in FAIL_GRADES
        )
        low_count = sum(
            count for grade, count in grade_counts.items() if grade in LOW_GRADES
        )
        high_count = sum(
            count for grade, count in grade_counts.items() if grade in HIGH_GRADES
        )

        letter_count = sum(
            count for grade, count in grade_counts.items() if grade in GRADE_POINTS
        )
        grade_points = sum(
            GRADE_POINTS[grade] * count
            for grade, count in grade_counts.items()
            if grade in GRADE_POINTS
        )

        course_title = ""
        if offering["course_titles"]:
            course_title = offering["course_titles"].most_common(1)[0][0]

        summarized_offerings.append(
            {
                "class_code": offering["class_code"],
                "course_title": course_title,
                "instructor_name": offering["instructor_name"],
                "term_code": offering["term_code"],
                "term_label": offering["term_label"],
                "sections": sorted(offering["sections"]),
                "grade_counts": grade_counts,
                "total_count": total_count,
                "fail_count": fail_count,
                "fail_rate": round(as_rate(fail_count, total_count), 6),
                "left_skew_score": round(as_rate(low_count - high_count, total_count), 6),
                "mean_gpa": round(as_rate(grade_points, letter_count), 3)
                if letter_count
                else None,
            }
        )

    min_students_for_ranking = 25
    rankable = [
        item for item in summarized_offerings if item["total_count"] >= min_students_for_ranking
    ]

    top_fail = sorted(rankable, key=offering_sort_key)[:50]
    top_left_skew = sorted(
        rankable,
        key=lambda item: (
            -item["left_skew_score"],
            -item["fail_rate"],
            -item["total_count"],
            item["class_code"],
        ),
    )[:50]
    top_low_gpa = sorted(
        [item for item in rankable if item["mean_gpa"] is not None],
        key=lambda item: (
            item["mean_gpa"],
            -item["total_count"],
            item["class_code"],
            item["instructor_name"],
            item["term_code"],
        ),
    )[:50]

    class_buckets: dict[str, dict[str, Any]] = {}
    for item in summarized_offerings:
        class_code = item["class_code"]
        bucket = class_buckets.setdefault(
            class_code,
            {
                "class_code": class_code,
                "titles": Counter(),
                "professors": defaultdict(list),
            },
        )
        bucket["titles"][item["course_title"]] += item["total_count"]
        bucket["professors"][item["instructor_name"]].append(item)

    classes_payload: list[dict[str, Any]] = []
    for class_code in sorted(class_buckets):
        bucket = class_buckets[class_code]
        title = bucket["titles"].most_common(1)[0][0] if bucket["titles"] else ""

        professors_payload = []
        for professor in sorted(bucket["professors"]):
            terms = sorted(
                bucket["professors"][professor],
                key=lambda item: term_recency_key(item["term_code"]),
                reverse=True,
            )
            professors_payload.append({"name": professor, "terms": terms})

        classes_payload.append(
            {
                "class_code": class_code,
                "title": title,
                "professors": professors_payload,
            }
        )

    return {
        "generated_at": datetime.now(timezone.utc).isoformat(),
        "source_files": source_files,
        "metrics": {
            "fail_grades": sorted(FAIL_GRADES),
            "left_skew_low_bucket": sorted(LOW_GRADES),
            "left_skew_high_bucket": sorted(HIGH_GRADES),
            "minimum_students_for_ranking": min_students_for_ranking,
        },
        "top_fail": top_fail,
        "top_left_skew": top_left_skew,
        "top_low_gpa": top_low_gpa,
        "classes": classes_payload,
    }


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--root",
        default=str(ROOT),
        help="Project root (defaults to script parent).",
    )
    args = parser.parse_args()

    project_root = Path(args.root).resolve()
    raw_files = sorted(project_root.glob(RAW_CSV_GLOB))
    if not raw_files:
        raise SystemExit(f"No source CSV files found with pattern: {RAW_CSV_GLOB}")

    normalized_dir = project_root / "data" / "normalized"
    merged_normalized = normalized_dir / "all_classes_normalized.csv"
    frontend_data_path = project_root / "frontend" / "app_data.json"

    all_rows: list[NormalizedRow] = []
    source_names: list[str] = []

    for csv_path in raw_files:
        source_names.append(csv_path.name)
        with csv_path.open("r", encoding="utf-8-sig", newline="") as fp:
            reader = csv.DictReader(fp)
            rows = [normalize_row(row, csv_path.name) for row in reader]

        output_path = normalized_dir / f"{csv_path.stem}_normalized.csv"
        write_normalized_csv(output_path, rows)
        all_rows.extend(rows)

    all_rows.sort(
        key=lambda row: (
            row.term_code,
            row.subject_code,
            row.catalog_number,
            row.section_number,
            row.instructor_name,
            row.grade_code,
        )
    )
    write_normalized_csv(merged_normalized, all_rows)

    frontend_data = build_frontend_data(all_rows, source_names)
    frontend_data_path.parent.mkdir(parents=True, exist_ok=True)
    with frontend_data_path.open("w", encoding="utf-8") as fp:
        json.dump(frontend_data, fp, indent=2)

    print(f"Normalized {len(raw_files)} files into {normalized_dir}")
    print(f"Wrote merged normalized CSV: {merged_normalized}")
    print(f"Wrote frontend data JSON: {frontend_data_path}")


if __name__ == "__main__":
    main()
