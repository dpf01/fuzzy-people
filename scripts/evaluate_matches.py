#!/usr/bin/env python3
"""
Evaluate fuzzy-matching output against synthetic ground_truth.csv.
This script is strictly for offline testing on synthetic data;
scripts/fuzzy_match.R never reads ground_truth.csv.
"""

from __future__ import annotations

import argparse
import csv
import heapq
from pathlib import Path


def _infer_prefix(id_col: str, default: str) -> str:
    if id_col.endswith("_id") and len(id_col) > 3:
        return id_col[:-3]
    return default


def _format_dob(get_val) -> str:
    dob = get_val("dob")
    if dob:
        return dob
    ym = get_val("dob_year_month")
    if ym:
        return ym
    y = get_val("dob_year")
    m = get_val("dob_month")
    if y and m:
        return f"{y}-{m}"
    if y:
        return y
    if m:
        return f"??-{m}"
    return "-"


def _parse_int(val: str) -> int | None:
    val = val.strip()
    if not val:
        return None
    try:
        return int(val)
    except ValueError:
        return None


def _extract_dob_ym(rec: dict[str, str]) -> tuple[int | None, int | None]:
    y: int | None = None
    m: int | None = None
    dob = rec.get("dob", "").strip()
    if dob:
        parts = dob.split("-")
        if len(parts) >= 1:
            y = _parse_int(parts[0])
        if len(parts) >= 2:
            m = _parse_int(parts[1])
    ym = rec.get("dob_year_month", "").strip()
    if ym and (y is None or m is None):
        parts = ym.split("-")
        if y is None and len(parts) >= 1:
            y = _parse_int(parts[0])
        if m is None and len(parts) >= 2:
            m = _parse_int(parts[1])
    if y is None:
        y = _parse_int(rec.get("dob_year", ""))
    if m is None:
        m = _parse_int(rec.get("dob_month", ""))
    return y, m


def _has_comparable_ssn_or_dob(d2_rec: dict[str, str], d1_rec: dict[str, str]) -> bool:
    if d2_rec.get("ssn", "").strip() and d1_rec.get("ssn", "").strip():
        return True
    y2, m2 = _extract_dob_ym(d2_rec)
    y1, m1 = _extract_dob_ym(d1_rec)
    return (y2 is not None and y1 is not None) or (m2 is not None and m1 is not None)


def _has_person_schema(rec: dict[str, str]) -> bool:
    return any(k in rec for k in ("ssn", "dob", "dob_year", "dob_month", "dob_year_month"))


def _load_records_by_id(path: Path | None, needed_ids: set[int], id_col: str = "id") -> dict[int, dict[str, str]]:
    if path is None or not needed_ids or not path.exists():
        return {}
    records: dict[int, dict[str, str]] = {}
    with open(path, encoding="utf-8") as f:
        reader = csv.DictReader(f)
        if not reader.fieldnames or id_col not in reader.fieldnames:
            return {}
        for r in reader:
            rec_id = int(r[id_col])
            if rec_id in needed_ids:
                records[rec_id] = r
                if len(records) == len(needed_ids):
                    break
    return records


def _format_pair_details(
    row: dict[str, str] | None,
    d2_prefix: str,
    d1_prefix: str,
    d2_rec: dict[str, str] | None = None,
    d1_rec: dict[str, str] | None = None,
) -> str:
    def get2(field: str) -> str:
        if row is not None:
            v = row.get(f"{d2_prefix}_{field}", "")
            if v:
                return v
        if d2_rec is not None:
            return d2_rec.get(field, "")
        return ""

    def get1(field: str) -> str:
        if row is not None:
            v = row.get(f"{d1_prefix}_{field}", "")
            if v:
                return v
        if d1_rec is not None:
            return d1_rec.get(field, "")
        return ""

    has_person_fields = any(
        bool(fn(k))
        for fn in (get2, get1)
        for k in ("first_name", "last_name", "ssn", "dob", "dob_year", "dob_month", "dob_year_month")
    )

    parts: list[str] = []
    if has_person_fields:
        fn2, fn1 = get2("first_name") or "-", get1("first_name") or "-"
        ln2, ln1 = get2("last_name") or "-", get1("last_name") or "-"
        ssn2, ssn1 = get2("ssn") or "-", get1("ssn") or "-"
        dob2, dob1 = _format_dob(get2), _format_dob(get1)

        if row is not None:
            s_fn = row.get("score_first_name", "")
            s_ln = row.get("score_last_name", "")
            s_ssn = row.get("score_ssn", "")
            s_dob = row.get("score_dob", "")
            dob_det = row.get("dob_match_detail", "")

            parts.append(f"fn: {fn2} vs {fn1}" + (f" ({s_fn})" if s_fn else ""))
            parts.append(f"ln: {ln2} vs {ln1}" + (f" ({s_ln})" if s_ln else ""))
            parts.append(f"ssn: {ssn2} vs {ssn1}" + (f" ({s_ssn})" if s_ssn else ""))
            dob_extra = ", ".join(x for x in (s_dob, dob_det) if x)
            parts.append(f"dob: {dob2} vs {dob1}" + (f" ({dob_extra})" if dob_extra else ""))

            rarity = row.get("name_rarity_score", "")
            if rarity:
                parts.append(f"rarity={rarity}")
            suf = row.get("suffix_conflict", "")
            if suf and suf.upper() != "FALSE":
                parts.append(f"suffix_conflict={suf}")
        else:
            parts.append(f"fn: {fn2} vs {fn1}")
            parts.append(f"ln: {ln2} vs {ln1}")
            parts.append(f"ssn: {ssn2} vs {ssn1}")
            parts.append(f"dob: {dob2} vs {dob1}")
    elif row is not None:
        score_cols = [
            f"{k}={v}" for k, v in row.items()
            if k.startswith("score_") and k != "score_gap_to_second" and v
        ]
        if score_cols:
            parts.append(" ".join(score_cols))
    elif d2_rec is not None and d1_rec is not None:
        common = [k for k in d2_rec if k != "id" and k in d1_rec]
        for k in common[:5]:
            parts.append(f"{k}: {d2_rec[k] or '-'} vs {d1_rec[k] or '-'}")

    return " | ".join(parts)


def evaluate(
    matches_path: Path,
    gt_path: Path,
    d2_col: str,
    d1_col: str,
    dataset1_path: Path | None = None,
    dataset2_path: Path | None = None,
    top_n: int = 15,
    exclude_name_only: bool = True,
) -> None:
    with open(gt_path, encoding="utf-8") as f:
        gt = {(int(r["dataset2_id"]), int(r["dataset1_id"])) for r in csv.DictReader(f)}

    d2_prefix = _infer_prefix(d2_col, "d2")
    d1_prefix = _infer_prefix(d1_col, "d1")

    resolved_d1 = dataset1_path if dataset1_path is not None else gt_path.parent / "dataset1.csv"
    resolved_d2 = dataset2_path if dataset2_path is not None else gt_path.parent / "dataset2.csv"

    d1_gt_records: dict[int, dict[str, str]] = {}
    d2_gt_records: dict[int, dict[str, str]] = {}
    eval_gt = set(gt)
    name_only_gt: set[tuple[int, int]] = set()

    if exclude_name_only and gt and resolved_d1.exists() and resolved_d2.exists():
        gt_d2_ids = {p[0] for p in gt}
        gt_d1_ids = {p[1] for p in gt}
        d2_gt_records = _load_records_by_id(resolved_d2, gt_d2_ids)
        d1_gt_records = _load_records_by_id(resolved_d1, gt_d1_ids)
        if d2_gt_records and d1_gt_records:
            sample2 = next(iter(d2_gt_records.values()))
            sample1 = next(iter(d1_gt_records.values()))
            if _has_person_schema(sample2) and _has_person_schema(sample1):
                eval_gt = set()
                for pair in gt:
                    r2 = d2_gt_records.get(pair[0])
                    r1 = d1_gt_records.get(pair[1])
                    if r2 is not None and r1 is not None and not _has_comparable_ssn_or_dob(r2, r1):
                        name_only_gt.add(pair)
                    else:
                        eval_gt.add(pair)

    # Track (score, is_any_gt_tp, is_eval_gt_tp) for top-1 rows
    top1_scores: list[tuple[float, bool, bool]] = []
    any_rank_eval_hits = 0
    any_rank_name_only_hits = 0
    total_rows = 0
    total_top1_fp = 0

    fp_heap: list[tuple[float, int, int, int, dict[str, str]]] = []
    scored_eval_gt: dict[tuple[int, int], tuple[float, int, dict[str, str]]] = {}

    with open(matches_path, encoding="utf-8") as f:
        for idx, r in enumerate(csv.DictReader(f)):
            total_rows += 1
            d2_id = int(r[d2_col])
            d1_id = int(r[d1_col])
            pair = (d2_id, d1_id)
            score = float(r["weighted_score"])
            rank = int(r["candidate_rank"])
            in_eval_gt = pair in eval_gt
            in_name_only_gt = pair in name_only_gt
            is_tp = in_eval_gt or in_name_only_gt
            if in_eval_gt:
                any_rank_eval_hits += 1
                prev = scored_eval_gt.get(pair)
                if prev is None or score > prev[0]:
                    scored_eval_gt[pair] = (score, rank, r)
            elif in_name_only_gt:
                any_rank_name_only_hits += 1
            if rank == 1:
                top1_scores.append((score, is_tp, in_eval_gt))
                if not is_tp:
                    total_top1_fp += 1
                    if top_n > 0:
                        item = (score, -d2_id, -d1_id, -idx, r)
                        if len(fp_heap) < top_n:
                            heapq.heappush(fp_heap, item)
                        elif item > fp_heap[0]:
                            heapq.heapreplace(fp_heap, item)

    total_gt = len(gt)
    total_eval_gt = len(eval_gt)
    top1_tp = sum(1 for _, tp, _ in top1_scores if tp)
    top1_eval_tp = sum(1 for _, _, eval_tp in top1_scores if eval_tp)
    top1_name_only_tp = top1_tp - top1_eval_tp
    top1_count = len(top1_scores)
    displaced_rank_gt = sum(1 for _, rank, _ in scored_eval_gt.values() if rank > 1)
    unscored_pairs = sorted(eval_gt - scored_eval_gt.keys())
    prec_str = f"{top1_tp/top1_count:.1%}" if top1_count else "n/a"
    rec_str = f"{top1_eval_tp/total_eval_gt:.1%}" if total_eval_gt else "n/a"
    topk_str = f"{any_rank_eval_hits/total_eval_gt:.1%}" if total_eval_gt else "n/a"

    print(f"Matches file: {matches_path}")
    if name_only_gt:
        print(
            f"Ground truth: {gt_path} ({total_gt:,} true pairs: "
            f"{total_eval_gt:,} with comparable SSN/DOB, {len(name_only_gt):,} name-only excluded)"
        )
    else:
        print(f"Ground truth: {gt_path} ({total_gt:,} true pairs)")
    print(f"Output rows : {total_rows:,} | Top-1 rows: {top1_count:,}")
    extra_tp_note = f" (+{top1_name_only_tp:,} name-only TP)" if top1_name_only_tp else ""
    print(
        f"Top-1 total : TP={top1_eval_tp:,}{extra_tp_note}, FP={top1_count-top1_tp:,} "
        f"(prec={prec_str}, recall={rec_str})"
    )
    print(f"Top-K recall: {any_rank_eval_hits:,}/{total_eval_gt:,} ({topk_str})")
    print(
        f"Matchable FN: {total_eval_gt - top1_eval_tp:,} missed at Top-1 "
        f"({displaced_rank_gt:,} displaced rank>1, {len(unscored_pairs):,} unscored)"
    )
    if name_only_gt:
        print(
            f"Name-only GT: {len(name_only_gt):,} pairs with neither comparable SSN nor comparable DOB "
            f"(excluded from recall & top-{top_n} FNs; {any_rank_name_only_hits:,} matched)"
        )
    print()

    print(
        f"{'Threshold':>10} {'Matched':>9} {'TP':>8} {'FP':>8} {'FN':>8} "
        f"{'Precision':>10} {'Recall':>8} {'F0.5':>7} {'Eff-N':>8} {'dFP/dTP':>8}"
    )
    print("-" * 94)
    prev_eval_tp: int | None = None
    prev_fp: int | None = None
    for thresh in [95, 92, 90, 88, 86, 85, 84, 82, 80, 75, 70, 65, 60, 55, 50, 45, 40, 35]:
        sub = [(tp, eval_tp) for sc, tp, eval_tp in top1_scores if sc >= thresh]
        if not sub:
            continue
        tp = sum(1 for x, _ in sub if x)
        eval_tp = sum(1 for _, ex in sub if ex)
        fp = len(sub) - tp
        fn = total_eval_gt - eval_tp
        prec = tp / len(sub)
        rec = eval_tp / total_eval_gt if total_eval_gt else 0.0
        f05 = (1.25 * prec * rec / (0.25 * prec + rec)) if (0.25 * prec + rec) > 0 else 0.0
        eff_n = round(prec * prec * len(sub))
        if prev_eval_tp is None or prev_fp is None:
            ratio_str = "-"
        else:
            dtp = eval_tp - prev_eval_tp
            dfp = fp - prev_fp
            if dtp == 0:
                ratio_str = "0.00" if dfp == 0 else "inf"
            else:
                ratio_str = f"{dfp / dtp:.2f}"
        print(
            f"{f'>= {thresh}%':>10} {len(sub):9,} {tp:8,} {fp:8,} {fn:8,} "
            f"{prec:9.1%} {rec:7.1%} {f05:6.1%} {eff_n:8,} {ratio_str:>8}"
        )
        prev_eval_tp = eval_tp
        prev_fp = fp
    print("  (Eff-N = Prec^2 * Matched; dFP/dTP = marginal FPs per added TP vs. previous threshold)")

    # Emit top-N false positive matches (top-1, highest-scoring)
    top_fps = sorted(fp_heap, key=lambda x: (-x[0], -x[1], -x[2]))
    print(f"\nTop {top_n} False Positives (top-1, highest-scoring; {total_top1_fp:,} total):")
    if not top_fps:
        print("  (none)")
    else:
        for i, (score, neg_d2, neg_d1, _, row) in enumerate(top_fps, 1):
            d2_id, d1_id = -neg_d2, -neg_d1
            details = _format_pair_details(row, d2_prefix, d1_prefix)
            line = f"{i:2d}. d2={d2_id:<6} d1={d1_id:<8} score={score:5.1f}%"
            if details:
                line += f" | {details}"
            print(line)

    # Emit top-N false negative matches (not even scored first, then lowest-scoring)
    fn_entries: list[tuple[int, int, float | None, int | None, dict[str, str] | None]] = [
        (d2_id, d1_id, None, None, None) for d2_id, d1_id in unscored_pairs[:top_n]
    ]
    if len(fn_entries) < top_n:
        rem = top_n - len(fn_entries)
        scored_sorted = sorted(
            scored_eval_gt.items(),
            key=lambda kv: (kv[1][0], kv[1][1], kv[0][0], kv[0][1]),
        )
        for (d2_id, d1_id), (score, rank, row) in scored_sorted[:rem]:
            fn_entries.append((d2_id, d1_id, score, rank, row))

    needed_d2 = {
        d2_id for d2_id, _, _, _, row in fn_entries
        if d2_id not in d2_gt_records and (row is None or f"{d2_prefix}_first_name" not in row)
    }
    needed_d1 = {
        d1_id for _, d1_id, _, _, row in fn_entries
        if d1_id not in d1_gt_records and (row is None or f"{d1_prefix}_first_name" not in row)
    }
    d2_records = d2_gt_records if not needed_d2 else {**d2_gt_records, **_load_records_by_id(resolved_d2, needed_d2)}
    d1_records = d1_gt_records if not needed_d1 else {**d1_gt_records, **_load_records_by_id(resolved_d1, needed_d1)}

    excluded_note = f"; {len(name_only_gt):,} name-only excluded" if name_only_gt else ""
    gt_label = "matchable GT" if name_only_gt else "GT"
    print(
        f"\nTop {top_n} False Negatives "
        f"(unscored first, then lowest-scoring; {len(unscored_pairs):,} unscored / {total_eval_gt:,} {gt_label}{excluded_note}):"
    )
    if not fn_entries:
        print("  (none)")
    else:
        for i, (d2_id, d1_id, score, rank, row) in enumerate(fn_entries, 1):
            d2_rec = d2_records.get(d2_id)
            d1_rec = d1_records.get(d1_id)
            details = _format_pair_details(row, d2_prefix, d1_prefix, d2_rec=d2_rec, d1_rec=d1_rec)
            if score is None:
                status = "UNSCORED           "
            else:
                status = f"score={score:5.1f}% (rank={rank})"
            line = f"{i:2d}. d2={d2_id:<6} d1={d1_id:<8} {status}"
            if details:
                line += f" | {details}"
            print(line)


def main() -> None:
    parser = argparse.ArgumentParser(description="Evaluate match CSV against synthetic ground_truth.csv")
    parser.add_argument("--matches", type=Path, default=Path("output/ngo_matches.csv"))
    parser.add_argument("--ground-truth", type=Path, default=Path("data/ground_truth.csv"))
    parser.add_argument("--d2-col", type=str, default="d2_id")
    parser.add_argument("--d1-col", type=str, default="d1_id")
    parser.add_argument("--dataset1", type=Path, default=None, help="Optional dataset1 CSV for unscored FN details")
    parser.add_argument("--dataset2", type=Path, default=None, help="Optional dataset2 CSV for unscored FN details")
    parser.add_argument("--top-n", type=int, default=15, help="Number of FP and FN examples to emit (default: 15)")
    parser.add_argument(
        "--include-name-only",
        action="store_true",
        help="Include GT pairs with neither comparable SSN nor comparable DOB in recall and top-N FNs",
    )
    args = parser.parse_args()
    if args.dataset1 is not None and not args.dataset1.exists():
        parser.error(f"--dataset1 file not found: {args.dataset1}")
    if args.dataset2 is not None and not args.dataset2.exists():
        parser.error(f"--dataset2 file not found: {args.dataset2}")
    evaluate(
        args.matches,
        args.ground_truth,
        args.d2_col,
        args.d1_col,
        dataset1_path=args.dataset1,
        dataset2_path=args.dataset2,
        top_n=args.top_n,
        exclude_name_only=not args.include_name_only,
    )


if __name__ == "__main__":
    main()
