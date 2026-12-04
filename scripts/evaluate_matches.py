#!/usr/bin/env python3
"""
Evaluate fuzzy-matching output against synthetic ground_truth.csv.
This script is strictly for offline testing on synthetic data;
scripts/fuzzy_match.R never reads ground_truth.csv.
"""

from __future__ import annotations

import argparse
import csv
from pathlib import Path


def evaluate(matches_path: Path, gt_path: Path, d2_col: str, d1_col: str) -> None:
    with open(gt_path, encoding="utf-8") as f:
        gt = {(int(r["dataset2_id"]), int(r["dataset1_id"])) for r in csv.DictReader(f)}

    top1_scores: list[tuple[float, bool]] = []
    any_rank_hits = 0
    total_rows = 0

    with open(matches_path, encoding="utf-8") as f:
        for r in csv.DictReader(f):
            total_rows += 1
            pair = (int(r[d2_col]), int(r[d1_col]))
            is_tp = pair in gt
            if is_tp:
                any_rank_hits += 1
            if int(r["candidate_rank"]) == 1:
                top1_scores.append((float(r["weighted_score"]), is_tp))

    total_gt = len(gt)
    top1_tp = sum(1 for _, tp in top1_scores if tp)
    print(f"Matches file: {matches_path}")
    print(f"Ground truth: {gt_path} ({total_gt:,} true pairs)")
    print(f"Output rows : {total_rows:,} | Top-1 rows: {len(top1_scores):,}")
    print(f"Top-1 total : TP={top1_tp:,}, FP={len(top1_scores)-top1_tp:,} "
          f"(prec={top1_tp/len(top1_scores):.1%}, recall={top1_tp/total_gt:.1%})")
    print(f"Top-K recall: {any_rank_hits:,}/{total_gt:,} ({any_rank_hits/total_gt:.1%})\n")

    print(f"{'Threshold':>10} {'Matched':>9} {'TP':>8} {'FP':>8} {'Precision':>10} {'Recall':>10}")
    print("-" * 60)
    for thresh in [95, 92, 90, 88, 86, 85, 84, 82, 80, 75, 70]:
        sub = [tp for sc, tp in top1_scores if sc >= thresh]
        if not sub:
            continue
        tp = sum(1 for x in sub if x)
        fp = len(sub) - tp
        prec = tp / len(sub)
        rec = tp / total_gt
        print(f"{f'>= {thresh}%':>10} {len(sub):9,} {tp:8,} {fp:8,} {prec:9.1%} {rec:9.1%}")


def main() -> None:
    parser = argparse.ArgumentParser(description="Evaluate match CSV against synthetic ground_truth.csv")
    parser.add_argument("--matches", type=Path, default=Path("output/ngo_matches.csv"))
    parser.add_argument("--ground-truth", type=Path, default=Path("data/ground_truth.csv"))
    parser.add_argument("--d2-col", type=str, default="d2_id")
    parser.add_argument("--d1-col", type=str, default="d1_id")
    args = parser.parse_args()
    evaluate(args.matches, args.ground_truth, args.d2_col, args.d1_col)


if __name__ == "__main__":
    main()
