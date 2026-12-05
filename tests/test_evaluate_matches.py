from __future__ import annotations

import contextlib
import csv
import io
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent / "scripts"))
import evaluate_matches


def _write_csv(path: Path, fieldnames: list[str], rows: list[list[object]]) -> None:
    with open(path, "w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f)
        writer.writerow(fieldnames)
        writer.writerows(rows)


class TestEvaluateMatches(unittest.TestCase):
    def test_top15_fp_and_fn_unscored_then_lowest_excluding_name_only(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            gt_path = tmp_dir / "ground_truth.csv"
            matches_path = tmp_dir / "matches.csv"
            d1_path = tmp_dir / "dataset1.csv"
            d2_path = tmp_dir / "dataset2.csv"

            # 22 GT pairs:
            # - pairs 1..2: name-only (neither SSN nor DOB comparable) -> excluded from recall & FN list
            #     pair 1: d2 has no ssn and no dob; d1 has ssn and full dob
            #     pair 2: d2 has month-only (05) and no ssn; d1 has year-only (1980) and no ssn
            # - pairs 3..7: unscored matchable pairs (comparable on dob month or year)
            # - pairs 8..22: scored matchable pairs with scores 50..64
            gt_rows = [[i, 1000 + i] for i in range(1, 23)]
            _write_csv(gt_path, ["dataset2_id", "dataset1_id"], gt_rows)

            d1_rows: list[list[object]] = []
            d2_rows: list[list[object]] = []
            for i in range(1, 23):
                if i == 1:
                    d1_rows.append([1000 + i, f"D1Fn{i}", f"D1Ln{i}", f"11100{i:04d}", "1980-01-01", "1980", "01", "1980-01"])
                    d2_rows.append([i, f"D2Fn{i}", f"D2Ln{i}", "", "", "", ""])
                elif i == 2:
                    d1_rows.append([1000 + i, f"D1Fn{i}", f"D1Ln{i}", "", "", "1980", "", ""])
                    d2_rows.append([i, f"D2Fn{i}", f"D2Ln{i}", "", "", "05", ""])
                else:
                    d1_rows.append([1000 + i, f"D1Fn{i}", f"D1Ln{i}", f"11100{i:04d}", "1980-05-01", "1980", "05", "1980-05"])
                    d2_rows.append([i, f"D2Fn{i}", f"D2Ln{i}", "", "", "05", ""])

            _write_csv(
                d1_path,
                ["id", "first_name", "last_name", "ssn", "dob", "dob_year", "dob_month", "dob_year_month"],
                d1_rows,
            )
            _write_csv(
                d2_path,
                ["id", "first_name", "last_name", "ssn", "dob_year", "dob_month", "dob_year_month"],
                d2_rows,
            )

            match_fields = [
                "d2_id", "d1_id", "weighted_score", "candidate_rank",
                "score_first_name", "score_last_name", "score_ssn", "score_dob", "dob_match_detail",
                "d2_first_name", "d1_first_name", "d2_last_name", "d1_last_name",
                "d2_ssn", "d1_ssn", "d2_dob_year", "d1_dob_year", "d2_dob_month", "d1_dob_month",
                "d2_dob_year_month", "d1_dob_year_month", "d1_dob",
            ]
            match_rows: list[list[object]] = []
            # Scored GT pairs 8..22 (15 pairs, scores 50..64)
            for idx_s, i in enumerate(range(8, 23)):
                score = 50 + idx_s  # 50..64
                rank = 2 if i == 8 else 1
                match_rows.append([
                    i, 1000 + i, score, rank,
                    80, 90, "", 100, "month_exact",
                    f"D2Fn{i}", f"D1Fn{i}", f"D2Ln{i}", f"D1Ln{i}",
                    "", f"11100{i:04d}", "", "1980", "05", "05", "", "1980-05", "1980-05-01",
                ])

            # 18 top-1 FPs with scores 71..88, plus 1 rank-2 FP with score 99.0 (should NOT appear)
            match_rows.append([
                8, 9999, 99.0, 2,
                100, 100, "", 100, "year_exact",
                "Rank2", "Rank2", "FP", "FP",
                "", "", "1980", "1980", "", "", "", "", "1980-01-01",
            ])
            for idx, j in enumerate(range(101, 119)):
                score = 71 + idx  # 71..88
                match_rows.append([
                    j, 2000 + j, score, 1,
                    100, 100, "", 100, "year_exact",
                    f"Fp2_{j}", f"Fp1_{j}", "Smith", "Smith",
                    "", "", "1990", "1990", "", "", "", "", "1990-01-01",
                ])

            _write_csv(matches_path, match_fields, match_rows)

            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                evaluate_matches.evaluate(matches_path, gt_path, "d2_id", "d1_id")
            out = buf.getvalue()

            # Recall denominator is 20 matchable pairs (22 total - 2 name-only); 14 rank-1 TPs -> 70.0%
            self.assertIn("22 true pairs: 20 with comparable SSN/DOB, 2 name-only excluded", out)
            self.assertIn("Top-1 total : TP=14, FP=18 (prec=43.8%, recall=70.0%)", out)
            self.assertIn("Top-K recall: 15/20 (75.0%)", out)
            self.assertIn("Matchable FN: 6 missed at Top-1 (1 displaced rank>1, 5 unscored)", out)
            self.assertIn("Name-only GT: 2 pairs with neither comparable SSN nor comparable DOB", out)
            self.assertIn("F0.5", out)
            self.assertIn("Eff-N", out)
            self.assertIn("dFP/dTP", out)

            # Check Top 15 False Positives: scores 88 down to 74, and rank-2 99.0 excluded
            fp_section = out.split("Top 15 False Positives")[1].split("Top 15 False Negatives")[0]
            self.assertNotIn("99.0%", fp_section)
            self.assertIn("d2=118", fp_section)
            self.assertIn("score= 88.0%", fp_section)
            self.assertIn("d2=104", fp_section)
            self.assertIn("score= 74.0%", fp_section)
            self.assertNotIn("d2=103", fp_section)

            # Check Top 15 False Negatives: pairs 1..2 excluded; pairs 3..7 unscored; pairs 8..17 lowest-scoring (50..59)
            fn_section = out.split("Top 15 False Negatives")[1]
            self.assertNotIn("d2=1 ", fn_section)
            self.assertNotIn("d2=2 ", fn_section)
            for i in range(3, 8):
                self.assertIn(f"d2={i:<6}", fn_section)
                self.assertIn(f"D2Fn{i} vs D1Fn{i}", fn_section)
                self.assertIn("??-05 vs 1980-05-01", fn_section)
            for idx_s, i in enumerate(range(8, 18)):
                self.assertIn(f"d2={i:<6}", fn_section)
                self.assertIn(f"score={50 + idx_s:5.1f}%", fn_section)
            self.assertNotIn("d2=18 ", fn_section)

            # With exclude_name_only=False, pairs 1 and 2 are included in recall & FN list
            buf_all = io.StringIO()
            with contextlib.redirect_stdout(buf_all):
                evaluate_matches.evaluate(matches_path, gt_path, "d2_id", "d1_id", exclude_name_only=False)
            out_all = buf_all.getvalue()
            self.assertIn("Top-K recall: 15/22 (68.2%)", out_all)
            fn_all = out_all.split("Top 15 False Negatives")[1]
            self.assertIn("d2=1 ", fn_all)
            self.assertIn("d2=2 ", fn_all)

    def test_missing_datasets_and_empty_results(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            gt_path = tmp_dir / "ground_truth.csv"
            matches_path = tmp_dir / "matches.csv"

            _write_csv(gt_path, ["dataset2_id", "dataset1_id"], [[1, 10], [2, 20]])
            _write_csv(
                matches_path,
                ["ngo_b_id", "ngo_a_id", "weighted_score", "candidate_rank"],
                [[1, 10, 99.0, 1]],
            )

            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                evaluate_matches.evaluate(matches_path, gt_path, "ngo_b_id", "ngo_a_id")
            out = buf.getvalue()

            self.assertIn("Top 15 False Positives (top-1, highest-scoring; 0 total):\n  (none)", out)
            self.assertIn("d2=2      d1=20       UNSCORED", out)
            self.assertIn("d2=1      d1=10       score= 99.0% (rank=1)", out)


if __name__ == "__main__":
    unittest.main()
