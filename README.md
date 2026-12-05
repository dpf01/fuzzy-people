# Fuzzy Entity Matching Utility (R)

A general-purpose, configuration-driven fuzzy-matching pipeline in R for linking records about individuals across datasets (or deduplicating within a single dataset) with data quality issues such as nicknames, multi-part names, accents, typos, missing SSNs, and partial dates of birth.

> **Offline & Privacy Guarantee:** All matching, blocking, scoring, and inspection-table generation run **100% locally and offline** in R (`scripts/fuzzy_match.R`). No records or sensitive fields are ever sent to an external service or LLM. You can safely share only your *column schema* (never real rows) with an LLM—or follow the reference below—to draft a YAML config file.

---

## Project Layout

```text
.
├── config/
│   ├── ngo_match.yaml            # Default NGO (d2) -> Reference (d1) matching config (1/10th scale)
│   ├── ngo_match_full.yaml       # Full-scale config (1.5M x 100k in data/full/)
│   ├── self_dedup_example.yaml   # Example intra-dataset deduplication config
│   └── nicknames.csv             # Editable cultural/diminutive nickname groups
├── R/
│   ├── blocking.R                # Multi-pass data.table blocking & batch indexing
│   └── normalize_and_score.R     # Normalization, pooled rarity, & vectorized scoring
├── scripts/
│   ├── generate_data.py          # Synthetic data generator (for testing only)
│   ├── fuzzy_match.R             # Main offline CLI matching script
│   └── evaluate_matches.py       # Standalone evaluation vs. synthetic ground_truth.csv
├── tests/
│   └── test_matching.R           # testthat unit test suite
├── data/                         # Generated or input CSVs (gitignored)
└── output/                       # Match tables & ambiguous review CSVs (gitignored)
```

---

## Quickstart

### 1. Generate synthetic test data (optional)

```bash
# 1/10th scale (150k x 10k) -> ./data/
.venv/bin/python scripts/generate_data.py

# Full scale (1.5M x 100k) -> ./data/full/
.venv/bin/python scripts/generate_data.py --n1 1500000 --n2 100000 --overlap 0.60 --seed 42 --out-dir data/full
```

### 2. Run fuzzy matching

```bash
# 1/10th scale (~11s)
Rscript scripts/fuzzy_match.R --config config/ngo_match.yaml

# Full scale 1.5M x 100k (~8.4 min in 1,000-row batches, ~2.8 GB RSS)
Rscript scripts/fuzzy_match.R --config config/ngo_match_full.yaml

# Suppress progress & summary output (prints no record data in either mode)
Rscript scripts/fuzzy_match.R --config config/ngo_match.yaml --quiet
```

This produces:
* `output/ngo_matches.csv` — All candidate matches ≥ `min_score_threshold`, sorted by `weighted_score` descending.
* `output/ngo_ambiguous_matches.csv` — Subset containing **only** ambiguous/competing records (all top-K candidates stacked consecutively per person) for rapid visual inspection.

### 3. Evaluate on synthetic data (optional)

```bash
python3 scripts/evaluate_matches.py --matches output/ngo_matches.csv --ground-truth data/ground_truth.csv
```

Reports precision, recall (excluding unmatchable name-only pairs that lack both comparable SSN and comparable DOB unless `--include-name-only` is passed), `F0.5`, `Eff-N` ($\text{Precision}^2 \times \text{Matched}$), marginal `dFP/dTP`, and emits the top 15 false positives and top 15 false negatives for error analysis.

### 4. Run unit tests

```bash
Rscript -e 'testthat::test_file("tests/test_matching.R")'
python3 -m unittest discover -s tests
```

---

## YAML Configuration Reference

A configuration file has six top-level sections: `mode`, `dataset1`/`dataset2`, `resources`, `fields`, `blocking`, `scoring`, and `output`.

### Minimal Starter Template

If you only need to match two new files (say `clients.csv` and `registry.csv` on name, phone, and zip):

```yaml
project_name: "clients_to_registry"
mode: "cross_dataset"

dataset1:
  name: "reg"
  path: "data/registry.csv"
  id_col: "id"
  char_cols: ["phone", "zip"]

dataset2:
  name: "cli"
  path: "data/clients.csv"
  id_col: "client_id"
  char_cols: ["tel", "postal_code"]

resources:
  nicknames_path: "config/nicknames.csv"

fields:
  - { name: "full_name", type: "person_full_name", d1_col: "name", d2_col: "full_name", weight: 0.40 }
  - { name: "phone", type: "phone", d1_col: "phone", d2_col: "tel", weight: 0.40 }
  - { name: "zip", type: "zip", d1_col: "zip", d2_col: "postal_code", weight: 0.20 }

blocking:
  max_bucket_size: 10000
  passes:
    - name: "phone_last4"
      keys: [{ field: "phone", transform: "last4" }]
    - name: "zip5_name_soundex"
      keys:
        - { field: "zip", transform: "zip5" }
        - { field: "full_name", transform: "token_soundex" }

scoring:
  min_score_threshold: 0.30
  top_k: 5

output:
  path: "output/matches.csv"
  ambiguous_path: "output/ambiguous_matches.csv"
  include_source_cols: true
```

---

### Full Option-by-Option Specification

#### 1. Top-level & Datasets

| Key | Required | Description |
|---|---|---|
| `project_name` | No | Descriptive label for the matching job. |
| `mode` | No | `"cross_dataset"` (default: match `dataset2` against `dataset1`) or `"self_dedup"` (deduplicate `dataset1` against itself; ignores `dataset2`, outputs unique unordered pairs `id_b < id_a`). |
| `dataset1` / `dataset2` | Yes (`dataset2` omitted in `self_dedup`) | Dataset input config (see below). |

Each `dataset1` / `dataset2` block supports:
* `name`: Prefix added to output columns (e.g., `d1`, `d2`, `ngo`, `reg`). In `self_dedup`, suffixes `_a` and `_b` are appended automatically.
* `path`: Path to UTF-8 CSV file.
* `id_col`: Column name containing the unique record ID (always read as character).
* `char_cols`: List of columns to force as character strings on load so leading zeros (e.g., SSNs `"045xxxxxx"`, ZIP codes `"02139"`, zero-padded months `"05"`) are never dropped.

#### 2. `resources`

* `nicknames_path`: Path to a two-column CSV (`group_id,name`) defining equivalent first names/nicknames/cross-lingual equivalents (e.g., `config/nicknames.csv`). Names can belong to multiple groups (e.g., `beto` belongs to both `alberto` and `roberto`).

#### 3. `fields`

List of logical fields to compare and weight. Each entry has:
* `name`: Output score column name (produces `score_<name>` in the result table).
* `type`: Comparison & normalization strategy (see table below).
* `d1_col` / `d2_col`: Column name in `dataset1` / `dataset2` (used by all types except `dob_composite`).
* `d1_cols` / `d2_cols`: Map of column names for `dob_composite`, supporting any subset of `{ dob, year, month, year_month }`.
* `weight`: Relative weight in the weighted average (recommended: weights sum to `1.0`).
* `identifying_strength`: Optional override (`0.0`–`1.0`) for how strongly a match on this non-name field corroborates identity (used by `common_name_penalty_weight`). When omitted, deduced automatically from `type` and `weight`: `ssn`/`exact` (`1.00`), `phone` (`0.90`), `dob_composite` (`0.85`, scaled continuously by granularity `eff^3`), `fuzzy_string` (`min(0.85, 0.35 + weight)`), `zip` (`0.25`).

Supported `type` values:

| `type` | Behavior |
|---|---|
| `person_first_name` | Transliterates accents (`Latin-ASCII`), strips generational suffixes (`Jr`/`Sr`/`II`/`III`/`IV`), compares full string + tokens + nicknames (`nicknames.csv`) + middle-name/initial matches while preventing 1-char Jaro-Winkler inflation. |
| `person_last_name` | Accents & suffix normalized; handles hyphenated/dual surnames, dropped second surnames, and middle names shifted into `last_name`. |
| `person_full_name` | Single full-name field matcher combining full Jaro-Winkler, first/last token similarity, and nickname equivalence. |
| `ssn` | Digits-only 9-char SSN; exact = `1.0`, 1 edit or adjacent transposition (`osa == 1`) = `0.90`, `osa == 2` = `0.55`, ≥3 edits = `0.0`. |
| `dob_composite` | Compares at the finest shared granularity across `(dob, year, month, year_month)`: `full_exact` (`eff=1.0`), `year_month_exact` (`eff=0.92`), `year_exact` (`eff=0.65`), `month_exact` (`eff=0.25`), swaps/off-by-1–2 typos, or explicit `mismatch` (`score=0.0`). |
| `phone` | Digits-only (strips leading US `1` if 11 digits); exact = `1.0`, `osa == 1` = `0.85`, last-7 exact = `0.75`, `osa == 2` = `0.50`, else `0.0`. |
| `zip` | 5-digit ZIP comparison (`exact = 1.0`, `osa == 1` = `0.70`, else `0.0`). |
| `fuzzy_string` | Normalized lowercase ASCII + Jaro-Winkler similarity (`p = 0.1`), suitable for street addresses, cities, or organizations. |
| `exact` | Normalized lowercase ASCII exact match (`1.0` or `0.0`). |

#### 4. `blocking`

Blocking prevents $O(N_1 \times N_2)$ all-pairs comparisons by indexing records into buckets on one or more keys and taking the union of candidate pairs across passes.

* `max_bucket_size` (default `10000`): Safety cap skipping any `dataset1` bucket larger than this count to prevent memory blowup on noisy values.
* `batch_size` (default `5000`): Number of `dataset2` query rows processed per blocking/scoring batch (bounds peak memory on large datasets without changing results).
* `passes`: List of blocking passes. Each pass has:
  * `name`: Label printed in run logs.
  * `only_when_d2_missing_dob_year`: Optional boolean (`false` default). When `true`, only runs the pass on `dataset2` rows where `dob_year` is missing (keeps month-only passes fast).
  * `keys`: List of `{ field: "<field_name>", transform: "<transform>" }`. When multiple keys are listed in one pass, they are combined with `AND` (`key1|key2`).

Supported `transform` values:

| `transform` | Produces |
|---|---|
| `exact` | Normalized field value |
| `prefix3`, `prefix4`, `prefix5` | First 3, 4, or 5 characters |
| `last4`, `last7` | Last 4 or 7 characters |
| `zip5` | First 5 digits |
| `soundex` | Soundex phonetic code of the cleaned string |
| `first_initial` | First character of the first token |
| `token_exact` | Each token (length ≥ 2) in `tok1`, `tok2`, `tok_last` |
| `token_soundex` | Soundex of each token in `tok1`, `tok2`, `tok_last` |
| `token_nickname_group` | Nickname group ID(s) from `nicknames.csv` for `tok1`, `tok2` |
| `dob_year`, `dob_month`, `dob_year_month` | Extracted DOB year (`YYYY`), month (`MM`), or `YYYY-MM` |
| `dob_year_pm1` | Matches `d2` birth year `y ± 1` against `d1` birth year `y` |

#### 5. `scoring`

Two scoring methods are supported via `scoring.method`:
* `"weighted"` *(default when `method` is omitted)*: Normalized weighted average across comparable fields with `completeness_bonus` and `common_name_penalty_weight`.
* `"bayesian"` *(used in `config/ngo_match.yaml` and `config/ngo_match_full.yaml`)*: Empirical **Fellegi–Sunter** log-likelihood ratio scoring. Prior odds scale with `expected_match_count / max(nrow(dataset1), 10000)` (accounting for reference-set collision rate), name fields use pooled empirical token frequencies (`u_freq`, including Soundex-group smoothing and single-char initial priors), SSN matches use pooled duplicate-adjusted ID frequency, and missing fields contribute `0` log-odds instead of renormalizing remaining weights upward.

| Key | Default | Description |
|---|---|---|
| `method` | `"weighted"` | `"weighted"` (legacy weighted average) or `"bayesian"` (empirical Fellegi–Sunter log-odds mapped via sigmoid). |
| `bayesian_temperature` | `3.0` | *(Bayesian)* Logistic temperature scaling `plogis(log_odds / T)` to spread posterior scores cleanly across `0`–`100%` for ranking and review cutoffs. |
| `expected_match_count` | `0.5` | *(Bayesian)* Expected matches per query row in `dataset1`, setting prior probability `expected_match_count / max(N1, 10000)`. |
| `suffix_conflict_llr` | `2.0` | *(Bayesian)* Log-odds penalty subtracted when generational suffixes conflict (`Jr.` vs `Sr.`). |
| `min_score_threshold` | `0.30` | Minimum `weighted_score` (`0.0`–`1.0`) required to include a pair in output. |
| `top_k` | `5` | Maximum candidate matches retained per `dataset2` record. |
| `completeness_bonus` | `0.20` | *(Weighted)* Scales score by `(1 - c) + c * (available_weight / total_weight)` so full-evidence matches rank above partial-evidence matches. |
| `suffix_conflict_penalty` | `0.10` | *(Weighted)* Subtracted from `weighted_score` when generational suffixes disagree (`Jr.` vs `Sr.`). |
| `common_name_penalty_weight` | `0.10` | *(Weighted)* Penalizes matches on very common names when non-name corroborating fields are missing or low-specificity. |
| `min_rows_for_rarity` | `500` | Minimum total pooled non-empty name tokens before empirical name-rarity / `u_freq` scoring activates (prevents distortion on tiny test datasets). |
| `ambiguity_score_threshold` | `0.75` | Threshold (`0.0`–`1.0`) used for `has_d1_conflict` and `has_competing_candidate`. |
| `ambiguity_gap_threshold` | `0.10` | Score gap (`0.0`–`1.0`) below which rank 1 vs rank 2 is flagged as competing (`has_competing_candidate`). |
| `require_any_comparable` | `[]` | List of logical field names (e.g., `["ssn", "dob"]`). Drops any candidate pair where **all** listed fields are non-comparable (prevents matching on name alone). |
| `enable_cross_boundary_name_boost` | `false` | If `true`, checks concatenated `first_name + last_name` similarity when token counts shift across the first/last boundary and a cross-boundary token matches (`>= 0.85`). |

#### 6. `output`

* `path`: Path to write the full sorted match CSV.
* `ambiguous_path`: Optional path to write only ambiguous/competing cases (all top-K candidates per flagged `dataset2` ID grouped consecutively).
* `include_source_cols`: `true`/`false` — whether to attach paired source columns side-by-side for visual inspection.

---

## Understanding the Output & Score Cutoffs

### Output Columns
* **Scores**: `weighted_score` (`0`–`100`%), `score_<field>` (`0`–`100`%, blank when missing/not comparable), `dob_match_detail`, `suffix_conflict`.
* **Ambiguity flags**:
  * `candidate_rank`: `1..K` for this `dataset2` record.
  * `d2_candidate_count`: Total qualifying matches ≥ `min_score_threshold` for this `dataset2` record.
  * `score_gap_to_second`: Points separating rank 1 and rank 2 for this `dataset2` record.
  * `has_competing_candidate`: `TRUE` when rank 2 is ≥ `88%` or within `ambiguity_gap_threshold` (`10` pts) of rank 1 (for rank 1 ≥ `min(65%, ambiguity_score_threshold)`).
  * `d1_strong_match_count` / `has_d1_conflict`: Counts how many `dataset2` records scored ≥ `ambiguity_score_threshold` against the same `dataset1` record.
  * `has_other_candidates`: `TRUE` if `d2_candidate_count > 1` or `d1_candidate_count > 1`.

### Benchmarks & Recommended Cutoffs (Bayesian Mode)

Recall below is measured against the **matchable** ground-truth subset (pairs with at least one comparable SSN or DOB component: `5,699 / 6,000` at 1/10th scale, `56,978 / 60,000` at full scale).

#### 1.5M × 100k Full-Scale Synthetic Benchmark (`config/ngo_match_full.yaml`)
* **Runtime & Memory:** **503.7s (~8.4 min)** scoring **104.3M candidate pairs** in 100 batches (`batch_size=1000`) at **2.7–2.8 GB RSS** (on a 6.3 GB RAM / 0 swap machine).
* **Top-5 candidate recall:** **52,642 / 56,978 (92.4%)**.
* **Key cutoffs:**
  * **≥ 85%:** **100.0% precision** (`38,577` TP, `0` FP, `67.7%` recall).
  * **≥ 65%:** **99.4% precision** (`43,358` TP, `275` FP, `76.1%` recall).
  * **≥ 60% (Peak `F0.5 = 93.9%`):** **98.5% precision** (`44,951` TP, `664` FP, `78.9%` recall, marginal `dFP/dTP = 0.24`).
  * **≥ 50% (Peak `Eff-N = 45,552`):** **95.4% precision** (`47,764` TP, `2,319` FP, `83.8%` recall, marginal `dFP/dTP = 0.75`).

#### 150k × 10k Sample Benchmark (`config/ngo_match.yaml`)
* **Runtime:** **11.4s** scoring **1.06M candidate pairs**; **Top-5 recall:** **5,648 / 5,699 (99.1%)**.
* **≥ 82%:** **100.0% precision** (`4,158` TP, `0` FP, `73.0%` recall).
* **≥ 60% (Peak `F0.5 = 96.4%`):** **98.5% precision** (`5,082` TP, `80` FP, `89.2%` recall).
* **≥ 50% (Peak `Eff-N = 5,094`):** **96.3% precision** (`5,291` TP, `205` FP, `92.8%` recall, `dFP/dTP = 0.79`).

#### Practical Cutoffs (`method: "bayesian"`, `bayesian_temperature: 3.0`)
* **≥ 60% – 65% (High-confidence / auto-accept zone):** 98.5%–99.4% precision even at 1.5M scale (`0` FPs at `>= 85%`).
* **50% – 60% (Visual inspection / power-maximizing zone):** `Eff-N` peaks around `50%` (`95.4%` precision at 1.5M scale); inspect competing cases via `output/ngo_ambiguous_matches.csv` (`ambiguity_score_threshold: 0.45`).
* **< 45% – 50% (Diminishing-returns zone):** Marginal `dFP/dTP` exceeds `1.0` (`1.27` at `>= 45%`, `2.21` at `>= 40%` on 1.5M scale).

---

## Performance & Scaling to Very Large Datasets (e.g., 50M Rows)

* **150k × 10k:** Runs in **~11 seconds** in memory.
* **1.5M × 100k:** Runs in **~8.4 minutes** using `batch_size: 1000` within **~2.8 GB RSS**.
* **50M rows (~6M unique people with heavy duplication):** Loading 50M rows + normalized token tables + all-pass candidate joins into R memory at once will exceed typical workstation RAM (32–64 GB), and uncollapsed duplicates amplify bucket sizes quadratically ($8.3^2 \approx 69\times$ more pairs in self-dedup). To scale this architecture to 50M rows offline:
  1. **Pre-collapse exact duplicates out-of-core** using `duckdb` (already installed in R) on normalized `(first_name, last_name, ssn, dob)` before fuzzy matching—shrinking 50M rows closer to the ~6M unique people, then re-expanding cluster IDs afterward.
  2. **Batch / partition execution:** Process `dataset2` (or `self_dedup` partitions) in chunks (e.g., 50k–100k query rows per batch, or partitioned by blocking prefix) and stream results directly to CSV/Parquet via `duckdb` or `nanoparquet`.
