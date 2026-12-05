#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(data.table)
  library(stringi)
  library(stringdist)
  library(yaml)
})

# Resolve script directory so sourcing works from any working directory
get_repo_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    script_path <- normalizePath(sub("^--file=", "", file_arg[1L]), mustWork = FALSE)
    return(normalizePath(file.path(dirname(script_path), ".."), mustWork = FALSE))
  }
  normalizePath(".", mustWork = FALSE)
}

load_matching_modules <- function(repo_root = get_repo_root()) {
  norm_path <- file.path(repo_root, "R", "normalize_and_score.R")
  blk_path  <- file.path(repo_root, "R", "blocking.R")
  if (!file.exists(norm_path)) norm_path <- "R/normalize_and_score.R"
  if (!file.exists(blk_path))  blk_path  <- "R/blocking.R"
  source(norm_path, local = FALSE)
  source(blk_path, local = FALSE)
}

read_dataset_csv <- function(ds_cfg) {
  char_cols <- unique(c(ds_cfg$id_col, unlist(ds_cfg$char_cols)))
  char_cols <- char_cols[!is.null(char_cols) & nzchar(char_cols)]
  col_classes <- if (length(char_cols) > 0L) list(character = char_cols) else NULL
  fread(
    ds_cfg$path,
    colClasses = col_classes,
    encoding = "UTF-8",
    na.strings = c("", "NA"),
    data.table = TRUE
  )
}

score_candidate_batch <- function(
  cands,
  dt1,
  dt2,
  prep1,
  prep2,
  cfg,
  id1_col,
  id2_col,
  nthread = 1L
) {
  if (nrow(cands) == 0L) return(NULL)

  idx1 <- cands$d1_idx
  idx2 <- cands$d2_idx
  scoring_cfg <- cfg$scoring

  field_scores <- list()
  field_eff <- list()
  field_weights <- numeric(length(cfg$fields))
  names(field_weights) <- vapply(cfg$fields, function(f) f$name, character(1L))
  dob_detail <- NULL

  for (f in cfg$fields) {
    fname <- f$name
    ftype <- f$type
    field_weights[fname] <- as.numeric(f$weight)

    if (ftype == "person_first_name") {
      sc <- score_person_first_name_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, cfg$.nick_map, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "person_last_name") {
      sc <- score_person_last_name_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "person_full_name") {
      sc <- score_person_full_name_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, cfg$.nick_map, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "ssn") {
      sc <- score_ssn_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "dob_composite") {
      res <- score_dob_composite_vec(prep1[[fname]], prep2[[fname]], idx1, idx2)
      field_scores[[fname]] <- res$score
      field_eff[[fname]] <- res$eff_weight
      dob_detail <- res$detail
    } else if (ftype == "phone") {
      sc <- score_phone_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "zip") {
      sc <- score_zip_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "fuzzy_string") {
      sc <- score_fuzzy_string_vec(prep1[[fname]], prep2[[fname]], idx1, idx2, nthread = nthread)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    } else if (ftype == "exact") {
      sc <- score_exact_vec(prep1[[fname]], prep2[[fname]], idx1, idx2)
      field_scores[[fname]] <- sc
      field_eff[[fname]] <- ifelse(is.na(sc), 0.0, 1.0)
    }
  }

  fn_field <- NULL; ln_field <- NULL; full_name_field <- NULL
  for (f in cfg$fields) {
    if (f$type == "person_first_name" && is.null(fn_field)) fn_field <- f$name
    if (f$type == "person_last_name"  && is.null(ln_field)) ln_field <- f$name
    if (f$type == "person_full_name"  && is.null(full_name_field)) full_name_field <- f$name
  }

  # Optional cross-boundary name boost when first_name + last_name tokens shifted
  if (isTRUE(scoring_cfg$enable_cross_boundary_name_boost) && !is.null(fn_field) && !is.null(ln_field)) {
    fn_sc <- field_scores[[fn_field]]
    ln_sc <- field_scores[[ln_field]]
    check_idx <- which(!is.na(fn_sc) & !is.na(ln_sc) & (fn_sc < 0.96 | ln_sc < 0.96))
    if (length(check_idx) > 0L) {
      full1 <- paste(prep1[[fn_field]]$clean[idx1[check_idx]], prep1[[ln_field]]$clean[idx1[check_idx]])
      full2 <- paste(prep2[[fn_field]]$clean[idx2[check_idx]], prep2[[ln_field]]$clean[idx2[check_idx]])
      exact_full <- (full1 == full2)
      if (any(exact_full)) {
        ei <- check_idx[exact_full]
        field_scores[[fn_field]][ei] <- pmax(field_scores[[fn_field]][ei], 0.96)
        field_scores[[ln_field]][ei] <- pmax(field_scores[[ln_field]][ei], 0.96)
      }
      rem_cb <- which(!exact_full)
      if (length(rem_cb) > 0L) {
        ri <- check_idx[rem_cb]
        # Require an actual cross-boundary token match (e.g., middle/second first-name token
        # matching first token of last_name, or vice versa) so normal first-name matches with
        # completely unrelated last names are never boosted by prefix Jaro-Winkler.
        has_shift <- (prep1[[fn_field]]$n_tok[idx1[ri]] != prep2[[fn_field]]$n_tok[idx2[ri]]) |
          (prep1[[ln_field]]$n_tok[idx1[ri]] != prep2[[ln_field]]$n_tok[idx2[ri]])
        if (any(has_shift)) {
          si <- which(has_shift)
          r_si <- ri[si]
          c1_a <- prep1[[fn_field]]$tok_last[idx1[r_si]]; c1_b <- prep2[[ln_field]]$tok1[idx2[r_si]]
          c2_a <- prep2[[fn_field]]$tok_last[idx2[r_si]]; c2_b <- prep1[[ln_field]]$tok1[idx1[r_si]]
          cross_sim1 <- ifelse(
            prep1[[fn_field]]$n_tok[idx1[r_si]] > 1L & nchar(c1_a) >= 2L & nchar(c1_b) >= 2L,
            stringsim(c1_a, c1_b, method = "jw", p = 0.1, nthread = nthread),
            0.0
          )
          cross_sim2 <- ifelse(
            prep2[[fn_field]]$n_tok[idx2[r_si]] > 1L & nchar(c2_a) >= 2L & nchar(c2_b) >= 2L,
            stringsim(c2_a, c2_b, method = "jw", p = 0.1, nthread = nthread),
            0.0
          )
          shifted <- which(pmax(cross_sim1, cross_sim2) >= 0.85)
          if (length(shifted) > 0L) {
            sh_pos <- rem_cb[si[shifted]]
            jw_full <- stringsim(full1[sh_pos], full2[sh_pos], method = "jw", p = 0.1, nthread = nthread)
            high <- which(jw_full >= 0.90)
            if (length(high) > 0L) {
              hi <- check_idx[sh_pos[high]]
              boost_val <- pmin(0.92, jw_full[high] * 0.95)
              field_scores[[fn_field]][hi] <- pmax(field_scores[[fn_field]][hi], boost_val)
              field_scores[[ln_field]][hi] <- pmax(field_scores[[ln_field]][hi], boost_val)
            }
          }
        }
      }
    }
  }

  # Hard rule: require at least one comparable corroborating field
  req_fields <- unlist(scoring_cfg$require_any_comparable)
  if (length(req_fields) > 0L) {
    has_req <- rep(FALSE, length(idx1))
    for (rf in req_fields) {
      if (!is.null(field_scores[[rf]])) {
        has_req <- has_req | !is.na(field_scores[[rf]])
      }
    }
    keep_req <- which(has_req)
    if (length(keep_req) == 0L) return(NULL)
    idx1 <- idx1[keep_req]
    idx2 <- idx2[keep_req]
    for (nm in names(field_scores)) {
      field_scores[[nm]] <- field_scores[[nm]][keep_req]
      field_eff[[nm]] <- field_eff[[nm]][keep_req]
    }
    if (!is.null(dob_detail)) dob_detail <- dob_detail[keep_req]
  }

  # Suffix conflict check across person name fields
  suffix_conflict <- rep(FALSE, length(idx1))
  if (!is.null(fn_field) || !is.null(ln_field)) {
    suf1 <- rep("", length(idx1))
    suf2 <- rep("", length(idx1))
    if (!is.null(ln_field)) {
      suf1 <- prep1[[ln_field]]$suffix[idx1]
      suf2 <- prep2[[ln_field]]$suffix[idx2]
    }
    if (!is.null(fn_field)) {
      fn_s1 <- prep1[[fn_field]]$suffix[idx1]
      fn_s2 <- prep2[[fn_field]]$suffix[idx2]
      suf1 <- ifelse(nzchar(suf1), suf1, fn_s1)
      suf2 <- ifelse(nzchar(suf2), suf2, fn_s2)
    }
    suffix_conflict <- nzchar(suf1) & nzchar(suf2) & (suf1 != suf2)
  }

  # Symmetric pooled name rarity (0 = ultra-common, 1 = rare)
  name_rarity <- rep(NA_real_, length(idx1))
  if (!is.null(fn_field) && !is.null(ln_field)) {
    r_fn <- pmin(prep1[[fn_field]]$rarity[idx1], prep2[[fn_field]]$rarity[idx2])
    r_ln <- pmin(prep1[[ln_field]]$rarity[idx1], prep2[[ln_field]]$rarity[idx2])
    name_rarity <- 0.5 * r_fn + 0.5 * r_ln
  } else if (!is.null(full_name_field)) {
    name_rarity <- pmin(prep1[[full_name_field]]$rarity[idx1], prep2[[full_name_field]]$rarity[idx2])
  }

  scoring_method <- if (!is.null(scoring_cfg$method)) {
    tolower(as.character(scoring_cfg$method))
  } else {
    "weighted"
  }
  if (scoring_method == "bayesian") {
    weighted_score <- compute_bayesian_weighted_scores(
      fields_cfg = cfg$fields,
      field_scores = field_scores,
      field_eff = field_eff,
      prep1 = prep1,
      prep2 = prep2,
      idx1 = idx1,
      idx2 = idx2,
      dob_detail = dob_detail,
      suffix_conflict = suffix_conflict,
      n1_total = nrow(dt1),
      scoring_cfg = scoring_cfg
    )
  } else {
    # Legacy heuristic weighted score with renormalization + completeness bonus
    num <- rep(0.0, length(idx1))
    den <- rep(0.0, length(idx1))
    total_weight <- sum(field_weights)

    for (fname in names(field_scores)) {
      w <- field_weights[fname]
      sc <- field_scores[[fname]]
      eff <- field_eff[[fname]]
      valid <- !is.na(sc) & eff > 0.0
      if (any(valid)) {
        num[valid] <- num[valid] + w * eff[valid] * sc[valid]
        den[valid] <- den[valid] + w * eff[valid]
      }
    }

    raw_weighted <- ifelse(den > 0.0, num / den, 0.0)
    completeness <- if (total_weight > 0.0) pmin(1.0, den / total_weight) else 1.0
    c_bonus <- if (!is.null(scoring_cfg$completeness_bonus)) as.numeric(scoring_cfg$completeness_bonus) else 0.20
    suf_pen <- if (!is.null(scoring_cfg$suffix_conflict_penalty)) as.numeric(scoring_cfg$suffix_conflict_penalty) else 0.10
    common_pen_w <- if (!is.null(scoring_cfg$common_name_penalty_weight)) as.numeric(scoring_cfg$common_name_penalty_weight) else 0.10

    # Schema-agnostic non-name corroboration strength (noisy-OR across all non-name fields)
    non_name_strength <- compute_non_name_corroboration(cfg$fields, field_scores, field_eff, length(idx1))
    common_pen <- ifelse(!is.na(name_rarity), common_pen_w * (1.0 - name_rarity) * (1.0 - non_name_strength), 0.0)

    weighted_score <- raw_weighted * ((1.0 - c_bonus) + c_bonus * completeness)
    weighted_score <- pmax(0.0, weighted_score - ifelse(suffix_conflict, suf_pen, 0.0) - common_pen)
  }

  # Filter by threshold
  min_thresh <- if (!is.null(scoring_cfg$min_score_threshold)) as.numeric(scoring_cfg$min_score_threshold) else 0.30
  keep_sc <- which(weighted_score >= min_thresh)
  if (length(keep_sc) == 0L) return(NULL)

  idx1 <- idx1[keep_sc]
  idx2 <- idx2[keep_sc]
  weighted_score <- weighted_score[keep_sc]
  suffix_conflict <- suffix_conflict[keep_sc]
  name_rarity <- name_rarity[keep_sc]
  if (!is.null(dob_detail)) dob_detail <- dob_detail[keep_sc]
  for (nm in names(field_scores)) {
    field_scores[[nm]] <- field_scores[[nm]][keep_sc]
  }

  res <- data.table(
    d2_idx = idx2,
    d1_idx = idx1,
    d2_id = dt2[[id2_col]][idx2],
    d1_id = dt1[[id1_col]][idx1],
    weighted_score_raw = weighted_score,
    weighted_score = round(weighted_score * 100.0, 1),
    name_rarity_score = round(name_rarity * 100.0, 1),
    suffix_conflict = suffix_conflict
  )
  for (fname in names(field_scores)) {
    res[, paste0("score_", fname) := round(field_scores[[fname]] * 100.0, 1)]
  }
  if (!is.null(dob_detail)) {
    res[, dob_match_detail := dob_detail]
  }

  top_k <- if (!is.null(scoring_cfg$top_k)) as.integer(scoring_cfg$top_k) else 5L
  amb_thresh <- if (!is.null(scoring_cfg$ambiguity_score_threshold)) as.numeric(scoring_cfg$ambiguity_score_threshold) * 100.0 else 75.0
  amb_gap <- if (!is.null(scoring_cfg$ambiguity_gap_threshold)) as.numeric(scoring_cfg$ambiguity_gap_threshold) * 100.0 else 10.0

  setorder(res, d2_idx, -weighted_score_raw, d1_idx)
  res[, candidate_rank := seq_len(.N), by = d2_idx]
  res[, d2_candidate_count := .N, by = d2_idx]
  res[, score_gap_to_second := if (.N >= 2L) round(weighted_score[1L] - weighted_score[2L], 1) else NA_real_, by = d2_idx]
  res[, has_competing_candidate := if (.N >= 2L) {
    (weighted_score[2L] >= amb_thresh & (weighted_score[1L] - weighted_score[2L]) <= amb_gap) |
      weighted_score[2L] >= 88.0 |
      (weighted_score[1L] >= min(65.0, amb_thresh) & (weighted_score[1L] - weighted_score[2L]) <= amb_gap)
  } else FALSE, by = d2_idx]

  res <- res[candidate_rank <= top_k]
  res[, d2_top_score := weighted_score[1L], by = d2_idx]
  res
}

run_fuzzy_match <- function(cfg, verbose = TRUE, nthread = min(4L, parallel::detectCores(logical = TRUE))) {
  if (is.na(nthread) || nthread < 1L) nthread <- 1L
  old_dt_threads <- data.table::getDTthreads()
  data.table::setDTthreads(nthread)
  on.exit(data.table::setDTthreads(old_dt_threads), add = TRUE)
  t0 <- proc.time()[["elapsed"]]

  mode <- if (!is.null(cfg$mode)) cfg$mode else "cross_dataset"
  if (!mode %chin% c("cross_dataset", "self_dedup")) {
    stop("Invalid mode: ", mode, " (expected 'cross_dataset' or 'self_dedup')")
  }

  # Load nickname map
  nick_path <- if (!is.null(cfg$resources$nicknames_path)) cfg$resources$nicknames_path else ""
  cfg$.nick_map <- load_nickname_map(nick_path)

  # Read datasets
  if (verbose) { cat("Reading datasets...\n"); flush.console() }
  dt1 <- read_dataset_csv(cfg$dataset1)
  id1_col <- cfg$dataset1$id_col
  if (mode == "self_dedup") {
    dt2 <- dt1
    id2_col <- id1_col
    d1_prefix <- if (!is.null(cfg$dataset1$name)) paste0(cfg$dataset1$name, "_a") else "rec_a"
    d2_prefix <- if (!is.null(cfg$dataset1$name)) paste0(cfg$dataset1$name, "_b") else "rec_b"
  } else {
    dt2 <- read_dataset_csv(cfg$dataset2)
    id2_col <- cfg$dataset2$id_col
    d1_prefix <- if (!is.null(cfg$dataset1$name)) cfg$dataset1$name else "d1"
    d2_prefix <- if (!is.null(cfg$dataset2$name)) cfg$dataset2$name else "d2"
  }

  if (verbose) {
    cat(sprintf("  Dataset 1 (%s): %s rows\n", d1_prefix, format(nrow(dt1), big.mark = ",")))
    if (mode == "cross_dataset") {
      cat(sprintf("  Dataset 2 (%s): %s rows\n", d2_prefix, format(nrow(dt2), big.mark = ",")))
    }
    flush.console()
  }

  scoring_cfg <- cfg$scoring
  min_rows_rarity <- if (!is.null(scoring_cfg$min_rows_for_rarity)) as.integer(scoring_cfg$min_rows_for_rarity) else 500L

  # Precompute normalized fields + pooled symmetric rarity
  if (verbose) { cat("Normalizing fields & computing pooled token frequencies...\n"); flush.console() }
  prep1 <- prepare_dataset(dt1, cfg$fields, side = "d1", verbose = verbose, label = d1_prefix)
  prep2 <- if (mode == "self_dedup") prep1 else prepare_dataset(dt2, cfg$fields, side = "d2", verbose = verbose, label = d2_prefix)
  rarity_res <- attach_pooled_rarity(prep1, prep2, cfg$fields, mode = mode, min_rows = min_rows_rarity)
  prep1 <- rarity_res$prep1
  prep2 <- rarity_res$prep2
  rm(rarity_res)
  gc(FALSE)

  # Build Dataset 1 blocking index once
  if (verbose) { cat("Building blocking index...\n"); flush.console() }
  d1_index <- build_d1_block_index(prep1, cfg$blocking, nick_map = cfg$.nick_map, verbose = verbose)

  # Batch over Dataset 2 rows to bound peak RAM on large datasets
  n2 <- nrow(dt2)
  batch_size <- if (!is.null(cfg$blocking$batch_size)) {
    as.integer(cfg$blocking$batch_size)
  } else if (!is.null(scoring_cfg$batch_size)) {
    as.integer(scoring_cfg$batch_size)
  } else {
    5000L
  }
  if (is.na(batch_size) || batch_size < 1L) batch_size <- n2
  n_batches <- ceiling(n2 / batch_size)

  if (verbose) {
    cat(sprintf("Matching %s query rows in %d batch(es) (batch_size=%s)...\n",
                format(n2, big.mark = ","), n_batches, format(batch_size, big.mark = ",")))
    flush.console()
  }

  batch_results <- vector("list", n_batches)
  total_cands <- 0L
  t_match0 <- proc.time()[["elapsed"]]
  for (b in seq_len(n_batches)) {
    lo <- (b - 1L) * batch_size + 1L
    hi <- min(n2, b * batch_size)
    b_mask <- if (n_batches == 1L) NULL else {
      m <- rep(FALSE, n2)
      m[lo:hi] <- TRUE
      m
    }

    cands <- generate_candidates_for_batch(
      d1_index = d1_index,
      prep2 = prep2,
      blocking_cfg = cfg$blocking,
      nick_map = cfg$.nick_map,
      mode = mode,
      batch_mask = b_mask,
      verbose = (verbose && n_batches == 1L)
    )
    total_cands <- total_cands + nrow(cands)

    if (verbose && n_batches == 1L) {
      cat(sprintf("Scoring %s candidate pairs...\n", format(nrow(cands), big.mark = ",")))
      flush.console()
    }

    batch_results[[b]] <- score_candidate_batch(
      cands = cands,
      dt1 = dt1,
      dt2 = dt2,
      prep1 = prep1,
      prep2 = prep2,
      cfg = cfg,
      id1_col = id1_col,
      id2_col = id2_col,
      nthread = nthread
    )

    if (verbose && n_batches > 1L) {
      now <- proc.time()[["elapsed"]]
      elapsed_match <- now - t_match0
      pct <- 100.0 * hi / n2
      eta <- if (b < n_batches) (elapsed_match / b) * (n_batches - b) else 0.0
      cat(sprintf(
        "  [batch %2d/%2d] %5.1f%% (%s/%s rows) | cands=%s | elapsed=%.1fs | eta=~%.0fs\n",
        b, n_batches, pct,
        format(hi, big.mark = ","), format(n2, big.mark = ","),
        format(nrow(cands), big.mark = ","), now - t0, eta
      ))
      flush.console()
    }
    if (n_batches > 1L) {
      rm(cands)
      gc(FALSE)
    }
  }

  non_empty <- Filter(Negate(is.null), batch_results)
  if (length(non_empty) == 0L) {
    if (verbose) cat("No candidate pairs met min_score_threshold.\n")
    return(data.table())
  }

  if (verbose) { cat("Finalizing match table & sorting...\n"); flush.console() }

  res <- rbindlist(non_empty, use.names = TRUE)
  amb_thresh <- if (!is.null(scoring_cfg$ambiguity_score_threshold)) as.numeric(scoring_cfg$ambiguity_score_threshold) * 100.0 else 75.0

  res[, d1_candidate_count := .N, by = d1_idx]
  res[, d1_strong_match_count := sum(weighted_score >= amb_thresh), by = d1_idx]
  res[, has_d1_conflict := (weighted_score >= amb_thresh) & (d1_strong_match_count > 1L)]
  res[, has_other_candidates := (d2_candidate_count > 1L) | (d1_candidate_count > 1L)]

  # Attach source columns side-by-side for visual inspection
  include_src <- if (!is.null(cfg$output$include_source_cols)) isTRUE(cfg$output$include_source_cols) else TRUE
  if (include_src) {
    d1_cols_other <- setdiff(names(dt1), id1_col)
    d2_cols_other <- setdiff(names(dt2), id2_col)
    common_cols <- intersect(d2_cols_other, d1_cols_other)
    d2_only_cols <- setdiff(d2_cols_other, common_cols)
    d1_only_cols <- setdiff(d1_cols_other, common_cols)

    for (cc in common_cols) {
      res[, paste0(d2_prefix, "_", cc) := dt2[[cc]][d2_idx]]
      res[, paste0(d1_prefix, "_", cc) := dt1[[cc]][d1_idx]]
    }
    for (c2 in d2_only_cols) {
      res[, paste0(d2_prefix, "_", c2) := dt2[[c2]][d2_idx]]
    }
    for (c1 in d1_only_cols) {
      res[, paste0(d1_prefix, "_", c1) := dt1[[c1]][d1_idx]]
    }
  }

  d2_id_out <- paste0(d2_prefix, "_", id2_col)
  d1_id_out <- paste0(d1_prefix, "_", id1_col)
  setnames(res, c("d2_id", "d1_id"), c(d2_id_out, d1_id_out))

  # Final sort by weighted_score descending
  setorder(res, -weighted_score_raw, -weighted_score, d2_idx, candidate_rank)
  res[, c("d2_idx", "d1_idx", "weighted_score_raw") := NULL]

  elapsed <- proc.time()[["elapsed"]] - t0
  if (verbose) {
    cat(sprintf(
      "Done in %.2fs | Total candidates scored: %s | Output rows: %s | Unique %s IDs matched: %s | Competing rows: %s\n",
      elapsed,
      format(total_cands, big.mark = ","),
      format(nrow(res), big.mark = ","),
      d2_prefix,
      format(uniqueN(res[[d2_id_out]]), big.mark = ","),
      format(sum(res$has_competing_candidate), big.mark = ",")
    ))
  }

  res
}

write_ambiguous_matches <- function(res, cfg, verbose = TRUE) {
  amb_path <- cfg$output$ambiguous_path
  if (is.null(amb_path) || !nzchar(amb_path) || nrow(res) == 0L) return(invisible(NULL))

  mode <- if (!is.null(cfg$mode)) cfg$mode else "cross_dataset"
  d2_prefix <- if (mode == "self_dedup") {
    if (!is.null(cfg$dataset1$name)) paste0(cfg$dataset1$name, "_b") else "rec_b"
  } else {
    if (!is.null(cfg$dataset2$name)) cfg$dataset2$name else "d2"
  }
  id2_col <- if (mode == "self_dedup") cfg$dataset1$id_col else cfg$dataset2$id_col
  d2_id_out <- paste0(d2_prefix, "_", id2_col)

  amb_ids <- unique(res[has_competing_candidate == TRUE | has_d1_conflict == TRUE][[d2_id_out]])
  amb_dt <- res[get(d2_id_out) %in% amb_ids]
  if (nrow(amb_dt) > 0L) {
    setorderv(amb_dt, c("d2_top_score", d2_id_out, "candidate_rank"), order = c(-1L, 1L, 1L))
  }
  amb_dt[, d2_top_score := NULL]

  amb_dir <- dirname(amb_path)
  if (!dir.exists(amb_dir)) dir.create(amb_dir, recursive = TRUE)
  fwrite(amb_dt, amb_path, na = "")
  if (verbose) {
    cat(sprintf(
      "Wrote %s ambiguous/competing rows (%s unique IDs) to %s\n",
      format(nrow(amb_dt), big.mark = ","),
      format(uniqueN(amb_dt[[d2_id_out]]), big.mark = ","),
      amb_path
    ))
  }
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  config_path <- "config/ngo_match.yaml"
  quiet <- FALSE
  i <- 1L
  while (i <= length(args)) {
    if (args[i] %chin% c("--config", "-c") && i < length(args)) {
      config_path <- args[i + 1L]
      i <- i + 2L
    } else if (args[i] %chin% c("--quiet", "-q")) {
      quiet <- TRUE
      i <- i + 1L
    } else if (args[i] %chin% c("--help", "-h")) {
      cat("Usage: Rscript scripts/fuzzy_match.R [--config <path>] [--quiet]\n")
      quit(save = "no", status = 0L)
    } else {
      stop("Unknown argument: ", args[i])
    }
  }

  if (!file.exists(config_path)) {
    stop("Configuration file not found: ", config_path)
  }

  verbose <- !quiet
  load_matching_modules()
  cfg <- yaml::read_yaml(config_path)
  out_dt <- run_fuzzy_match(cfg, verbose = verbose)

  write_ambiguous_matches(out_dt, cfg, verbose = verbose)
  if ("d2_top_score" %chin% names(out_dt)) {
    out_dt[, d2_top_score := NULL]
  }

  out_path <- cfg$output$path
  if (!is.null(out_path) && nzchar(out_path)) {
    out_dir <- dirname(out_path)
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    fwrite(out_dt, out_path, na = "")
    if (verbose) cat(sprintf("Wrote match results to %s\n", out_path))
  }
}

if (sys.nframe() == 0L) {
  main()
}
