library(testthat)
library(data.table)
library(yaml)

repo_root <- if (file.exists("scripts/fuzzy_match.R")) "." else ".."
source(file.path(repo_root, "scripts", "fuzzy_match.R"), local = FALSE)
load_matching_modules(repo_root)

cfg_path <- function(rel) file.path(repo_root, rel)

adjust_cfg_paths <- function(cfg) {
  if (!is.null(cfg$resources$nicknames_path)) {
    cfg$resources$nicknames_path <- cfg_path(cfg$resources$nicknames_path)
  }
  cfg
}

write_temp_csv <- function(dt) {
  p <- tempfile(fileext = ".csv")
  fwrite(dt, p, na = "")
  p
}

test_that("Missing both SSN and DOB cannot match on name alone", {
  d1 <- data.table(
    id = c("1", "2"),
    first_name = c("John", "Jane"),
    last_name = c("Smith", "Doe"),
    ssn = c("", "123456789"),
    dob = c("", "1980-05-01"),
    dob_year = c("", "1980"),
    dob_month = c("", "05"),
    dob_year_month = c("", "1980-05")
  )
  d2 <- data.table(
    id = c("10", "11"),
    first_name = c("John", "Jane"),
    last_name = c("Smith", "Doe"),
    ssn = c("", ""),
    dob_year = c("", "1980"),
    dob_month = c("", ""),
    dob_year_month = c("", "")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  expect_false("10" %in% res$d2_id)
  expect_true("11" %in% res$d2_id)
})

test_that("Missing DOB > Mismatched DOB, and Partial DOB > Missing DOB", {
  d1 <- data.table(
    id = c("1"),
    first_name = c("Elena"),
    last_name = c("Martinez"),
    ssn = c("045123456"),
    dob = c("1994-05-03"),
    dob_year = c("1994"),
    dob_month = c("05"),
    dob_year_month = c("1994-05")
  )
  d2 <- data.table(
    id = c("ym_match", "y_match", "dob_missing", "dob_mismatch"),
    first_name = rep("Elena", 4),
    last_name = rep("Martinez", 4),
    ssn = rep("045123456", 4),
    dob_year = c("", "1994", "", ""),
    dob_month = c("", "", "", ""),
    dob_year_month = c("1994-05", "", "", "1956-02")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  scores <- setNames(res$weighted_score, res$d2_id)

  expect_gt(scores[["ym_match"]], scores[["y_match"]])
  expect_gt(scores[["y_match"]], scores[["dob_missing"]])
  expect_gt(scores[["dob_missing"]], scores[["dob_mismatch"]])
})

test_that("Nicknames, accents, leading-zero SSN transposition, and multi-part names match", {
  d1 <- data.table(
    id = c("1", "2", "3", "4", "5"),
    first_name = c("Alberto", "Małgorzata", "Jean-Marie", "William J", "Carlos"),
    last_name = c("Núñez-García", "Deschamps", "Beaulieu", "Simpson", "Alberto Perez"),
    ssn = c("045123456", "123456789", "234567890", "345678901", "456789012"),
    dob = c("1975-03-14", "1982-09-21", "1968-11-02", "1990-01-15", "1985-06-10"),
    dob_year = c("1975", "1982", "1968", "1990", "1985"),
    dob_month = c("03", "09", "11", "01", "06"),
    dob_year_month = c("1975-03", "1982-09", "1968-11", "1990-01", "1985-06")
  )
  d2 <- data.table(
    id = c("a", "b", "c", "d", "e"),
    first_name = c("Beto", "Margaret", "Jean", "John", "Carlos Alberto"),
    last_name = c("Nunez", "DESCHAMPS", "Beaulieu", "Simpson", "Perez"),
    ssn = c("045213456", "", "", "345678901", ""),
    dob_year = c("", "1982", "", "", "1985"),
    dob_month = c("", "", "", "", ""),
    dob_year_month = c("1975-03", "", "1968-11", "", "")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  top1 <- res[candidate_rank == 1L]
  matched_map <- setNames(top1$d1_id, top1$d2_id)

  expect_equal(matched_map[["a"]], "1")
  expect_equal(matched_map[["b"]], "2")
  expect_equal(matched_map[["c"]], "3")
  expect_equal(matched_map[["d"]], "4")
  expect_equal(matched_map[["e"]], "5")
})

test_that("Suffix conflict penalizes Jr vs Sr while omission does not", {
  d1 <- data.table(
    id = c("1", "2"),
    first_name = c("John", "John"),
    last_name = c("Smith Jr.", "Smith Sr."),
    ssn = c("", ""),
    dob = c("1980-04-10", "1980-04-10"),
    dob_year = c("1980", "1980"),
    dob_month = c("04", "04"),
    dob_year_month = c("1980-04", "1980-04")
  )
  d2 <- data.table(
    id = c("q"),
    first_name = c("John"),
    last_name = c("Smith Jr"),
    ssn = c(""),
    dob_year = c(""),
    dob_month = c(""),
    dob_year_month = c("1980-04")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  expect_equal(nrow(res), 2L)
  expect_equal(res[candidate_rank == 1L]$d1_id, "1")
  expect_false(res[candidate_rank == 1L]$suffix_conflict)
  expect_true(res[candidate_rank == 2L]$suffix_conflict)
  expect_true(res[candidate_rank == 1L]$has_other_candidates)
  expect_true(res[candidate_rank == 1L]$has_competing_candidate)
})

test_that("Self-dedup mode finds intra-dataset duplicates without self-pairs or duplicates", {
  d <- data.table(
    id = c("101", "102", "103"),
    first_name = c("Eduardo", "Lalo", "Maria"),
    last_name = c("Perez", "Perez", "Lopez"),
    ssn = c("555123456", "", "999887766"),
    dob_year = c("", "1988", "1975"),
    dob_month = c("", "", ""),
    dob_year_month = c("1988-07", "", "")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/self_dedup_example.yaml")))
  cfg$dataset1$path <- write_temp_csv(d)
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  expect_equal(nrow(res), 1L)
  expect_equal(sort(c(res$ngo_a_id, res$ngo_b_id)), c("101", "102"))
})

test_that("Generic non-NGO configuration works with full_name, phone, zip, and address", {
  f1 <- data.table(
    rec_id = c("A1", "A2"),
    full_name = c("Elizabeth Taylor", "Robert Brown"),
    phone_num = c("303-555-0199", "212-555-0100"),
    postal = c("80302", "10001"),
    street = c("123 Main Street", "456 Oak Ave")
  )
  f2 <- data.table(
    ext_id = c("B1"),
    client_name = c("Liz Taylor"),
    tel = c("13035550199"),
    zip_code = c("80302-1234"),
    addr = c("123 Main St")
  )

  cfg <- list(
    mode = "cross_dataset",
    dataset1 = list(name = "src1", path = write_temp_csv(f1), id_col = "rec_id", char_cols = c("phone_num", "postal")),
    dataset2 = list(name = "src2", path = write_temp_csv(f2), id_col = "ext_id", char_cols = c("tel", "zip_code")),
    resources = list(nicknames_path = cfg_path("config/nicknames.csv")),
    fields = list(
      list(name = "name", type = "person_full_name", d1_col = "full_name", d2_col = "client_name", weight = 0.35),
      list(name = "phone", type = "phone", d1_col = "phone_num", d2_col = "tel", weight = 0.35),
      list(name = "zip", type = "zip", d1_col = "postal", d2_col = "zip_code", weight = 0.15),
      list(name = "address", type = "fuzzy_string", d1_col = "street", d2_col = "addr", weight = 0.15)
    ),
    blocking = list(
      max_bucket_size = 1000,
      passes = list(
        list(name = "zip5", keys = list(list(field = "zip", transform = "zip5")))
      )
    ),
    scoring = list(min_score_threshold = 0.50, top_k = 3),
    output = list(include_source_cols = TRUE)
  )

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  expect_equal(nrow(res), 1L)
  expect_equal(res$src2_ext_id, "B1")
  expect_equal(res$src1_rec_id, "A1")
  expect_gt(res$weighted_score, 85.0)
})

test_that("Common names score lower than rare names when SSN is missing and DOB is year-only", {
  n_common <- 600L
  d1 <- data.table(
    id = as.character(seq_len(n_common + 1L)),
    first_name = c(rep("Michael", n_common), "Aarav"),
    last_name = c(rep("Smith", n_common), "Kulkarni"),
    ssn = rep("", n_common + 1L),
    dob = c(sprintf("%04d-01-01", 1940L + (seq_len(n_common) %% 50L)), "1985-06-15"),
    dob_year = c(as.character(1940L + (seq_len(n_common) %% 50L)), "1985"),
    dob_month = rep("01", n_common + 1L),
    dob_year_month = rep("", n_common + 1L)
  )
  d2 <- data.table(
    id = c("common_q", "rare_q"),
    first_name = c("Michael", "Aarav"),
    last_name = c("Smith", "Kulkarni"),
    ssn = c("", ""),
    dob_year = c("1940", "1985"),
    dob_month = c("", ""),
    dob_year_month = c("", "")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$scoring$top_k <- 1L
  cfg$output$path <- NULL

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  scores <- setNames(res$weighted_score, res$d2_id)
  rarities <- setNames(res$name_rarity_score, res$d2_id)

  expect_gt(rarities[["rare_q"]], rarities[["common_q"]])
  expect_gt(scores[["rare_q"]], scores[["common_q"]])
})

test_that("Pooled rarity is symmetric and generalized corroboration works for Phone+ZIP schemas", {
  # Put most common names in dataset2 (not dataset1) to verify dataset1 is NOT privileged
  n_common <- 600L
  f1 <- data.table(
    rec_id = c("A_common_phone", "A_common_zip_only", "A_rare_zip_only"),
    full_name = c("Michael Smith", "Michael Smith", "Aarav Kulkarni"),
    phone_num = c("3035550101", "", ""),
    postal = c("80302", "80302", "80302")
  )
  f2 <- data.table(
    ext_id = c("B_common_phone", "B_common_zip_only", "B_rare_zip_only", paste0("filler_", seq_len(n_common))),
    client_name = c("Michael Smith", "Michael Smith", "Aarav Kulkarni", rep("Michael Smith", n_common)),
    tel = c("3035550101", "", "", rep("", n_common)),
    zip_code = c("80302", "80302", "80302", rep("99999", n_common))
  )

  cfg <- list(
    mode = "cross_dataset",
    dataset1 = list(name = "src1", path = write_temp_csv(f1), id_col = "rec_id", char_cols = c("phone_num", "postal")),
    dataset2 = list(name = "src2", path = write_temp_csv(f2), id_col = "ext_id", char_cols = c("tel", "zip_code")),
    resources = list(nicknames_path = cfg_path("config/nicknames.csv")),
    fields = list(
      list(name = "name", type = "person_full_name", d1_col = "full_name", d2_col = "client_name", weight = 0.45),
      list(name = "phone", type = "phone", d1_col = "phone_num", d2_col = "tel", weight = 0.40),
      list(name = "zip", type = "zip", d1_col = "postal", d2_col = "zip_code", weight = 0.15)
    ),
    blocking = list(
      max_bucket_size = 5000,
      passes = list(
        list(name = "zip5", keys = list(list(field = "zip", transform = "zip5")))
      )
    ),
    scoring = list(
      min_score_threshold = 0.50,
      top_k = 1,
      completeness_bonus = 0.20,
      common_name_penalty_weight = 0.10
    ),
    output = list(include_source_cols = FALSE)
  )

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  sc <- setNames(res$weighted_score, res$src2_ext_id)
  rar <- setNames(res$name_rarity_score, res$src2_ext_id)

  # Even though filler rows were in dataset2, pooled rarity detects Michael Smith is common
  expect_gt(rar[["B_rare_zip_only"]], rar[["B_common_zip_only"]])
  # Phone+ZIP strongly corroborates Michael Smith; ZIP-only penalizes common name vs rare name
  expect_gt(sc[["B_common_phone"]], sc[["B_common_zip_only"]])
  expect_gt(sc[["B_rare_zip_only"]], sc[["B_common_zip_only"]])
})

test_that("Batched execution produces identical results to unbatched execution", {
  d1 <- data.table(
    id = as.character(1:5),
    first_name = c("Alberto", "Eduardo", "John", "Maria", "Elena"),
    last_name = c("Nunez", "Perez", "Smith", "Garcia", "Martinez"),
    ssn = c("045123456", "123456789", "234567890", "345678901", "456789012"),
    dob = c("1975-03-14", "1982-09-21", "1968-11-02", "1990-01-15", "1985-06-10"),
    dob_year = c("1975", "1982", "1968", "1990", "1985"),
    dob_month = c("03", "09", "11", "01", "06"),
    dob_year_month = c("1975-03", "1982-09", "1968-11", "1990-01", "1985-06")
  )
  d2 <- data.table(
    id = c("q1", "q2", "q3", "q4", "q5"),
    first_name = c("Beto", "Lalo", "Jack", "Mari", "Elena"),
    last_name = c("Nunez", "Perez", "Smith", "Garcia", "Martinez"),
    ssn = c("045123456", "", "234567890", "345678901", ""),
    dob_year = c("", "1982", "", "", "1985"),
    dob_month = c("", "", "", "", ""),
    dob_year_month = c("1975-03", "", "", "1990-01", "")
  )

  cfg <- adjust_cfg_paths(yaml::read_yaml(cfg_path("config/ngo_match.yaml")))
  cfg$dataset1$path <- write_temp_csv(d1)
  cfg$dataset2$path <- write_temp_csv(d2)
  cfg$output$path <- NULL

  cfg$blocking$batch_size <- 1000L
  res_unbatched <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)

  cfg$blocking$batch_size <- 2L
  res_batched <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)

  expect_equal(res_batched, res_unbatched)
})

test_that("Bayesian scoring separates SSN matches, rare names, common names, and suffix conflicts", {
  # Build 600 rows so pooled empirical token rarity / u_freq activates (>= min_rows_for_rarity)
  n_fill <- 595L
  d1 <- data.table(
    id = as.character(seq_len(n_fill + 4L)),
    first_name = c(rep("Michael", n_fill), "Zebulon", "Michael", "Robert", "Thomas"),
    last_name = c(rep("Smith", n_fill), "Quixote", "Smith", "Vance", "Miller"),
    ssn = c(sprintf("900%06d", seq_len(n_fill)), "111223333", "222334444", "333445555", "444556666"),
    dob = rep("1980-05-14", n_fill + 4L),
    dob_year = rep("1980", n_fill + 4L),
    dob_month = rep("05", n_fill + 4L),
    dob_year_month = rep("1980-05", n_fill + 4L)
  )
  # Query records:
  # 1) Full SSN + name + DOB match -> near 100%
  # 2) Missing SSN + rare name + year_month DOB -> much higher than common name
  # 3) Missing SSN + ultra-common name ("Michael Smith") + year_month DOB -> penalized via high u_freq
  # 4) Missing SSN + suffix conflict ("Jr" vs none/Sr) -> reduced by suffix_conflict_llr
  d1[n_fill + 3L, last_name := "Vance Sr"]
  d2 <- data.table(
    id = c("full_ssn", "rare_no_ssn", "common_no_ssn", "suffix_conflict"),
    first_name = c("Thomas", "Zebulon", "Michael", "Robert"),
    last_name = c("Miller", "Quixote", "Smith", "Vance Jr"),
    ssn = c("444556666", "", "", ""),
    dob_year = c("", "", "", ""),
    dob_month = c("", "", "", ""),
    dob_year_month = c("1980-05", "1980-05", "1980-05", "1980-05")
  )

  cfg <- list(
    mode = "cross_dataset",
    dataset1 = list(name = "d1", path = write_temp_csv(d1), id_col = "id",
                    char_cols = c("ssn", "dob", "dob_year", "dob_month", "dob_year_month")),
    dataset2 = list(name = "d2", path = write_temp_csv(d2), id_col = "id",
                    char_cols = c("ssn", "dob_year", "dob_month", "dob_year_month")),
    resources = list(nicknames_path = cfg_path("config/nicknames.csv")),
    fields = list(
      list(name = "first_name", type = "person_first_name", d1_col = "first_name", d2_col = "first_name", weight = 0.15),
      list(name = "last_name",  type = "person_last_name",  d1_col = "last_name",  d2_col = "last_name",  weight = 0.22),
      list(name = "ssn",        type = "ssn",               d1_col = "ssn",        d2_col = "ssn",        weight = 0.45),
      list(name = "dob",        type = "dob_composite",
           d1_cols = list(dob = "dob", year = "dob_year", month = "dob_month", year_month = "dob_year_month"),
           d2_cols = list(year = "dob_year", month = "dob_month", year_month = "dob_year_month"),
           weight = 0.18)
    ),
    blocking = list(
      max_bucket_size = 5000L,
      passes = list(
        list(name = "ssn_prefix4", keys = list(list(field = "ssn", transform = "prefix4"))),
        list(name = "dob_ym_fi", keys = list(
          list(field = "dob", transform = "dob_year_month"),
          list(field = "first_name", transform = "first_initial")
        ))
      )
    ),
    scoring = list(
      method = "bayesian",
      bayesian_temperature = 3.0,
      min_score_threshold = 0.05,
      top_k = 1L,
      suffix_conflict_llr = 2.0,
      require_any_comparable = list("ssn", "dob")
    ),
    output = list(include_source_cols = FALSE)
  )

  res <- run_fuzzy_match(cfg, verbose = FALSE, nthread = 1L)
  sc <- setNames(res$weighted_score, res$d2_id)

  expect_gt(sc[["full_ssn"]], 95.0)
  expect_gt(sc[["full_ssn"]], sc[["rare_no_ssn"]])
  expect_gt(sc[["rare_no_ssn"]], sc[["common_no_ssn"]])
  expect_gt(sc[["rare_no_ssn"]], sc[["suffix_conflict"]])
})
