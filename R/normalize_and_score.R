suppressPackageStartupMessages({
  library(data.table)
  library(stringi)
  library(stringdist)
})

# ---------------------------------------------------------------------------
# Nickname Dictionary
# ---------------------------------------------------------------------------

load_nickname_map <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) {
    return(list(name_to_groups = character(0)))
  }
  dt <- fread(path, colClasses = list(character = c("group_id", "name")), encoding = "UTF-8")
  dt[, name_clean := tolower(trimws(stri_trans_general(name, "Latin-ASCII")))]
  dt[, name_clean := gsub("[^a-z]", "", name_clean)]
  dt <- dt[nzchar(name_clean) & nzchar(group_id)]
  dt <- unique(dt[, .(name_clean, group_id)])
  agg <- dt[, .(groups = paste(sort(unique(group_id)), collapse = "|")), by = name_clean]
  vec <- agg$groups
  names(vec) <- agg$name_clean
  list(name_to_groups = vec)
}

check_nickname_match_vec <- function(t1, t2, nick_map) {
  n <- length(t1)
  out <- rep(FALSE, n)
  if (n == 0L || length(nick_map$name_to_groups) == 0L) return(out)

  gmap <- nick_map$name_to_groups
  cand_idx <- which(nzchar(t1) & nzchar(t2) & t1 != t2 & (t1 %chin% names(gmap)) & (t2 %chin% names(gmap)))
  if (length(cand_idx) == 0L) return(out)

  g1 <- unname(gmap[t1[cand_idx]])
  g2 <- unname(gmap[t2[cand_idx]])

  # Fast path when both have single group (no '|')
  single <- !grepl("|", g1, fixed = TRUE) & !grepl("|", g2, fixed = TRUE)
  if (any(single)) {
    out[cand_idx[single]] <- (g1[single] == g2[single])
  }
  multi_pos <- which(!single)
  if (length(multi_pos) > 0L) {
    s1 <- strsplit(g1[multi_pos], "|", fixed = TRUE)
    s2 <- strsplit(g2[multi_pos], "|", fixed = TRUE)
    hit <- vapply(seq_along(multi_pos), function(i) {
      any(s1[[i]] %chin% s2[[i]])
    }, logical(1L))
    out[cand_idx[multi_pos]] <- hit
  }
  out
}

# ---------------------------------------------------------------------------
# String & Name Normalization
# ---------------------------------------------------------------------------

normalize_basic_str <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stri_trans_general(x, "Latin-ASCII")
  x <- tolower(x)
  x <- gsub("['\u2019`]", "", x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  x
}

normalize_person_name_col <- function(raw_vec) {
  raw_vec <- as.character(raw_vec)
  raw_vec[is.na(raw_vec)] <- ""

  s <- stri_trans_general(raw_vec, "Latin-ASCII")
  s <- tolower(s)
  s <- gsub("['\u2019`]", "", s)
  s <- gsub("[-.,/]+", " ", s)
  s <- gsub("[^a-z0-9 ]+", " ", s)
  s <- trimws(gsub("\\s+", " ", s))

  # Extract trailing or embedded generational suffix when >= 2 tokens exist
  suffix <- rep("", length(s))
  has_space <- grepl(" ", s, fixed = TRUE)
  if (any(has_space)) {
    sub_s <- s[has_space]
    # Check trailing token first (most common)
    m <- regexec("^(.*)\\s+(jr|junior|sr|senior|ii|iii|iv|2nd|3rd|4th)$", sub_s, perl = TRUE)
    matched <- regmatches(sub_s, m)
    suf_sub <- rep("", length(sub_s))
    core_sub <- sub_s
    for (i in seq_along(matched)) {
      if (length(matched[[i]]) == 3L && nzchar(matched[[i]][2L])) {
        core_sub[i] <- trimws(matched[[i]][2L])
        suf_sub[i] <- matched[[i]][3L]
      }
    }
    # Map canonical suffixes
    suf_sub[suf_sub %chin% c("jr", "junior")] <- "jr"
    suf_sub[suf_sub %chin% c("sr", "senior")] <- "sr"
    suf_sub[suf_sub %chin% c("ii", "2nd")] <- "2"
    suf_sub[suf_sub %chin% c("iii", "3rd")] <- "3"
    suf_sub[suf_sub %chin% c("iv", "4th")] <- "4"

    s[has_space] <- core_sub
    suffix[has_space] <- suf_sub
  }

  # Tokenize into tok1, tok2, tok3, tok_last
  parts <- strsplit(s, " ", fixed = TRUE)
  n_tok <- lengths(parts)
  tok1 <- vapply(parts, function(p) if (length(p) >= 1L) p[1L] else "", character(1L))
  tok2 <- vapply(parts, function(p) if (length(p) >= 2L) p[2L] else "", character(1L))
  tok3 <- vapply(parts, function(p) if (length(p) >= 3L) p[3L] else "", character(1L))
  tok_last <- vapply(parts, function(p) if (length(p) >= 1L) p[length(p)] else "", character(1L))

  first_initial <- ifelse(nzchar(tok1), substr(tok1, 1L, 1L), "")

  sx1 <- rep("", length(tok1))
  nz1 <- nzchar(tok1)
  if (any(nz1)) sx1[nz1] <- phonetic(tok1[nz1], method = "soundex")

  sx2 <- rep("", length(tok2))
  nz2 <- nzchar(tok2)
  if (any(nz2)) sx2[nz2] <- phonetic(tok2[nz2], method = "soundex")

  sx_last <- rep("", length(tok_last))
  nzl <- nzchar(tok_last)
  if (any(nzl)) sx_last[nzl] <- phonetic(tok_last[nzl], method = "soundex")

  list(
    raw = raw_vec,
    clean = s,
    suffix = suffix,
    n_tok = n_tok,
    tok1 = tok1,
    tok2 = tok2,
    tok3 = tok3,
    tok_last = tok_last,
    first_initial = first_initial,
    sx1 = sx1,
    sx2 = sx2,
    sx_last = sx_last
  )
}

normalize_ssn_col <- function(raw_vec) {
  x <- as.character(raw_vec)
  x[is.na(x)] <- ""
  x <- gsub("[^0-9]", "", x)
  x[nchar(x) != 9L] <- ""
  x
}

normalize_phone_col <- function(raw_vec) {
  x <- as.character(raw_vec)
  x[is.na(x)] <- ""
  x <- gsub("[^0-9]", "", x)
  # Strip leading US country code '1' if 11 digits
  idx11 <- which(nchar(x) == 11L & substr(x, 1L, 1L) == "1")
  if (length(idx11) > 0L) x[idx11] <- substr(x[idx11], 2L, 11L)
  x[nchar(x) < 7L] <- ""
  x
}

normalize_zip_col <- function(raw_vec) {
  x <- as.character(raw_vec)
  x[is.na(x)] <- ""
  x <- gsub("[^0-9]", "", x)
  x[nchar(x) < 5L] <- ""
  x
}

parse_dob_composite <- function(dt, cols_map) {
  n <- nrow(dt)
  y <- rep(NA_integer_, n)
  m <- rep(NA_integer_, n)
  d <- rep(NA_integer_, n)

  if (!is.null(cols_map$dob) && cols_map$dob %chin% names(dt)) {
    raw_dob <- trimws(as.character(dt[[cols_map$dob]]))
    raw_dob[is.na(raw_dob)] <- ""
    # YYYY-MM-DD or YYYY/MM/DD
    iso_idx <- grepl("^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}$", raw_dob)
    if (any(iso_idx)) {
      parts <- tstrsplit(raw_dob[iso_idx], "[-/]", type.convert = TRUE)
      y[iso_idx] <- as.integer(parts[[1L]])
      m[iso_idx] <- as.integer(parts[[2L]])
      d[iso_idx] <- as.integer(parts[[3L]])
    }
    # MM/DD/YYYY or MM-DD-YYYY
    us_idx <- !iso_idx & grepl("^\\d{1,2}[-/]\\d{1,2}[-/]\\d{4}$", raw_dob)
    if (any(us_idx)) {
      parts <- tstrsplit(raw_dob[us_idx], "[-/]", type.convert = TRUE)
      m[us_idx] <- as.integer(parts[[1L]])
      d[us_idx] <- as.integer(parts[[2L]])
      y[us_idx] <- as.integer(parts[[3L]])
    }
  }

  if (!is.null(cols_map$year_month) && cols_map$year_month %chin% names(dt)) {
    raw_ym <- trimws(as.character(dt[[cols_map$year_month]]))
    raw_ym[is.na(raw_ym)] <- ""
    ym_idx <- grepl("^\\d{4}[-/]\\d{1,2}$", raw_ym)
    if (any(ym_idx)) {
      parts <- tstrsplit(raw_ym[ym_idx], "[-/]", type.convert = TRUE)
      need_y <- is.na(y[ym_idx])
      need_m <- is.na(m[ym_idx])
      y[ym_idx][need_y] <- as.integer(parts[[1L]][need_y])
      m[ym_idx][need_m] <- as.integer(parts[[2L]][need_m])
    }
  }

  if (!is.null(cols_map$year) && cols_map$year %chin% names(dt)) {
    raw_y <- trimws(as.character(dt[[cols_map$year]]))
    raw_y[is.na(raw_y)] <- ""
    y_idx <- grepl("^\\d{4}$", raw_y) & is.na(y)
    if (any(y_idx)) {
      y[y_idx] <- as.integer(raw_y[y_idx])
    }
  }

  if (!is.null(cols_map$month) && cols_map$month %chin% names(dt)) {
    raw_m <- trimws(as.character(dt[[cols_map$month]]))
    raw_m[is.na(raw_m)] <- ""
    m_idx <- grepl("^\\d{1,2}$", raw_m) & is.na(m)
    if (any(m_idx)) {
      val_m <- as.integer(raw_m[m_idx])
      valid <- val_m >= 1L & val_m <= 12L
      m[m_idx][valid] <- val_m[valid]
    }
  }

  # Basic sanity bounds
  y[!is.na(y) & (y < 1880L | y > 2030L)] <- NA_integer_
  m[!is.na(m) & (m < 1L | m > 12L)] <- NA_integer_
  d[!is.na(d) & (d < 1L | d > 31L)] <- NA_integer_

  list(y = y, m = m, d = d)
}

# ---------------------------------------------------------------------------
# Precompute Normalized Dataset Representation
# ---------------------------------------------------------------------------

compute_pooled_token_rarity <- function(tok1_vec, tok2_vec = NULL, min_rows = 500L) {
  n1 <- length(tok1_vec)
  n2 <- if (is.null(tok2_vec)) 0L else length(tok2_vec)

  pooled <- if (is.null(tok2_vec)) tok1_vec else c(tok1_vec, tok2_vec)
  nz <- nzchar(pooled)
  n_pop <- sum(nz)

  if (n_pop < min_rows) {
    return(list(
      r1 = rep(1.0, n1),
      r2 = if (is.null(tok2_vec)) NULL else rep(1.0, n2)
    ))
  }

  dt_cnt <- data.table(tok = pooled[nz])[, .N, by = tok]
  dt_cnt[, freq := N / n_pop]
  dt_cnt[, rarity := pmin(1.0, pmax(0.0, (-log10(freq) - 1.6) / 2.0))]
  dt_cnt[nchar(tok) <= 1L, rarity := 0.0]

  rmap <- dt_cnt$rarity
  names(rmap) <- dt_cnt$tok

  lookup_r <- function(v) {
    out <- rep(0.5, length(v))
    v_nz <- nzchar(v)
    if (any(v_nz)) {
      out[v_nz] <- unname(rmap[v[v_nz]])
      out[is.na(out)] <- 0.5
    }
    out[nchar(v) <= 1L] <- 0.0
    out
  }

  list(
    r1 = lookup_r(tok1_vec),
    r2 = if (is.null(tok2_vec)) NULL else lookup_r(tok2_vec)
  )
}

attach_pooled_rarity <- function(prep1, prep2, fields_cfg, mode = "cross_dataset", min_rows = 500L) {
  for (f in fields_cfg) {
    fname <- f$name
    if (f$type %chin% c("person_first_name", "person_last_name", "person_full_name")) {
      if (mode == "self_dedup") {
        rr <- compute_pooled_token_rarity(prep1[[fname]]$tok1, NULL, min_rows = min_rows)
        prep1[[fname]]$rarity <- rr$r1
        prep2[[fname]]$rarity <- rr$r1
      } else {
        rr <- compute_pooled_token_rarity(prep1[[fname]]$tok1, prep2[[fname]]$tok1, min_rows = min_rows)
        prep1[[fname]]$rarity <- rr$r1
        prep2[[fname]]$rarity <- rr$r2
      }
    }
  }
  list(prep1 = prep1, prep2 = prep2)
}

prepare_dataset <- function(dt, fields_cfg, side = c("d1", "d2"), verbose = FALSE, label = side) {
  side <- match.arg(side)
  prep <- list()

  for (f in fields_cfg) {
    fname <- f$name
    ftype <- f$type
    if (verbose) {
      cat(sprintf("  [norm]  %s.%s (%s)\n", label, fname, ftype))
      flush.console()
    }
    if (ftype %chin% c("person_first_name", "person_last_name", "person_full_name")) {
      col_name <- if (side == "d1") f$d1_col else f$d2_col
      prep[[fname]] <- normalize_person_name_col(dt[[col_name]])
    } else if (ftype == "ssn") {
      col_name <- if (side == "d1") f$d1_col else f$d2_col
      prep[[fname]] <- list(clean = normalize_ssn_col(dt[[col_name]]))
    } else if (ftype == "dob_composite") {
      cols_map <- if (side == "d1") f$d1_cols else f$d2_cols
      prep[[fname]] <- parse_dob_composite(dt, cols_map)
    } else if (ftype == "phone") {
      col_name <- if (side == "d1") f$d1_col else f$d2_col
      prep[[fname]] <- list(clean = normalize_phone_col(dt[[col_name]]))
    } else if (ftype == "zip") {
      col_name <- if (side == "d1") f$d1_col else f$d2_col
      prep[[fname]] <- list(clean = normalize_zip_col(dt[[col_name]]))
    } else if (ftype %chin% c("fuzzy_string", "exact")) {
      col_name <- if (side == "d1") f$d1_col else f$d2_col
      prep[[fname]] <- list(clean = normalize_basic_str(dt[[col_name]]))
    } else {
      stop("Unsupported field type: ", ftype)
    }
  }
  prep
}

# ---------------------------------------------------------------------------
# Vectorized Pair Scoring Functions
# ---------------------------------------------------------------------------

score_person_first_name_vec <- function(p1, p2, idx1, idx2, nick_map, nthread = 1L) {
  n <- length(idx1)
  c1 <- p1$clean[idx1]
  c2 <- p2$clean[idx2]

  sc <- rep(NA_real_, n)
  comp <- nzchar(c1) & nzchar(c2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  s1 <- c1[ci]
  s2 <- c2[ci]

  val <- rep(0.0, length(ci))

  # 1. Exact cleaned string match
  exact <- (s1 == s2)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    ri <- ci[rem]
    t1_1 <- p1$tok1[idx1[ri]]; t2_1 <- p1$tok2[idx1[ri]]; tl_1 <- p1$tok_last[idx1[ri]]
    t1_2 <- p2$tok1[idx2[ri]]; t2_2 <- p2$tok2[idx2[ri]]; tl_2 <- p2$tok_last[idx2[ri]]
    nt1 <- p1$n_tok[idx1[ri]]; nt2 <- p2$n_tok[idx2[ri]]

    # Base Jaro-Winkler on cleaned string (skip when either side is a 1-char initial)
    both_multi_char_full <- (nchar(s1[rem]) >= 2L & nchar(s2[rem]) >= 2L)
    jw_full <- ifelse(
      both_multi_char_full,
      stringsim(s1[rem], s2[rem], method = "jw", p = 0.1, nthread = nthread),
      0.0
    )

    # First-token JW (for when one side includes middle name/initial; require >= 2 chars)
    both_multi_char_t1 <- (nchar(t1_1) >= 2L & nchar(t1_2) >= 2L)
    jw_t1 <- ifelse(
      both_multi_char_t1,
      stringsim(t1_1, t1_2, method = "jw", p = 0.1, nthread = nthread),
      0.0
    )
    extra_tok <- (nt1 > 1L | nt2 > 1L)
    jw_t1 <- ifelse(extra_tok, jw_t1 * 0.94, jw_t1)

    # Cross-token JW (e.g. goes by middle name: "William John" vs "John"; require >= 2 chars)
    jw_cross <- rep(0.0, length(rem))
    has_t2_1 <- nchar(t2_1) >= 2L & nchar(t1_2) >= 2L
    if (any(has_t2_1)) {
      jw_cross[has_t2_1] <- pmax(
        jw_cross[has_t2_1],
        stringsim(t2_1[has_t2_1], t1_2[has_t2_1], method = "jw", p = 0.1, nthread = nthread) * 0.90
      )
    }
    has_t2_2 <- nchar(t2_2) >= 2L & nchar(t1_1) >= 2L
    if (any(has_t2_2)) {
      jw_cross[has_t2_2] <- pmax(
        jw_cross[has_t2_2],
        stringsim(t1_1[has_t2_2], t2_2[has_t2_2], method = "jw", p = 0.1, nthread = nthread) * 0.90
      )
    }

    # Exact token matches (e.g. "Jean-Marie" vs "Jean", "Rafael J" vs "Rafael", "William John" vs "John")
    tok_exact <- ifelse(
      (t1_1 == t1_2 & nchar(t1_1) >= 2L) |
        (nzchar(t2_1) & t2_1 == t1_2 & nchar(t2_1) >= 2L) |
        (nzchar(t2_2) & t1_1 == t2_2 & nchar(t2_2) >= 2L) |
        (nzchar(t2_1) & nzchar(t2_2) & t2_1 == t2_2 & nchar(t2_1) >= 2L),
      0.93,
      0.0
    )

    # Nickname matches (across primary and secondary tokens)
    nick_11 <- check_nickname_match_vec(t1_1, t1_2, nick_map)
    nick_21 <- check_nickname_match_vec(t2_1, t1_2, nick_map)
    nick_12 <- check_nickname_match_vec(t1_1, t2_2, nick_map)
    nick_score <- fcase(
      nick_11 & !extra_tok, 0.92,
      nick_11 & extra_tok,  0.89,
      nick_21 | nick_12,    0.86,
      default = 0.0
    )

    # Initial matches: single-char name or middle initial matching other's first initial
    init_direct <- (
      (nchar(s1[rem]) == 1L & substr(t1_2, 1L, 1L) == s1[rem]) |
        (nchar(s2[rem]) == 1L & substr(t1_1, 1L, 1L) == s2[rem])
    )
    init_mid <- (
      (nchar(t2_1) == 1L & substr(t1_2, 1L, 1L) == t2_1) |
        (nchar(t2_2) == 1L & substr(t1_1, 1L, 1L) == t2_2)
    )
    init_score <- fcase(
      init_direct, 0.62,
      init_mid,    0.55,
      default = 0.0
    )

    val[rem] <- pmax(jw_full, jw_t1, jw_cross, tok_exact, nick_score, init_score)
  }

  sc[ci] <- val
  sc
}

score_person_last_name_vec <- function(p1, p2, idx1, idx2, nthread = 1L) {
  n <- length(idx1)
  c1 <- p1$clean[idx1]
  c2 <- p2$clean[idx2]

  sc <- rep(NA_real_, n)
  comp <- nzchar(c1) & nzchar(c2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  s1 <- c1[ci]
  s2 <- c2[ci]

  val <- rep(0.0, length(ci))
  exact <- (s1 == s2)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    ri <- ci[rem]
    t1_1 <- p1$tok1[idx1[ri]]; tl_1 <- p1$tok_last[idx1[ri]]
    t1_2 <- p2$tok1[idx2[ri]]; tl_2 <- p2$tok_last[idx2[ri]]
    nt1 <- p1$n_tok[idx1[ri]]; nt2 <- p2$n_tok[idx2[ri]]

    jw_full <- stringsim(s1[rem], s2[rem], method = "jw", p = 0.1, nthread = nthread)

    # Token-level matches (handles two surnames, dropped surname, or middle name in last_name)
    same_any_tok <- (
      (t1_1 == t1_2 & nchar(t1_1) >= 2L) |
        (tl_1 == tl_2 & nchar(tl_1) >= 2L) |
        (t1_1 == tl_2 & nchar(t1_1) >= 2L) |
        (tl_1 == t1_2 & nchar(tl_1) >= 2L)
    )
    tok_match_sc <- ifelse(same_any_tok, 0.91, 0.0)

    # Fuzzy token comparison when multi-part on either side
    multi <- (nt1 > 1L | nt2 > 1L)
    jw_tok <- rep(0.0, length(rem))
    if (any(multi)) {
      jw_tok[multi] <- pmax(
        stringsim(t1_1[multi], t1_2[multi], method = "jw", p = 0.1, nthread = nthread) * 0.90,
        stringsim(tl_1[multi], tl_2[multi], method = "jw", p = 0.1, nthread = nthread) * 0.90,
        stringsim(t1_1[multi], tl_2[multi], method = "jw", p = 0.1, nthread = nthread) * 0.88,
        stringsim(tl_1[multi], t1_2[multi], method = "jw", p = 0.1, nthread = nthread) * 0.88
      )
    }

    val[rem] <- pmax(jw_full, tok_match_sc, jw_tok)
  }

  sc[ci] <- val
  sc
}

score_person_full_name_vec <- function(p1, p2, idx1, idx2, nick_map, nthread = 1L) {
  n <- length(idx1)
  c1 <- p1$clean[idx1]
  c2 <- p2$clean[idx2]
  sc <- rep(NA_real_, n)
  comp <- nzchar(c1) & nzchar(c2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  s1 <- c1[ci]
  s2 <- c2[ci]
  val <- rep(0.0, length(ci))
  exact <- (s1 == s2)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    ri <- ci[rem]
    jw_full <- stringsim(s1[rem], s2[rem], method = "jw", p = 0.1, nthread = nthread)
    t1_1 <- p1$tok1[idx1[ri]]; tl_1 <- p1$tok_last[idx1[ri]]
    t1_2 <- p2$tok1[idx2[ri]]; tl_2 <- p2$tok_last[idx2[ri]]
    jw_parts <- 0.45 * stringsim(t1_1, t1_2, method = "jw", p = 0.1, nthread = nthread) +
      0.55 * stringsim(tl_1, tl_2, method = "jw", p = 0.1, nthread = nthread)
    nick_first <- check_nickname_match_vec(t1_1, t1_2, nick_map)
    nick_parts <- ifelse(nick_first & tl_1 == tl_2, 0.94, 0.0)
    val[rem] <- pmax(jw_full, jw_parts, nick_parts)
  }
  sc[ci] <- val
  sc
}

score_ssn_vec <- function(p1, p2, idx1, idx2, nthread = 1L) {
  n <- length(idx1)
  s1 <- p1$clean[idx1]
  s2 <- p2$clean[idx2]
  sc <- rep(NA_real_, n)
  comp <- nzchar(s1) & nzchar(s2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  a <- s1[ci]
  b <- s2[ci]
  val <- rep(0.0, length(ci))
  exact <- (a == b)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    d <- stringdist(a[rem], b[rem], method = "osa", nthread = nthread)
    val[rem] <- fcase(
      d == 1L, 0.90,
      d == 2L, 0.55,
      default = 0.0
    )
  }
  sc[ci] <- val
  sc
}

score_phone_vec <- function(p1, p2, idx1, idx2, nthread = 1L) {
  n <- length(idx1)
  s1 <- p1$clean[idx1]
  s2 <- p2$clean[idx2]
  sc <- rep(NA_real_, n)
  comp <- nzchar(s1) & nzchar(s2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  a <- s1[ci]
  b <- s2[ci]
  val <- rep(0.0, length(ci))
  exact <- (a == b)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    a_r <- a[rem]; b_r <- b[rem]
    d <- stringdist(a_r, b_r, method = "osa", nthread = nthread)
    last7_eq <- substr(a_r, pmax(1L, nchar(a_r) - 6L), nchar(a_r)) ==
      substr(b_r, pmax(1L, nchar(b_r) - 6L), nchar(b_r))
    val[rem] <- fcase(
      d == 1L, 0.85,
      last7_eq, 0.75,
      d == 2L, 0.50,
      default = 0.0
    )
  }
  sc[ci] <- val
  sc
}

score_zip_vec <- function(p1, p2, idx1, idx2, nthread = 1L) {
  n <- length(idx1)
  s1 <- substr(p1$clean[idx1], 1L, 5L)
  s2 <- substr(p2$clean[idx2], 1L, 5L)
  sc <- rep(NA_real_, n)
  comp <- nzchar(s1) & nzchar(s2)
  if (!any(comp)) return(sc)

  ci <- which(comp)
  a <- s1[ci]; b <- s2[ci]
  val <- rep(0.0, length(ci))
  exact <- (a == b)
  val[exact] <- 1.0

  rem <- which(!exact)
  if (length(rem) > 0L) {
    d <- stringdist(a[rem], b[rem], method = "osa", nthread = nthread)
    val[rem] <- ifelse(d == 1L, 0.70, 0.0)
  }
  sc[ci] <- val
  sc
}

score_fuzzy_string_vec <- function(p1, p2, idx1, idx2, nthread = 1L) {
  n <- length(idx1)
  s1 <- p1$clean[idx1]
  s2 <- p2$clean[idx2]
  sc <- rep(NA_real_, n)
  comp <- nzchar(s1) & nzchar(s2)
  if (!any(comp)) return(sc)
  ci <- which(comp)
  sc[ci] <- stringsim(s1[ci], s2[ci], method = "jw", p = 0.1, nthread = nthread)
  sc
}

score_exact_vec <- function(p1, p2, idx1, idx2) {
  n <- length(idx1)
  s1 <- p1$clean[idx1]
  s2 <- p2$clean[idx2]
  sc <- rep(NA_real_, n)
  comp <- nzchar(s1) & nzchar(s2)
  if (!any(comp)) return(sc)
  ci <- which(comp)
  sc[ci] <- ifelse(s1[ci] == s2[ci], 1.0, 0.0)
  sc
}

score_dob_composite_vec <- function(d1_dob, d2_dob, idx1, idx2) {
  y1 <- d1_dob$y[idx1]; m1 <- d1_dob$m[idx1]; d1 <- d1_dob$d[idx1]
  y2 <- d2_dob$y[idx2]; m2 <- d2_dob$m[idx2]; d2 <- d2_dob$d[idx2]

  has_y <- !is.na(y1) & !is.na(y2)
  has_m <- !is.na(m1) & !is.na(m2)
  has_d <- !is.na(d1) & !is.na(d2)

  y_diff <- abs(y1 - y2)
  m_diff <- abs(m1 - m2)

  # Full Y-M-D
  full <- has_y & has_m & has_d
  # Year + Month
  ym <- has_y & has_m & !has_d
  # Year only
  y_only <- has_y & !has_m
  # Month only
  m_only <- !has_y & has_m

  score <- rep(NA_real_, length(idx1))
  eff <- rep(0.0, length(idx1))
  detail <- rep("not_comparable", length(idx1))

  # Full date cases
  if (any(full)) {
    f_exact <- full & y1 == y2 & m1 == m2 & d1 == d2
    f_swap  <- full & !f_exact & y1 == y2 & m1 == d2 & d1 == m2
    f_ym    <- full & !f_exact & !f_swap & y1 == y2 & m1 == m2
    f_y12   <- full & !f_exact & !f_swap & !f_ym & y_diff <= 2L & m1 == m2 & d1 == d2
    f_mis   <- full & !f_exact & !f_swap & !f_ym & !f_y12

    score[f_exact] <- 1.00; eff[f_exact] <- 1.00; detail[f_exact] <- "full_exact"
    score[f_swap]  <- 0.85; eff[f_swap]  <- 1.00; detail[f_swap]  <- "month_day_swapped"
    score[f_ym]    <- 0.70; eff[f_ym]    <- 0.90; detail[f_ym]    <- "year_month_exact"
    score[f_y12]   <- 0.60; eff[f_y12]   <- 0.90; detail[f_y12]   <- "year_off_1_2"
    score[f_mis]   <- 0.00; eff[f_mis]   <- 1.00; detail[f_mis]   <- "mismatch"
  }

  # Year-Month cases
  if (any(ym)) {
    ym_exact <- ym & y1 == y2 & m1 == m2
    ym_y12   <- ym & !ym_exact & y_diff <= 2L & m1 == m2
    ym_m1    <- ym & !ym_exact & !ym_y12 & y1 == y2 & (m_diff == 1L | m_diff == 11L)
    ym_mis   <- ym & !ym_exact & !ym_y12 & !ym_m1

    score[ym_exact] <- 1.00; eff[ym_exact] <- 0.92; detail[ym_exact] <- "year_month_exact"
    score[ym_y12]   <- 0.50; eff[ym_y12]   <- 0.85; detail[ym_y12]   <- "ym_year_off_1_2"
    score[ym_m1]    <- 0.55; eff[ym_m1]    <- 0.85; detail[ym_m1]    <- "ym_month_off_1"
    score[ym_mis]   <- 0.00; eff[ym_mis]   <- 0.92; detail[ym_mis]   <- "mismatch"
  }

  # Year-only cases
  if (any(y_only)) {
    yo_exact <- y_only & y1 == y2
    yo_12    <- y_only & !yo_exact & y_diff <= 2L
    yo_mis   <- y_only & !yo_exact & !yo_12

    score[yo_exact] <- 1.00; eff[yo_exact] <- 0.65; detail[yo_exact] <- "year_exact"
    score[yo_12]    <- 0.35; eff[yo_12]    <- 0.65; detail[yo_12]    <- "year_off_1_2"
    score[yo_mis]   <- 0.00; eff[yo_mis]   <- 0.75; detail[yo_mis]   <- "mismatch"
  }

  # Month-only cases
  if (any(m_only)) {
    mo_exact <- m_only & m1 == m2
    mo_mis   <- m_only & !mo_exact

    score[mo_exact] <- 1.00; eff[mo_exact] <- 0.25; detail[mo_exact] <- "month_exact"
    score[mo_mis]   <- 0.00; eff[mo_mis]   <- 0.35; detail[mo_mis]   <- "mismatch"
  }

  list(score = score, eff_weight = eff, detail = detail)
}

# ---------------------------------------------------------------------------
# Schema-Agnostic Corroboration Strength for Common-Name Weighting
# ---------------------------------------------------------------------------

default_identifying_strength <- function(ftype, weight = 0.20) {
  if (ftype %chin% c("ssn", "exact")) return(1.00)
  if (ftype == "phone") return(0.90)
  if (ftype == "dob_composite") return(0.85)
  if (ftype == "fuzzy_string") return(min(0.85, 0.35 + as.numeric(weight)))
  if (ftype == "zip") return(0.25)
  0.50
}

compute_non_name_corroboration <- function(fields_cfg, field_scores, field_eff, n_pairs) {
  # Combine identifying strength across all non-name fields via noisy-OR:
  # 1 - prod_f (1 - corrob_f), so any strong unique ID/phone/full-DOB match -> ~1.0,
  # while weak partial fields (year-only DOB, 5-digit ZIP) -> ~0.25, and missing -> 0.0.
  name_types <- c("person_first_name", "person_last_name", "person_full_name")
  not_matched_prob <- rep(1.0, n_pairs)
  has_non_name_field <- FALSE

  for (f in fields_cfg) {
    if (f$type %chin% name_types) next
    fname <- f$name
    sc <- field_scores[[fname]]
    eff <- field_eff[[fname]]
    if (is.null(sc) || is.null(eff)) next

    has_non_name_field <- TRUE
    spec <- if (!is.null(f$identifying_strength)) {
      as.numeric(f$identifying_strength)
    } else {
      default_identifying_strength(f$type, f$weight)
    }
    spec <- min(1.0, max(0.0, spec))

    # Only positive, strong matches (score >= 0.70) contribute corroboration;
    # missing (NA) or mismatched (< 0.70) contribute 0.0.
    active <- !is.na(sc) & sc >= 0.70 & eff > 0.0
    if (any(active)) {
      eff_scale <- if (f$type == "dob_composite") (eff[active] ^ 3.0) else eff[active]
      corrob <- pmin(1.0, spec * sc[active] * eff_scale)
      not_matched_prob[active] <- not_matched_prob[active] * (1.0 - corrob)
    }
  }

  if (!has_non_name_field) return(rep(1.0, n_pairs))
  pmin(1.0, pmax(0.0, 1.0 - not_matched_prob))
}
