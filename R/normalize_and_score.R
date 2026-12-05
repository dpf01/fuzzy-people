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

compute_pooled_token_rarity <- function(tok1_vec, tok2_vec = NULL, sx1_vec = NULL, sx2_vec = NULL, min_rows = 500L) {
  n1 <- length(tok1_vec)
  n2 <- if (is.null(tok2_vec)) 0L else length(tok2_vec)

  pooled <- if (is.null(tok2_vec)) tok1_vec else c(tok1_vec, tok2_vec)
  nz <- nzchar(pooled)
  n_pop <- sum(nz)

  if (n_pop < min_rows) {
    return(list(
      r1 = rep(1.0, n1),
      r2 = if (is.null(tok2_vec)) NULL else rep(1.0, n2),
      u1 = rep(NA_real_, n1),
      u2 = if (is.null(tok2_vec)) NULL else rep(NA_real_, n2)
    ))
  }

  pooled_nz <- pooled[nz]
  if (!is.null(sx1_vec)) {
    pooled_sx <- if (is.null(tok2_vec)) sx1_vec else c(sx1_vec, sx2_vec)
    sx_nz <- pooled_sx[nz]
    dt_sx <- data.table(sx = sx_nz[nzchar(sx_nz)])[, .(N_sx = .N), by = sx]
    dt_sx[, freq_sx := N_sx / n_pop]
    dt_cnt <- data.table(tok = pooled_nz, sx = sx_nz)[, .(N = .N, sx = sx[1L]), by = tok]
    dt_cnt[dt_sx, on = "sx", freq_sx := i.freq_sx]
    dt_cnt[is.na(freq_sx), freq_sx := 0.0]
    dt_cnt[, freq := pmax(N / n_pop, 0.25 * freq_sx)]
  } else {
    dt_cnt <- data.table(tok = pooled_nz)[, .(N = .N), by = tok]
    dt_cnt[, freq := N / n_pop]
  }

  dt_cnt[, u_freq := pmin(0.15, pmax(1e-5, freq))]
  dt_cnt[nchar(tok) <= 1L, u_freq := pmax(u_freq, 0.08)]
  dt_cnt[, rarity := pmin(1.0, pmax(0.0, (-log10(freq) - 1.6) / 2.0))]
  dt_cnt[nchar(tok) <= 1L, rarity := 0.0]

  rmap <- dt_cnt$rarity
  names(rmap) <- dt_cnt$tok
  umap <- dt_cnt$u_freq
  names(umap) <- dt_cnt$tok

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

  lookup_u <- function(v) {
    out <- rep(0.01, length(v))
    v_nz <- nzchar(v)
    if (any(v_nz)) {
      out[v_nz] <- unname(umap[v[v_nz]])
      out[is.na(out)] <- 0.01
    }
    out[nchar(v) <= 1L] <- pmax(out[nchar(v) <= 1L], 0.08)
    out
  }

  list(
    r1 = lookup_r(tok1_vec),
    r2 = if (is.null(tok2_vec)) NULL else lookup_r(tok2_vec),
    u1 = lookup_u(tok1_vec),
    u2 = if (is.null(tok2_vec)) NULL else lookup_u(tok2_vec)
  )
}

compute_pooled_id_freq <- function(v1, v2 = NULL, min_rows = 500L, min_u = 1e-7) {
  n1 <- length(v1)
  n2 <- if (is.null(v2)) 0L else length(v2)
  pooled <- if (is.null(v2)) v1 else c(v1, v2)
  nz <- nzchar(pooled)
  n_pop <- sum(nz)
  if (n_pop < min_rows) {
    return(list(
      u1 = rep(min_u, n1),
      u2 = if (is.null(v2)) NULL else rep(min_u, n2)
    ))
  }
  dt_cnt <- data.table(val = pooled[nz])[, .N, by = val][N > 1L]
  rm(pooled, nz)
  if (nrow(dt_cnt) == 0L) {
    return(list(
      u1 = rep(min_u, n1),
      u2 = if (is.null(v2)) NULL else rep(min_u, n2)
    ))
  }
  # Subtract 1 for self-occurrence when computing non-match background rate;
  # unique values (N == 1) have rate 0 and clamp to min_u.
  dt_cnt[, u_freq := pmin(0.10, pmax(min_u, (N - 1.0) / n_pop))]
  umap <- dt_cnt$u_freq
  names(umap) <- dt_cnt$val
  rm(dt_cnt)
  lookup_id_u <- function(v) {
    out <- rep(min_u, length(v))
    v_nz <- nzchar(v)
    if (any(v_nz)) {
      hit <- unname(umap[v[v_nz]])
      hit[is.na(hit)] <- min_u
      out[v_nz] <- hit
    }
    out
  }
  list(
    u1 = lookup_id_u(v1),
    u2 = if (is.null(v2)) NULL else lookup_id_u(v2)
  )
}

attach_pooled_rarity <- function(prep1, prep2, fields_cfg, mode = "cross_dataset", min_rows = 500L) {
  for (f in fields_cfg) {
    fname <- f$name
    if (f$type %chin% c("person_first_name", "person_last_name", "person_full_name")) {
      if (mode == "self_dedup") {
        rr <- compute_pooled_token_rarity(
          prep1[[fname]]$tok1, NULL,
          prep1[[fname]]$sx1, NULL,
          min_rows = min_rows
        )
        prep1[[fname]]$rarity <- rr$r1
        prep2[[fname]]$rarity <- rr$r1
        prep1[[fname]]$u_freq <- rr$u1
        prep2[[fname]]$u_freq <- rr$u1
        if (f$type == "person_full_name") {
          rr_l <- compute_pooled_token_rarity(
            prep1[[fname]]$tok_last, NULL,
            prep1[[fname]]$sx_last, NULL,
            min_rows = min_rows
          )
          prep1[[fname]]$u_last <- rr_l$u1
          prep2[[fname]]$u_last <- rr_l$u1
        }
      } else {
        rr <- compute_pooled_token_rarity(
          prep1[[fname]]$tok1, prep2[[fname]]$tok1,
          prep1[[fname]]$sx1, prep2[[fname]]$sx1,
          min_rows = min_rows
        )
        prep1[[fname]]$rarity <- rr$r1
        prep2[[fname]]$rarity <- rr$r2
        prep1[[fname]]$u_freq <- rr$u1
        prep2[[fname]]$u_freq <- rr$u2
        if (f$type == "person_full_name") {
          rr_l <- compute_pooled_token_rarity(
            prep1[[fname]]$tok_last, prep2[[fname]]$tok_last,
            prep1[[fname]]$sx_last, prep2[[fname]]$sx_last,
            min_rows = min_rows
          )
          prep1[[fname]]$u_last <- rr_l$u1
          prep2[[fname]]$u_last <- rr_l$u2
        }
      }
    } else if (f$type == "ssn") {
      if (mode == "self_dedup") {
        uu <- compute_pooled_id_freq(prep1[[fname]]$clean, NULL, min_rows = min_rows, min_u = 1e-7)
        prep1[[fname]]$u_freq <- uu$u1
        prep2[[fname]]$u_freq <- uu$u1
      } else {
        uu <- compute_pooled_id_freq(prep1[[fname]]$clean, prep2[[fname]]$clean, min_rows = min_rows, min_u = 1e-7)
        prep1[[fname]]$u_freq <- uu$u1
        prep2[[fname]]$u_freq <- uu$u2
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
    init_tok1 <- (
      !init_direct &
        ((nchar(t1_1) == 1L & substr(t1_2, 1L, 1L) == t1_1) |
           (nchar(t1_2) == 1L & substr(t1_1, 1L, 1L) == t1_2))
    )
    init_mid <- (
      (nchar(t2_1) == 1L & substr(t1_2, 1L, 1L) == t2_1) |
        (nchar(t2_2) == 1L & substr(t1_1, 1L, 1L) == t2_2) |
        (nchar(t2_1) == 1L & nzchar(t2_2) & substr(t2_2, 1L, 1L) == t2_1) |
        (nchar(t2_2) == 1L & nzchar(t2_1) & substr(t2_1, 1L, 1L) == t2_2)
    )
    init_score <- fcase(
      init_direct,            0.62,
      init_tok1 & init_mid,   0.65,
      init_tok1,              0.58,
      init_mid,               0.55,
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

# ---------------------------------------------------------------------------
# Empirical Bayesian (Fellegi-Sunter) Log-Likelihood Ratio Scoring
# ---------------------------------------------------------------------------

compute_bayesian_weighted_scores <- function(
  fields_cfg,
  field_scores,
  field_eff,
  prep1,
  prep2,
  idx1,
  idx2,
  dob_detail,
  suffix_conflict,
  n1_total,
  scoring_cfg
) {
  n <- length(idx1)
  n1_eff <- max(as.numeric(n1_total), 10000.0)
  expected_hits <- if (!is.null(scoring_cfg$expected_match_count)) {
    as.numeric(scoring_cfg$expected_match_count)
  } else {
    0.5
  }
  prior_p <- min(0.05, max(1e-8, expected_hits / n1_eff))
  log_odds <- rep(log(prior_p / (1.0 - prior_p)), n)

  for (f in fields_cfg) {
    fname <- f$name
    ftype <- f$type
    sc <- field_scores[[fname]]
    eff <- field_eff[[fname]]
    if (is.null(sc) || is.null(eff)) next

    comp <- !is.na(sc) & eff > 0.0
    if (!any(comp)) next
    ci <- which(comp)
    sci <- sc[ci]
    effi <- eff[ci]
    llr <- rep(0.0, length(ci))

    if (ftype %chin% c("person_first_name", "person_last_name", "person_full_name")) {
      p1 <- prep1[[fname]]
      p2 <- prep2[[fname]]
      default_u <- if (ftype == "person_full_name") 0.002 else 0.01
      u1 <- if (!is.null(p1$u_freq)) p1$u_freq[idx1[ci]] else rep(NA_real_, length(ci))
      u2 <- if (!is.null(p2$u_freq)) p2$u_freq[idx2[ci]] else rep(NA_real_, length(ci))
      u_base <- ifelse(is.na(u1) | is.na(u2), default_u, pmax(u1, u2))

      if (ftype == "person_full_name" && !is.null(p1$u_last) && !is.null(p2$u_last)) {
        ul1 <- p1$u_last[idx1[ci]]
        ul2 <- p2$u_last[idx2[ci]]
        both_multi <- p1$n_tok[idx1[ci]] >= 2L & p2$n_tok[idx2[ci]] >= 2L & !is.na(ul1) & !is.na(ul2)
        if (any(both_multi)) {
          u_last <- pmax(ul1[both_multi], ul2[both_multi])
          u_base[both_multi] <- pmin(0.40, pmax(1e-5, u_base[both_multi] * u_last))
        }
      }
      u_base <- pmin(0.15, pmax(1e-5, u_base))

      m_prob <- if (ftype == "person_first_name") 0.88 else 0.90
      llr_agree <- log(m_prob / u_base)
      llr_disagree <- log((1.0 - m_prob) / (1.0 - u_base))

      # Initial matches (single-char first/middle initial) vs true mismatches
      has_init <- (
        nchar(p1$tok1[idx1[ci]]) == 1L | nchar(p2$tok1[idx2[ci]]) == 1L |
          nchar(p1$tok2[idx1[ci]]) == 1L | nchar(p2$tok2[idx2[ci]]) == 1L
      )

      hi_exact <- sci >= 0.97
      hi_part  <- !hi_exact & sci >= 0.85
      mid_fuzz <- !hi_exact & !hi_part & sci >= 0.70
      init_hit <- !hi_exact & !hi_part & !mid_fuzz & sci >= 0.54 & has_init
      low_mis  <- !hi_exact & !hi_part & !mid_fuzz & !init_hit

      if (any(hi_exact)) {
        llr[hi_exact] <- llr_agree[hi_exact] + (sci[hi_exact] - 1.0) * 2.0
      }
      if (any(hi_part)) {
        w_adj <- (sci[hi_part] - 0.85) / 0.12
        llr[hi_part] <- (0.55 + 0.45 * w_adj) * llr_agree[hi_part]
      }
      if (any(mid_fuzz)) {
        w_adj <- (sci[mid_fuzz] - 0.70) / 0.15
        llr[mid_fuzz] <- w_adj * (0.55 * llr_agree[mid_fuzz]) + (1.0 - w_adj) * llr_disagree[mid_fuzz]
      }
      if (any(init_hit)) {
        llr[init_hit] <- ifelse(sci[init_hit] >= 0.60, 1.8, 1.0)
      }
      if (any(low_mis)) {
        llr[low_mis] <- llr_disagree[low_mis] + sci[low_mis] * 0.5
      }
    } else if (ftype == "ssn") {
      p1 <- prep1[[fname]]
      p2 <- prep2[[fname]]
      u1 <- if (!is.null(p1$u_freq)) p1$u_freq[idx1[ci]] else rep(1e-7, length(ci))
      u2 <- if (!is.null(p2$u_freq)) p2$u_freq[idx2[ci]] else rep(1e-7, length(ci))
      u_ssn <- pmin(0.10, pmax(1e-7, pmax(u1, u2)))

      llr <- fcase(
        sci >= 0.999, log(0.94 / u_ssn),
        sci >= 0.84,  log(0.05 / pmin(0.01, u_ssn * 50.0)),
        sci >= 0.60,  log(0.008 / pmin(0.05, u_ssn * 500.0)),
        rep(TRUE, length(sci)), log(0.015 / 0.999) + sci * 0.5
      )
    } else if (ftype == "dob_composite") {
      det <- if (!is.null(dob_detail)) dob_detail[ci] else rep("not_comparable", length(ci))
      llr <- fcase(
        det == "full_exact",                           10.0,
        det == "month_day_swapped",                     6.2,
        det == "year_month_exact" & sci >= 0.95,        6.75,
        det == "year_month_exact" & sci < 0.95,         4.5,
        det == "year_exact",                            4.25,
        det == "month_exact",                           2.35,
        det == "year_off_1_2" & effi >= 0.85,           5.2,
        det == "year_off_1_2",                          0.4,
        det == "ym_month_off_1",                        2.7,
        det == "ym_year_off_1_2",                       2.0,
        det == "mismatch",                             -3.8 * effi,
        default = 0.0
      )
    } else if (ftype == "phone") {
      llr <- fcase(
        sci >= 0.99, 11.0,
        sci >= 0.70,  6.0,
        rep(TRUE, length(sci)), -3.0 + sci * 0.5
      )
    } else if (ftype == "zip") {
      llr <- fcase(
        sci >= 0.99, 4.5,
        sci >= 0.65, 2.0,
        rep(TRUE, length(sci)), -2.5 + sci * 0.5
      )
    } else if (ftype == "fuzzy_string") {
      llr <- fcase(
        sci >= 0.95, 5.5,
        sci >= 0.75, ((sci - 0.75) / 0.20) * 5.5,
        rep(TRUE, length(sci)), -2.5 + sci * 0.5
      )
    } else if (ftype == "exact") {
      llr <- ifelse(sci >= 0.99, 8.0, -3.5)
    }

    log_odds[ci] <- log_odds[ci] + llr
  }

  suf_pen_llr <- if (!is.null(scoring_cfg$suffix_conflict_llr)) as.numeric(scoring_cfg$suffix_conflict_llr) else 2.0
  log_odds <- log_odds - ifelse(suffix_conflict, suf_pen_llr, 0.0)

  temp <- if (!is.null(scoring_cfg$bayesian_temperature)) max(0.05, as.numeric(scoring_cfg$bayesian_temperature)) else 3.0
  plogis(log_odds / temp)
}
