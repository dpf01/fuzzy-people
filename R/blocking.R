suppressPackageStartupMessages({
  library(data.table)
  library(stringdist)
})

# Extract (row_idx, key_val) data.table for a single blocking key spec
extract_single_key_dt <- function(prep, key_spec, side = c("d1", "d2"), nick_map = NULL, row_mask = NULL) {
  side <- match.arg(side)
  fname <- key_spec$field
  tr <- key_spec$transform
  p <- prep[[fname]]
  if (is.null(p)) stop("Blocking key references unknown field: ", fname)

  n <- if (!is.null(p$clean)) length(p$clean) else length(p$y)
  idx <- if (is.null(row_mask)) seq_len(n) else which(row_mask)
  if (length(idx) == 0L) return(data.table(row_idx = integer(0), kval = character(0)))

  if (tr == "exact") {
    v <- p$clean[idx]
    keep <- nzchar(v)
    return(data.table(row_idx = idx[keep], kval = v[keep]))
  }

  if (tr == "prefix3") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 3L
    return(data.table(row_idx = idx[keep], kval = substr(v[keep], 1L, 3L)))
  }

  if (tr == "prefix4") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 4L
    return(data.table(row_idx = idx[keep], kval = substr(v[keep], 1L, 4L)))
  }

  if (tr == "prefix5") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 5L
    return(data.table(row_idx = idx[keep], kval = substr(v[keep], 1L, 5L)))
  }

  if (tr == "last4") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 4L
    vk <- v[keep]
    nc <- nchar(vk)
    return(data.table(row_idx = idx[keep], kval = substr(vk, nc - 3L, nc)))
  }

  if (tr == "last7") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 7L
    vk <- v[keep]
    nc <- nchar(vk)
    return(data.table(row_idx = idx[keep], kval = substr(vk, nc - 6L, nc)))
  }

  if (tr == "zip5") {
    v <- p$clean[idx]
    keep <- nchar(v) >= 5L
    return(data.table(row_idx = idx[keep], kval = substr(v[keep], 1L, 5L)))
  }

  if (tr == "soundex") {
    v <- p$clean[idx]
    keep <- nzchar(v)
    return(data.table(row_idx = idx[keep], kval = phonetic(v[keep], method = "soundex")))
  }

  if (tr == "first_initial") {
    v <- p$first_initial[idx]
    keep <- nzchar(v)
    return(data.table(row_idx = idx[keep], kval = v[keep]))
  }

  if (tr == "token_exact") {
    dt_all <- rbindlist(list(
      data.table(row_idx = idx, kval = p$tok1[idx])[nchar(kval) >= 2L],
      data.table(row_idx = idx, kval = p$tok2[idx])[nchar(kval) >= 2L],
      data.table(row_idx = idx, kval = p$tok_last[idx])[nchar(kval) >= 2L]
    ))
    return(unique(dt_all))
  }

  if (tr == "token_soundex") {
    dt_all <- rbindlist(list(
      data.table(row_idx = idx, kval = p$sx1[idx])[nzchar(kval)],
      data.table(row_idx = idx, kval = p$sx2[idx])[nzchar(kval)],
      data.table(row_idx = idx, kval = p$sx_last[idx])[nzchar(kval)]
    ))
    return(unique(dt_all))
  }

  if (tr == "token_nickname_group") {
    if (is.null(nick_map) || length(nick_map$name_to_groups) == 0L) {
      return(data.table(row_idx = integer(0), kval = character(0)))
    }
    gmap <- nick_map$name_to_groups
    dt_tok <- unique(rbindlist(list(
      data.table(row_idx = idx, tok = p$tok1[idx])[nzchar(tok)],
      data.table(row_idx = idx, tok = p$tok2[idx])[nzchar(tok)]
    )))
    dt_tok <- dt_tok[tok %chin% names(gmap)]
    if (nrow(dt_tok) == 0L) return(data.table(row_idx = integer(0), kval = character(0)))
    dt_tok[, gstr := unname(gmap[tok])]
    # Expand multi-group tokens (rare, separated by '|')
    has_pipe <- grepl("|", dt_tok$gstr, fixed = TRUE)
    if (any(has_pipe)) {
      single_dt <- dt_tok[!has_pipe, .(row_idx, kval = gstr)]
      multi_dt <- dt_tok[has_pipe, .(kval = unlist(strsplit(gstr, "|", fixed = TRUE))), by = row_idx]
      return(unique(rbindlist(list(single_dt, multi_dt))))
    }
    return(unique(dt_tok[, .(row_idx, kval = gstr)]))
  }

  if (tr == "dob_year") {
    y <- p$y[idx]
    keep <- !is.na(y)
    return(data.table(row_idx = idx[keep], kval = as.character(y[keep])))
  }

  if (tr == "dob_year_pm1") {
    y <- p$y[idx]
    keep <- !is.na(y)
    if (!any(keep)) return(data.table(row_idx = integer(0), kval = character(0)))
    if (side == "d1") {
      return(data.table(row_idx = idx[keep], kval = as.character(y[keep])))
    } else {
      yk <- y[keep]
      ik <- idx[keep]
      return(rbindlist(list(
        data.table(row_idx = ik, kval = as.character(yk - 1L)),
        data.table(row_idx = ik, kval = as.character(yk + 1L))
      )))
    }
  }

  if (tr == "dob_month") {
    m <- p$m[idx]
    keep <- !is.na(m)
    return(data.table(row_idx = idx[keep], kval = sprintf("%02d", m[keep])))
  }

  if (tr == "dob_year_month") {
    y <- p$y[idx]; m <- p$m[idx]
    keep <- !is.na(y) & !is.na(m)
    return(data.table(row_idx = idx[keep], kval = sprintf("%04d-%02d", y[keep], m[keep])))
  }

  stop("Unsupported blocking transform: ", tr)
}

build_composite_block_dt <- function(prep, keys_cfg, side, nick_map, row_mask = NULL) {
  parts <- lapply(keys_cfg, function(ks) {
    extract_single_key_dt(prep, ks, side = side, nick_map = nick_map, row_mask = row_mask)
  })
  if (any(vapply(parts, nrow, integer(1L)) == 0L)) {
    return(data.table(row_idx = integer(0), bkey = character(0)))
  }

  acc <- parts[[1L]]
  setnames(acc, "kval", "bkey")
  if (length(parts) > 1L) {
    for (j in 2:length(parts)) {
      nxt <- parts[[j]]
      setnames(nxt, "kval", "kval_next")
      acc <- merge(acc, nxt, by = "row_idx", allow.cartesian = TRUE)
      if (nrow(acc) == 0L) return(data.table(row_idx = integer(0), bkey = character(0)))
      acc[, bkey := paste0(bkey, "|", kval_next)]
      acc[, kval_next := NULL]
    }
  }
  unique(acc)
}

build_d1_block_index <- function(prep1, blocking_cfg, nick_map = NULL, verbose = TRUE) {
  max_bucket <- if (!is.null(blocking_cfg$max_bucket_size)) as.integer(blocking_cfg$max_bucket_size) else 10000L
  passes <- blocking_cfg$passes
  if (is.null(passes) || length(passes) == 0L) {
    stop("No blocking passes configured.")
  }

  idx_list <- vector("list", length(passes))
  for (i in seq_along(passes)) {
    pass <- passes[[i]]
    pname <- if (!is.null(pass$name)) pass$name else paste0("pass_", i)
    b1 <- build_composite_block_dt(prep1, pass$keys, side = "d1", nick_map = nick_map, row_mask = NULL)
    if (nrow(b1) == 0L) {
      idx_list[[i]] <- b1
      next
    }

    b1[, bucket_n := .N, by = bkey]
    dropped <- sum(b1$bucket_n > max_bucket)
    if (dropped > 0L) {
      b1 <- b1[bucket_n <= max_bucket]
    }
    b1[, bucket_n := NULL]
    setkey(b1, bkey)
    idx_list[[i]] <- b1
    if (verbose) {
      cat(sprintf("  [index] %-32s: %s keys\n", pname, format(nrow(b1), big.mark = ",")))
    }
  }
  gc(FALSE)
  idx_list
}

generate_candidates_for_batch <- function(
  d1_index,
  prep2,
  blocking_cfg,
  nick_map = NULL,
  mode = "cross_dataset",
  batch_mask = NULL,
  verbose = TRUE
) {
  passes <- blocking_cfg$passes
  pair_list <- vector("list", length(passes))

  for (i in seq_along(passes)) {
    pass <- passes[[i]]
    pname <- if (!is.null(pass$name)) pass$name else paste0("pass_", i)
    b1 <- d1_index[[i]]
    if (is.null(b1) || nrow(b1) == 0L) {
      if (verbose) cat(sprintf("  [block] %-32s: 0 pairs\n", pname))
      next
    }

    d2_mask <- batch_mask
    if (isTRUE(pass$only_when_d2_missing_dob_year) && !is.null(prep2$dob)) {
      miss_y <- is.na(prep2$dob$y)
      d2_mask <- if (is.null(d2_mask)) miss_y else (d2_mask & miss_y)
    }

    b2 <- build_composite_block_dt(prep2, pass$keys, side = "d2", nick_map = nick_map, row_mask = d2_mask)
    if (nrow(b2) == 0L) {
      if (verbose) cat(sprintf("  [block] %-32s: 0 pairs\n", pname))
      next
    }

    setkey(b2, bkey)
    joined <- b1[b2, on = "bkey", nomatch = NULL, allow.cartesian = TRUE]
    if (nrow(joined) == 0L) {
      if (verbose) cat(sprintf("  [block] %-32s: 0 pairs\n", pname))
      next
    }

    pairs <- joined[, .(d2_idx = i.row_idx, d1_idx = row_idx)]
    rm(joined, b2)
    if (mode == "self_dedup") {
      pairs <- pairs[d2_idx < d1_idx]
    }
    pairs <- unique(pairs)
    pair_list[[i]] <- pairs

    if (verbose) {
      cat(sprintf("  [block] %-32s: %s pairs\n", pname, format(nrow(pairs), big.mark = ",")))
    }
  }

  non_empty <- Filter(Negate(is.null), pair_list)
  rm(pair_list)
  if (length(non_empty) == 0L) {
    return(data.table(d2_idx = integer(0), d1_idx = integer(0)))
  }
  all_pairs <- rbindlist(non_empty)
  rm(non_empty)
  all_pairs <- unique(all_pairs)
  if (verbose) {
    cat(sprintf("  [block] TOTAL unique candidate pairs : %s\n", format(nrow(all_pairs), big.mark = ",")))
  }
  all_pairs
}

generate_candidates <- function(
  prep1,
  prep2,
  blocking_cfg,
  nick_map = NULL,
  mode = "cross_dataset",
  verbose = TRUE
) {
  d1_index <- build_d1_block_index(prep1, blocking_cfg, nick_map = nick_map, verbose = FALSE)
  generate_candidates_for_batch(
    d1_index = d1_index,
    prep2 = prep2,
    blocking_cfg = blocking_cfg,
    nick_map = nick_map,
    mode = mode,
    batch_mask = NULL,
    verbose = verbose
  )
}
