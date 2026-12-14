#' Load parquet files from remote URLs
#'
#' @description This function is intended for internal use and may be unexported in a future release.
#' @param url A vector of URLs to load into memory. If more than one URL provided, will row-bind them.
#' @param seasons A numeric vector of years that will be used to filter the dataframe's `season` column. If `TRUE` (default), does not filter.
#' @param rounds A numeric vector of rounds that will be used to filter the dataframe's `round` column. If `TRUE` (default), does not filter.
#' @param use_disk_cache Logical. If TRUE, uses persistent disk cache for faster repeated loads.
#' @param columns Optional character vector of column names to read. If NULL (default),
#'   reads all columns. Filter columns (season, round, round_number, week) are
#'   auto-included when filtering is active.
#' @param abort_on_transient Logical. If TRUE, a result with zero rows caused by
#'   failed (non-404) downloads aborts with a `vb_error_transient` error instead
#'   of returning an empty frame with a warning. A confirmed 404 (file not
#'   published) still returns empty. Default FALSE.
#' @param ... Additional arguments (currently unused).
#'
#' @return A tibble
#' @keywords internal
#' @importFrom data.table rbindlist setDT
#' @importFrom tibble as_tibble
load_from_url <- function(url, ..., seasons = TRUE, rounds = TRUE, use_disk_cache = FALSE, columns = NULL,
                          abort_on_transient = FALSE) {
  url <- as.character(url)

  cache_opts <- get_disk_cache_options()
  use_cache <- use_disk_cache && cache_opts$enabled
  max_age <- cache_opts$max_age_days

  # Auto-include filter columns when columns is specified and filtering is active
  read_cols <- columns
  if (!is.null(read_cols)) {
    if (!isTRUE(seasons)) read_cols <- union(read_cols, "season")
    if (!isTRUE(rounds))  read_cols <- union(read_cols, c("round", "round_number", "week"))
  }

  if (length(url) == 1) {
    out <- parquet_from_url_cached(url, use_cache = use_cache, max_age_days = max_age,
                                   columns = read_cols, seasons = seasons, rounds = rounds)
  } else {
    out <- parquet_from_urls_parallel(url, use_cache = use_cache, max_age_days = max_age,
                                      columns = read_cols, seasons = seasons, rounds = rounds)
  }

  if (abort_on_transient && nrow(out) == 0 && identical(attr(out, "skip_reason"), "transient")) {
    .vb_abort(
      c("Nothing was loaded: every download failed (not a 404) for {length(url)} URL{?s}, e.g. {.url {basename(url[1])}}.",
        "i" = "This is a network failure, not an empty dataset. Retry, or check GitHub release availability."),
      "vb_error_transient",
      .envir = environment()
    )
  }

  if (nrow(out) == 0 && length(url) > 0) {
    cli::cli_warn("No data loaded from {length(url)} URL{?s}. Check seasons/rounds or use {.fn clear_skip_markers} to retry previously failed files.")
  }

  # Filter by season/round if specific values requested
  if (!isTRUE(seasons)) {
    if (!is.numeric(seasons)) cli::cli_abort("{.arg seasons} must be numeric, not {.cls {class(seasons)}}")
    if ("season" %in% names(out)) out <- out[out$season %in% seasons, ]
  }
  if (!isTRUE(rounds)) {
    if (!is.numeric(rounds)) cli::cli_abort("{.arg rounds} must be numeric, not {.cls {class(rounds)}}")
    if ("round" %in% names(out) && !all(is.na(out$round))) {
      out <- out[out$round %in% rounds, ]
    } else if ("round_number" %in% names(out) && !all(is.na(out$round_number))) {
      out <- out[out$round_number %in% rounds, ]
    } else if ("week" %in% names(out) && !all(is.na(out$week))) {
      out <- out[out$week %in% rounds, ]
    } else if (nrow(out) > 0 && !setequal(rounds, AFL_ALL_ROUNDS)) {
      # Only warn when specific rounds were requested but no round column exists.
      # When rounds = AFL_ALL_ROUNDS (from validate_rounds(TRUE)), filtering is a no-op anyway.
      cli::cli_warn("Round filtering requested but no round column found in data. Returning unfiltered. Available columns: {.val {head(names(out), 10)}}")
    }
  }

  # Drop auto-added filter columns that weren't originally requested
  if (!is.null(columns)) {
    out <- .select_present_columns(out, columns, url)
  }

  out <- tibble::as_tibble(out)

  return(out)
}

#' Select the requested columns that are present in a data.table
#'
#' Partial matches are returned silently. If none of the requested columns
#' exist (and the data has rows) a warning is emitted and the data is returned
#' unchanged.
#'
#' @param dt A data.table
#' @param columns Character vector of requested column names
#' @param url Source URL, used only in the warning
#' @return A data.table
#' @keywords internal
#' @noRd
.select_present_columns <- function(dt, columns, url = NULL) {
  cols_present <- intersect(columns, names(dt))
  if (length(cols_present) == 0L) {
    if (nrow(dt) > 0L) {
      src <- if (is.null(url)) "data" else basename(url)
      cli::cli_warn("None of the requested columns ({.val {columns}}) found in {src}. Available: {.val {head(names(dt), 10)}}")
    }
    return(dt)
  }
  dt[, ..cols_present]
}

#' Read one or more local parquet files with Arrow C++ column & predicate pushdown
#'
#' Pushes `seasons`, `rounds`, and `columns` into `arrow::open_dataset()` so
#' filtered rows (e.g. a single round out of multi-season `_all.parquet` files)
#' are never materialized in R, and releases Arrow's C++ memory pool on exit.
#'
#' @param paths Character vector of existing local parquet paths.
#' @param columns Optional character vector of column names to select.
#' @param seasons Numeric season filter or `TRUE` (no filter).
#' @param rounds Numeric round filter or `TRUE` (no filter).
#' @return A `data.table`, or `NULL` if Arrow dataset read fails (caller falls back).
#' @keywords internal
#' @noRd
.read_local_parquets_arrow <- function(paths, columns = NULL, seasons = TRUE, rounds = TRUE) {
  on.exit(
    tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL),
    add = TRUE
  )
  .is_num_field <- function(schema, col) {
    fld <- tryCatch(schema$GetFieldByName(col), error = function(e) NULL)
    if (is.null(fld)) return(FALSE)
    grepl("^(int|uint|float|double|halffloat|decimal)", tolower(fld$type$ToString()))
  }

  tryCatch({
    ds <- arrow::open_dataset(paths, format = "parquet", unify_schemas = TRUE)
    schema <- ds$schema
    schema_cols <- schema$names
    q <- ds

    # Push season filter into Arrow C++ when column is numeric
    if (!isTRUE(seasons) && is.numeric(seasons) &&
        "season" %in% schema_cols && .is_num_field(schema, "season")) {
      s_vals <- as.numeric(seasons)
      q <- dplyr::filter(q, .data$season %in% !!s_vals)
    }

    # Push round filter into Arrow C++ when a single unambiguous numeric round column exists
    if (!isTRUE(rounds) && is.numeric(rounds) && !setequal(rounds, AFL_ALL_ROUNDS)) {
      r_cols <- intersect(c("round", "round_number", "week"), schema_cols)
      if (length(r_cols) == 1L && .is_num_field(schema, r_cols)) {
        r_vals <- as.numeric(rounds)
        r_col <- r_cols[[1L]]
        q <- dplyr::filter(q, .data[[r_col]] %in% !!r_vals)
      }
    }

    if (!is.null(columns)) {
      q <- dplyr::select(q, dplyr::any_of(columns))
    }

    out <- dplyr::collect(q)
    rm(q, ds)
    data.table::setDT(out)
    out
  }, error = function(e) {
    cli::cli_warn("Batch read of {length(paths)} local file{?s} failed, falling back to sequential: {conditionMessage(e)}")
    NULL
  })
}

#' Download multiple parquet files in parallel using curl
#'
#' Always checks local `torpdata/data/` first for each URL (with smart
#' staleness), then optionally checks disk cache, then downloads missing
#' files in parallel. Local files are batch-read via `arrow::open_dataset()`
#' with C++ predicate/column pushdown for speed and low memory usage.
#' Downloaded data is auto-saved to local storage.
#'
#' @param urls Character vector of URLs
#' @param use_cache Logical. If TRUE, also check/write the `~/.torp/cache/` disk cache.
#' @param max_age_days Maximum disk cache age in days.
#' @param columns Optional character vector of column names to select.
#' @param seasons Optional numeric season filter pushed to Arrow C++ (or `TRUE`).
#' @param rounds Optional numeric round filter pushed to Arrow C++ (or `TRUE`).
#'
#' @return A data.table with all files combined
#' @keywords internal
#' @importFrom curl multi_download
#' @importFrom data.table rbindlist setDT
parquet_from_urls_parallel <- function(urls, use_cache = FALSE, max_age_days = DISK_CACHE_DEFAULT_AGE_DAYS,
                                       columns = NULL, seasons = TRUE, rounds = TRUE) {
  on.exit(
    tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL),
    add = TRUE
  )
  n <- length(urls)

  # --- Phase 1: Resolve each URL to a local file path or mark for download ---
  local_paths <- character(n)     # local path if available, "" otherwise
  needs_download <- logical(n)    # pre-allocated flag vector

  n_skipped <- 0L
  for (i in seq_len(n)) {
    # Skip known-bad files (negative cache)
    if (is_download_skippable(urls[i])) {
      n_skipped <- n_skipped + 1L
      next
    }

    # Check local torpdata/data/ (smart staleness)
    local_max_age <- local_max_age_for_url(urls[i])
    if (is_locally_stored(urls[i], local_max_age)) {
      lp <- get_local_path(urls[i])
      if (!is.null(lp) && file.exists(lp) && file.size(lp) >= MIN_PARQUET_BYTES) {
        local_paths[i] <- lp
        next
      }
    }

    # Check disk cache (opt-in)
    if (use_cache && is_disk_cached(urls[i], max_age_days)) {
      cp <- get_disk_cache_path(urls[i])
      if (!is.null(cp) && file.exists(cp) && file.size(cp) >= MIN_PARQUET_BYTES) {
        local_paths[i] <- cp
        next
      }
    }

    needs_download[i] <- TRUE
  }
  download_indices <- which(needs_download)

  if (n_skipped > 0) {
    cli::cli_inform("Skipped {n_skipped} previously failed URL{?s}. Use {.fn clear_skip_markers} to retry.")
  }

  # --- Phase 2: Batch-read all local files with open_dataset() ---
  valid_paths <- local_paths[nchar(local_paths) > 0]
  local_dt <- data.table::data.table()

  if (length(valid_paths) > 0) {
    local_dt <- .read_local_parquets_arrow(
      valid_paths, columns = columns, seasons = seasons, rounds = rounds
    )

    # Sequential fallback (outside tryCatch to avoid nested error handler issues with Arrow)
    if (is.null(local_dt)) {
      parts <- lapply(valid_paths, function(p) {
        tryCatch({
          if (!is.null(columns)) {
            d <- arrow::read_parquet(p, col_select = dplyr::any_of(columns))
          } else {
            d <- arrow::read_parquet(p)
          }
          data.table::setDT(d)
          d
        }, error = function(e) {
          cli::cli_warn("Failed to read local file {.path {basename(p)}}: {conditionMessage(e)}")
          NULL
        })
      })
      # Only read errors (NULL) count as failures; valid empty files add zero rows silently
      n_failed <- sum(vapply(parts, is.null, logical(1)))
      if (n_failed > 0) {
        cli::cli_warn("{n_failed} of {length(valid_paths)} local file{?s} failed to read. Results may be incomplete.")
      }
      local_dt <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    }
  }

  # --- Phase 3: Download missing files in parallel ---
  dl_dt <- data.table::data.table()
  transient_failed <- character(0)

  if (length(download_indices) > 0) {
    urls_to_dl <- urls[download_indices]
    tmp_files <- vapply(urls_to_dl, function(u) tempfile(fileext = ".parquet"), character(1))

    cli::cli_inform("Downloading {length(urls_to_dl)} file{?s} in parallel...")
    dl <- tryCatch(
      curl::multi_download(urls_to_dl, destfiles = tmp_files),
      error = function(e) {
        if (nrow(local_dt) == 0) {
          .vb_abort("Download failed and no local data available: {conditionMessage(e)}",
                    "vb_error_transient", .envir = environment())
        }
        cli::cli_warn("Download failed (using local data only): {conditionMessage(e)}")
        NULL
      }
    )

    if (!is.null(dl)) {
      dl_parts <- list()

      for (j in seq_along(download_indices)) {
        idx <- download_indices[j]
        if (isTRUE(dl$success[j]) && file.exists(tmp_files[j]) &&
            file.size(tmp_files[j]) >= MIN_PARQUET_BYTES) {
          tryCatch({
            dt <- arrow::read_parquet(tmp_files[j])
            data.table::setDT(dt)

            if (nrow(dt) > 0) {
              # Apply column selection
              if (!is.null(columns)) {
                dl_parts[[length(dl_parts) + 1L]] <- .select_present_columns(dt, columns, urls[idx])
              } else {
                dl_parts[[length(dl_parts) + 1L]] <- dt
              }

              # Save full data to local storage (best-effort)
              write_local_parquet(urls[idx], dt)

              # Also cache to disk if enabled
              if (use_cache) write_disk_cache(urls[idx], dt)
            }
          }, error = function(e) {
            cli::cli_warn("Failed to read downloaded file {.url {basename(urls[idx])}}: {conditionMessage(e)}")
            # Do NOT mark as skippable -- this was a read error, not a missing file (404)
            transient_failed[[length(transient_failed) + 1L]] <<- urls[idx]
          })
        } else {
          # Only mark as skippable for HTTP 404, not transient errors
          status <- dl$status_code[j]
          if (!is.na(status) && status == 404) {
            mark_download_skippable(urls[idx])
          } else if (!isTRUE(dl$success[j])) {
            cli::cli_warn("Failed to download {.url {urls[idx]}}")
            transient_failed <- c(transient_failed, urls[idx])
          } else {
            # curl reported success but the destination file is missing or
            # undersized (e.g. connection reset after headers, disk-full
            # write, proxy truncation). This is neither "already have it"
            # nor a confirmed-absent 404 -- treat it the same as any other
            # transient download failure rather than silently dropping it.
            cli::cli_warn("Downloaded file for {.url {urls[idx]}} is missing or truncated (< {MIN_PARQUET_BYTES} bytes)")
            transient_failed <- c(transient_failed, urls[idx])
          }
        }
      }

      unlink(tmp_files)

      if (length(dl_parts) > 0) {
        dl_dt <- data.table::rbindlist(dl_parts, use.names = TRUE, fill = TRUE)
      }

      # torp H2: a non-404 download/read failure is ambiguous (transient),
      # never "this file has zero rows". Raise rather than silently return
      # the URLs that DID succeed -- callers must not cache a partial result.
      # VERSEBUS_STRICT=1 (pipeline/CI entry scripts) keeps that hard abort;
      # interactive/non-strict sessions fall back to warn-and-skip so a
      # multi-URL call doesn't hard-fail entirely over one flaky file,
      # mirroring the `strict` gate in .load_with_cache().
      if (length(transient_failed) > 0) {
        if (.strict_mode()) {
          .vb_abort(
            "Failed to download {length(transient_failed)} file{?s} (non-404/transient): {.url {basename(transient_failed)}}",
            "vb_error_transient",
            .envir = environment()
          )
        }
        cli::cli_warn(
          "Failed to download {length(transient_failed)} file{?s} (non-404/transient), proceeding with partial data: {.url {basename(transient_failed)}}"
        )
      }
    }
  }

  # --- Phase 4: Combine local + downloaded ---
  if (nrow(local_dt) == 0 && nrow(dl_dt) == 0) {
    empty <- data.table::data.table()
    # Tag an empty result that came from failed (non-404) downloads so
    # load_from_url() can tell it from "nothing published" (issue #314).
    if (length(transient_failed) > 0) attr(empty, "skip_reason") <- "transient"
    return(empty)
  }
  if (nrow(dl_dt) == 0) return(local_dt)
  if (nrow(local_dt) == 0) return(dl_dt)

  data.table::rbindlist(list(local_dt, dl_dt), use.names = TRUE, fill = TRUE)
}

#' Load parquet file from a remote connection with local-first loading
#'
#' Always checks local `torpdata/data/` first (with smart staleness), then
#' optionally checks the disk cache, then downloads. Downloaded data is
#' auto-saved to local storage for next time.
#'
#' @param url A character URL
#' @param use_cache Logical. If TRUE, also check/write the `~/.torp/cache/` disk cache.
#' @param max_age_days Maximum age for disk cache files in days.
#' @param columns Optional character vector of column names to select.
#'
#' @return A data frame
#' @keywords internal
#' @importFrom cli cli_warn cli_abort
#' @importFrom data.table data.table setDT
parquet_from_url_cached <- function(url, use_cache = TRUE, max_age_days = DISK_CACHE_DEFAULT_AGE_DAYS,
                                    columns = NULL, seasons = TRUE, rounds = TRUE) {
  on.exit(
    tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL),
    add = TRUE
  )
  # 0. Negative cache — skip known-bad URLs
  if (is_download_skippable(url)) {
    cli::cli_warn(c(
      "Skipping previously failed URL: {.url {basename(url)}}",
      "i" = "Run {.fn clear_skip_markers} to retry."
    ))
    return(data.table::data.table())
  }

  push_pred <- (!isTRUE(seasons) && is.numeric(seasons)) ||
    (!isTRUE(rounds) && is.numeric(rounds) && !setequal(rounds, AFL_ALL_ROUNDS))

  # 1. ALWAYS check local torpdata/data/ first (smart staleness per URL)
  local_max_age <- local_max_age_for_url(url)
  if (is_locally_stored(url, local_max_age)) {
    lp <- get_local_path(url)
    if (push_pred && !is.null(lp) && file.exists(lp)) {
      local_data <- .read_local_parquets_arrow(lp, columns = columns, seasons = seasons, rounds = rounds)
      if (!is.null(local_data)) return(local_data)
    }
    local_data <- read_local_parquet(url, columns = columns)
    if (!is.null(local_data)) {
      data.table::setDT(local_data)
      return(local_data)
    }
  }

  # 2. Check disk cache (opt-in)
  if (use_cache && is_disk_cached(url, max_age_days)) {
    cp <- get_disk_cache_path(url)
    if (push_pred && !is.null(cp) && file.exists(cp)) {
      cached_data <- .read_local_parquets_arrow(cp, columns = columns, seasons = seasons, rounds = rounds)
      if (!is.null(cached_data)) return(cached_data)
    }
    cached_data <- read_disk_cache(url, columns = columns)
    if (!is.null(cached_data)) {
      data.table::setDT(cached_data)
      return(cached_data)
    }
  }

  # 3. Download from URL
  result <- parquet_from_url(url)

  # Mark as skippable only for confirmed 404s (not transient errors)
  if (nrow(result) == 0) {
    if (identical(attr(result, "skip_reason"), "not_found")) {
      mark_download_skippable(url)
    }
    return(result)
  }

  # Auto-save full data to local storage
  write_local_parquet(url, result)

  # Also cache to disk cache if enabled
  if (use_cache) {
    write_disk_cache(url, result)
  }

  # Apply column selection on the downloaded data
  if (!is.null(columns)) {
    result <- .select_present_columns(result, columns, url)
  }

  return(result)
}

#' Load parquet file from a remote connection
#'
#' @description This function is intended for internal use and may be unexported in a future release.
#' @param url A character URL
#'
#' @return A data frame
#' @keywords internal
#' @importFrom cli cli_warn cli_abort
#' @importFrom data.table data.table setDT
parquet_from_url <- function(url) {
  # Validate URL format
  if (!is.character(url) || length(url) != 1 || nchar(url) == 0) {
    cli::cli_abort("URL must be a single non-empty character string")
  }

  if (!grepl("^https?://", url)) {
    cli::cli_abort("URL must start with http:// or https://")
  }

  tryCatch({
    # Arrow can read parquet directly from URL. Retries transient failures
    # (GitHub's release-asset CDN throws sporadic 5xx errors -- torpdata#66/
    # #68) with a short backoff; a confirmed 404 is never worth retrying.
    load <- .vb_retry(
      function() arrow::read_parquet(url),
      should_retry = function(e) !.error_is_absent(e, url)
    )

    # Validate that we got actual data
    if (is.null(load)) {
      cli::cli_warn("No data returned from {.url {url}}")
      return(data.table::data.table())
    }

    data.table::setDT(load)
    return(load)

  }, error = function(e) {
    error_msg <- conditionMessage(e)

    if (.error_is_absent(e, url)) {
      # Confirmed absent -- legitimate (e.g. a round not yet published, or a
      # candidate rating vintage on its first build). Empty frame here really
      # does mean "nothing to load", not "unknown".
      cli::cli_warn("Data file not found at {.url {url}} - file may not exist for this season/round combination")
      result <- data.table::data.table()
      attr(result, "skip_reason") <- "not_found"
      return(result)
    }

    # Any other failure (timeout, connection, unexpected) is ambiguous.
    # torp H2/P1: never silently collapse this to an empty data.frame -- a
    # caller mistaking "network blip" for "genuinely zero rows" is exactly
    # what turns a transient GitHub hiccup into permanent data loss upstream
    # (accumulator merges, in-memory caching of the hole). Raise instead --
    # except outside strict/CI mode (VERSEBUS_STRICT=1), where we match
    # .load_with_cache()'s leniency and degrade to an empty, tagged result
    # instead of hard-aborting a single interactive/multi-season call.
    if (.strict_mode()) {
      .vb_abort(
        "Failed to load data from {.url {url}}: {error_msg}",
        "vb_error_transient",
        .envir = environment()
      )
    }

    cli::cli_warn("Failed to load data from {.url {url}}: {error_msg}")
    result <- data.table::data.table()
    attr(result, "skip_reason") <- "transient"
    return(result)
  })
}
