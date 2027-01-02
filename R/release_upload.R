# Release-asset writes that never delete before they replace
# ============================================================================
#
# `piggyback::pb_upload(overwrite = TRUE)` -- and the default
# `overwrite = "use_timestamps"` whenever the local file is newer -- DELETES
# the existing asset, then uploads. If the upload then fails, the release is
# left without the file. On 2026-09-17 that emptied wheather's cache release
# for three weeks. Here it is worse: the accumulating writers (locked
# predictions, injury history, chains/pbp, ratings) read their asset back, and
# a missing one takes the "first run of the season" branch -- publishing a
# cut-down file over the history. The guard meant to stop that,
# `vb_confirm_absent()`, PASSES after a failed delete-then-upload, because the
# delete itself made the asset absent.
#
# piggyback 0.1.5 also does not raise when the upload POST fails: it retries
# and then only warns (and only with progress on). So "pb_upload() returned"
# has never meant "the file is on the release"; the listing decides here.
#
# Audit: vault/plans/CLOBBER-AUDIT-2026-10-08.md. Same scheme as pannadata's
# scripts/versebus.sh (vb_sh_safe_upload / vb_sh_restore), so the temp names
# match across verses.

RELEASE_TMP_PREFIX <- "vbnew-"

# gh::gh() with gh's HTTP cache off for this one call. gh caches every GET
# (httr2::req_cache) and GitHub allows 60 s of reuse (max-age=60), so a
# listing fetched before an upload kept serving the pre-upload copy for up to
# a minute -- the whole of the ~65 s each safe_release_upload() spent polling
# in CI from 2026-10-08 (torp#248) on. See .vb_with_fresh_listing().
.gh_uncached <- function(...) {
  op <- options(gh_cache = FALSE)
  on.exit(options(op), add = TRUE)
  gh::gh(...)
}

# The asset record piggyback's upload POST returned, or NULL. pb_upload()
# returns invisible(list(<httr response>)) per file; GitHub answers 201 with
# the asset JSON (id, name, size, state). Anything else -- a failed POST that
# piggyback only warned about, a skipped upload, a changed return shape --
# yields NULL and the caller falls back to finding the asset by name.
.uploaded_asset_record <- function(out, tmp_name) {
  tryCatch({
    resp <- if (inherits(out, "response")) out else out[[1L]]
    if (!inherits(resp, "response") || !identical(as.integer(resp$status_code), 201L)) return(NULL)
    js <- jsonlite::fromJSON(rawToChar(resp$content), simplifyVector = FALSE)
    if (!identical(js$name, tmp_name) || is.null(js$id)) return(NULL)
    js
  }, error = function(e) NULL)
}

#' List a release's assets including upload state
#'
#' `vb_list_assets()` (shared, vendored) has no `state` column, and a
#' half-finished upload ("starter") must not count as present.
#' @return data.frame(id, name, size, state)
#' @keywords internal
.release_assets_with_state <- function(repo, tag) {
  r <- .vb_split_repo(repo)
  rel <- tryCatch(
    .gh_uncached("GET /repos/{owner}/{repo}/releases/tags/{tag}",
                 owner = r$owner, repo = r$name, tag = tag),
    error = function(e) {
      if (vb_classify_error(e) == "absent") {
        .vb_abort("Release tag {.val {tag}} not found on {.val {repo}}",
                  "vb_error_absent", parent = e)
      }
      .vb_abort("Could not list assets for {repo}@{tag}: {conditionMessage(e)}",
                "vb_error_transient", parent = e)
    }
  )
  a <- if (is.null(rel$assets)) list() else rel$assets
  data.frame(
    id = vapply(a, function(x) as.numeric(x$id), numeric(1)),
    name = vapply(a, function(x) x$name, character(1)),
    size = vapply(a, function(x) as.numeric(x$size), numeric(1)),
    state = vapply(a, function(x) if (is.null(x$state)) NA_character_ else x$state, character(1)),
    stringsAsFactors = FALSE
  )
}

# Real data assets on a tag: not the manifest, not temp copies, not `exclude`.
.release_data_assets <- function(assets, exclude = character()) {
  n <- assets$name
  n[!startsWith(n, RELEASE_TMP_PREFIX) & n != "bus_manifest.json" & !(n %in% exclude)]
}

# Rows that are a temp copy of `name` left by an upload whose final rename
# never happened.
.release_tmp_copies <- function(assets, name) {
  assets[startsWith(assets$name, RELEASE_TMP_PREFIX) &
           endsWith(assets$name, paste0("--", name)), , drop = FALSE]
}

#' Upload a file to a release without ever deleting the old asset first
#'
#' Uploads under a temporary asset name, waits until GitHub reports it in
#' state `uploaded` at the local byte size, and only then deletes the old
#' asset (plus temp copies stranded by earlier runs) and renames the new one.
#' The check reads the asset by the id the upload returned
#' (`GET /releases/assets/{id}`), falling back to the release listing by name
#' when the upload response carries no usable id. Every read bypasses gh's HTTP
#' cache, which otherwise served a pre-upload listing for up to 60 s.
#' A failure before the delete leaves the old asset untouched. A failure of
#' the final rename leaves the data on the release under its temp name, which
#' [confirm_fresh_start()] refuses to treat as absent.
#'
#' @param path Local file to upload.
#' @param repo "owner/name".
#' @param tag Release tag (must exist).
#' @param name Asset name to publish as.
#' @param poll_delays Seconds to wait between listing polls for the upload.
#' @return Invisible asset id.
#' @keywords internal
safe_release_upload <- function(path, repo, tag, name = basename(path),
                                poll_delays = c(2, 3, 5, 10, 15, 30)) {
  size <- as.numeric(file.size(path))
  if (is.na(size)) cli::cli_abort("safe_release_upload: {.file {path}} does not exist")
  r <- .vb_split_repo(repo)
  # Unique per call from the pid and a microsecond clock -- not sample.int(),
  # which would advance .Random.seed and change the draws of a seeded
  # simulation that uploads mid-run.
  tmp_name <- sprintf("%s%s-%s-%d%s--%s", RELEASE_TMP_PREFIX,
                      Sys.getenv("GITHUB_RUN_ID", "local"),
                      Sys.getenv("GITHUB_RUN_ATTEMPT", "0"),
                      Sys.getpid(), sprintf("%.0f", as.numeric(Sys.time()) * 1e6), name)

  # Never serve piggyback a pre-upload listing (same as vb_publish()).
  restore_cache <- .vb_with_fresh_listing()
  on.exit(restore_cache(), add = TRUE)

  # 1. A fresh name: there is nothing to delete, so nothing can be lost here.
  up <- tryCatch(
    piggyback::pb_upload(path, repo = repo, tag = tag, name = tmp_name,
                         overwrite = FALSE, show_progress = FALSE),
    error = function(e) {
      .vb_abort("Upload of {.val {name}} (as {.val {tmp_name}}) failed; the existing asset is untouched: {conditionMessage(e)}",
                "vb_error_transient", parent = e)
    }
  )

  # 2. GitHub's own record of the asset, not pb_upload()'s return, decides
  #    whether it landed (piggyback only warns on a failed POST). With the id
  #    from the upload response, ask for that one asset; without it, look the
  #    temp name up in the listing. Either way the record must say `uploaded`
  #    at the local byte size. Uncached reads (.gh_uncached) usually confirm on
  #    the first poll; the delays cover a genuinely lagging API (torpdata#74).
  rec <- .uploaded_asset_record(up, tmp_name)
  up_id <- if (!is.null(rec)) as.numeric(rec$id) else NA_real_
  confirmed <- function(a) {
    !is.null(a) && identical(a$name, tmp_name) && identical(a$state, "uploaded") &&
      isTRUE(as.numeric(a$size) == size)
  }
  new_id <- NA_real_
  assets <- NULL
  last_err <- "none"
  for (d in c(0, poll_delays)) {
    if (d > 0) Sys.sleep(d)
    if (!is.na(up_id)) {
      a <- tryCatch(
        .gh_uncached("GET /repos/{owner}/{repo}/releases/assets/{id}",
                     owner = r$owner, repo = r$name, id = format(up_id, scientific = FALSE)),
        error = function(e) {
          last_err <<- conditionMessage(e)
          NULL
        })
      if (confirmed(a)) {
        new_id <- up_id
        break
      }
      next
    }
    assets <- tryCatch(.release_assets_with_state(repo, tag), error = function(e) {
      last_err <<- conditionMessage(e)
      NULL
    })
    if (is.null(assets)) next
    hit <- assets[assets$name == tmp_name & assets$state %in% "uploaded" &
                    assets$size == size, , drop = FALSE]
    if (nrow(hit) > 0L) {
      new_id <- hit$id[1L]
      break
    }
  }
  if (is.na(new_id)) {
    .vb_abort("{.val {tmp_name}} never reported as uploaded at {size} bytes (last read error: {last_err}); the existing {.val {name}} is untouched",
              "vb_error_transient")
  }

  # The swap needs the whole listing (the old asset's id, stranded temp
  # copies). Confirming by id skipped it, so read it now, uncached. A failed
  # read stops here, before anything is deleted.
  if (is.null(assets)) {
    assets <- tryCatch(.release_assets_with_state(repo, tag), error = function(e) {
      .vb_abort("{.val {tmp_name}} is uploaded but {repo}@{tag} could not be listed for the swap ({conditionMessage(e)}); the existing {.val {name}} is untouched",
                "vb_error_transient", parent = e)
    })
  }

  # NB: concurrent publishes of the SAME asset are unsupported -- this step
  # deletes every stranded temp copy of `name`, including one another run is
  # still about to rename.
  # 3. Only now remove the old asset and any stranded temp copies of it. A
  #    failed delete of the real name stops here: the rename would collide.
  #    Retry transient failures and verify via uncached GET on error: if
  #    GitHub deleted the asset on the backend before returning a 5xx/empty
  #    body (e.g. gh:::gh_error() -> "Can't retrieve empty body"), aborting
  #    here would strand the release without `name`.
  stale <- .release_tmp_copies(assets, name)
  old <- assets[assets$name == name |
                  (assets$id %in% stale$id & assets$name != tmp_name), , drop = FALSE]
  for (i in seq_len(nrow(old))) {
    del_id <- trimws(format(old$id[i], scientific = FALSE))
    err <- tryCatch({
      .vb_retry(function() {
        tryCatch(
          gh::gh("DELETE /repos/{owner}/{repo}/releases/assets/{id}",
                 owner = r$owner, repo = r$name, id = del_id),
          error = function(e) {
            if (identical(vb_classify_error(e), "absent")) {
              return(invisible(NULL))
            }
            chk <- tryCatch(
              .gh_uncached("GET /repos/{owner}/{repo}/releases/assets/{id}",
                           owner = r$owner, repo = r$name, id = del_id),
              error = function(ce) ce
            )
            if (inherits(chk, "error") && identical(vb_classify_error(chk), "absent")) {
              return(invisible(NULL))
            }
            stop(e)
          }
        )
      }, times = 3L, delays = c(5, 10))
      NULL
    }, error = function(e) e)
    if (!is.null(err)) {
      if (identical(old$name[i], name)) {
        .vb_abort("Could not delete the old {.val {name}} ({conditionMessage(err)}); the new copy stays on the release as {.val {tmp_name}}",
                  "vb_error_transient", parent = err)
      }
      cli::cli_warn("Could not delete stale temp asset {.val {old$name[i]}}: {conditionMessage(err)}")
    }
  }

  # 4. Rename into place. On error, check whether GitHub already renamed the
  #    asset server-side before returning a transient 5xx/empty body.
  new_id_str <- trimws(format(new_id, scientific = FALSE))
  tryCatch(
    .vb_retry(function() {
      tryCatch(
        gh::gh("PATCH /repos/{owner}/{repo}/releases/assets/{id}",
               owner = r$owner, repo = r$name, id = new_id_str, name = name),
        error = function(e) {
          chk <- tryCatch(
            .gh_uncached("GET /repos/{owner}/{repo}/releases/assets/{id}",
                         owner = r$owner, repo = r$name, id = new_id_str),
            error = function(ce) NULL
          )
          if (!is.null(chk) && identical(chk$name, name)) {
            return(invisible(chk))
          }
          stop(e)
        }
      )
    }, times = 3L, delays = c(5, 10)),
    error = function(e) {
      .vb_abort("Rename of {.val {tmp_name}} to {.val {name}} failed after the old asset was deleted; the data is on the release as {.val {tmp_name}}: {conditionMessage(e)}",
                "vb_error_integrity", parent = e)
    }
  )
  invisible(new_id)
}

#' Confirm an accumulating asset may be started fresh
#'
#' The guard every "first run / start fresh" branch must pass before
#' publishing a file that is normally read back and appended to. TRUE only
#' when the asset is absent, no temp copy of it is stranded on the release,
#' and the tag's `bus_manifest.json` has never listed it. An asset the
#' manifest lists but the release lacks was LOST, not never-made, and starting
#' fresh would publish a cut-down file over its history -- so that aborts
#' with `vb_error_integrity`, as does a stranded temp copy.
#'
#' Wraps [vb_confirm_absent()] (shared, vendored) rather than changing it.
#' To deliberately rebuild a lost asset from scratch, set the environment
#' variable `TORP_ALLOW_FRESH_START` to its asset name (comma-separate several)
#' or to `1` for all.
#'
#' @param repo "owner/name".
#' @param tag Release tag.
#' @param name Asset name, including extension.
#' @return TRUE when safe to start fresh, FALSE when the asset is present.
#'   Listing and manifest read failures propagate.
#' @keywords internal
confirm_fresh_start <- function(repo, tag, name) {
  if (!isTRUE(vb_confirm_absent(repo, tag, name))) return(FALSE)

  allowed <- trimws(strsplit(Sys.getenv("TORP_ALLOW_FRESH_START", ""), ",")[[1]])
  if ("1" %in% allowed || name %in% allowed) {
    cli::cli_alert_warning("TORP_ALLOW_FRESH_START set: starting {.val {name}} fresh without the lost-asset checks")
    stranded <- tryCatch(.release_tmp_copies(.release_assets_with_state(repo, tag), name)$name,
                         error = function(e) character())
    if (length(stranded) > 0L) {
      cli::cli_warn("Stranded temp cop{?y/ies} of {.val {name}} on {repo}@{tag} will be DELETED by the next publish: {.val {stranded}}")
    }
    return(TRUE)
  }

  assets <- tryCatch(.release_assets_with_state(repo, tag), vb_error_absent = function(e) NULL)
  if (is.null(assets)) return(TRUE)  # the tag itself does not exist yet

  stranded <- .release_tmp_copies(assets, name)$name
  if (length(stranded) > 0L) {
    stranded <- stranded[1L]
    .vb_abort(c("{.val {name}} is on {repo}@{tag} only as an unswapped upload ({.val {stranded}}).",
                "i" = "Rename it back to {.val {name}} on the release; do not start fresh."),
              "vb_error_integrity")
  }

  # (A half-uploaded asset under its real name never gets this far:
  # vb_confirm_absent() lists it as present.)
  manifest <- vb_read_prev_manifest(repo, tag)
  if (is.null(manifest)) {
    # No commit record at all. On a tag that already holds data that is not
    # "new", it is a lost manifest (or one stranded under a temp name), and
    # the manifest was the only evidence of what else used to be here.
    others <- .release_data_assets(assets, exclude = name)
    if (length(others) > 0L) {
      .vb_abort(c("{repo}@{tag} holds {length(others)} data asset{?s} but no bus_manifest.json, so a missing {.val {name}} cannot be told apart from a new one.",
                  "i" = "Restore bus_manifest.json, or set TORP_ALLOW_FRESH_START={name} if {.val {name}} is genuinely new."),
                "vb_error_integrity")
    }
    return(TRUE)
  }
  if (!is.null(.vb_manifest_entry_for(manifest, name))) {
    .vb_abort(c("{.val {name}} is listed in {repo}@{tag}'s bus_manifest.json but missing from the release: it was LOST, not never made.",
                "x" = "Starting fresh would publish a cut-down file over its history.",
                "i" = "Restore it, or set TORP_ALLOW_FRESH_START={name} to rebuild it from scratch on purpose."),
              "vb_error_integrity")
  }
  TRUE
}

#' Read an accumulating asset back before appending to it
#'
#' The one definition of "never start fresh over season history". Reads the
#' existing asset and returns it. Returns NULL only when the read failed as
#' confirmed-absent (404) AND [confirm_fresh_start()] then returns TRUE. Any
#' other read error, a confirm_fresh_start() error, or a FALSE from it aborts.
#'
#' @param name Asset name on the release, including extension.
#' @param tag Release tag.
#' @param read Zero-argument function that reads the asset. Defaults to
#'   `file_reader(<name without extension>, tag)`.
#' @param repo "owner/name".
#' @param empty_is_absent When TRUE, a 0-row read is treated like a 404: it is
#'   ambiguous, so it must pass confirm_fresh_start() too and comes back NULL.
#' @param confirm When FALSE, an absent asset returns NULL without the
#'   confirm_fresh_start() check -- only for callers that replace the whole
#'   file anyway (the ratings full rebuild).
#' @return The existing data frame, or NULL when confirmed safe to start fresh.
#' @noRd
.read_accumulating_asset <- function(name, tag, read = NULL,
                                     repo = get_torp_data_repo(),
                                     empty_is_absent = FALSE, confirm = TRUE) {
  if (is.null(read)) {
    stem <- tools::file_path_sans_ext(name)
    read <- function() file_reader(stem, tag)
  }

  existing <- tryCatch(
    read(),
    error = function(e) {
      if (vb_classify_error(e) == "absent") return(NULL)
      cli::cli_abort(c(
        "Could not load existing {.val {name}} from {tag} ({conditionMessage(e)}).",
        "x" = "Refusing to continue -- this was not a confirmed-absent (404) error, and starting fresh would overwrite its history with this run's rows alone."
      ), parent = e)
    }
  )
  if (empty_is_absent && !is.null(existing) && nrow(existing) == 0) existing <- NULL
  if (!is.null(existing) || !confirm) return(existing)

  is_absent <- tryCatch(
    confirm_fresh_start(repo, tag, name),
    error = function(e) {
      cli::cli_abort("Could not verify {.val {name}} is absent from {tag} before a fresh upload: {conditionMessage(e)}", parent = e)
    }
  )
  if (!isTRUE(is_absent)) {
    cli::cli_abort("Refusing fresh upload of {.val {name}}: not confirmed absent from the {tag} release (a 0-row or unreadable copy is ambiguous, not evidence of an empty history).")
  }
  cli::cli_inform("No existing {.val {name}} on {tag} (confirmed absent) - starting fresh")
  NULL
}
