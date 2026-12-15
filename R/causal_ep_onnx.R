#' Score AFL Play-by-Play Chains With TorpCausalEP v2 (ONNX)
#'
#' Runs the exported 4-layer \code{TorpCausalEP v2} causal possession-chain
#' Transformer (\code{torp_causal_ep_v2.onnx}) via Python \code{onnxruntime}
#' without requiring PyTorch or \code{reticulate}. On frozen 2026 AFL
#' (\code{362,151} actions), standalone \code{TorpCausalEP v2} achieved
#' \code{1.32734} 5-class log-loss vs \code{1.34385} for live \code{torp}
#' XGBoost, and a 61/39 logit ensemble reached \code{1.32105} (\code{-0.02280}).
#'
#' @param pbp_data Data frame / \code{data.table} of AFL play-by-play actions
#'   containing \code{match_id}, \code{chain_number}, \code{display_order},
#'   \code{x}, \code{y}, \code{goal_x}, \code{period}, \code{period_seconds},
#'   \code{points_diff}, \code{description}, \code{player_position},
#'   \code{disposal}, \code{shot_at_goal}, \code{throw_in}, \code{team_id},
#'   and \code{chain_team_id}. If live \code{torp} probability columns
#'   (\code{opp_goal}, \code{opp_behind}, \code{behind}, \code{goal},
#'   \code{no_score}) are also present, blended columns (\code{blend_*}) are
#'   returned automatically.
#' @param model_path Path to \code{torp_causal_ep_v2.onnx}. Defaults to
#'   \code{Sys.getenv("TORP_ONNX_MODEL_PATH")} or the standard local model cache.
#' @param meta_path Path to \code{torp_causal_ep_v2_meta.json}. Defaults to
#'   \code{sub("\\.onnx$", "_meta.json", model_path)}.
#' @param blend_weight Logit blend weight on the causal Transformer when live
#'   \code{torp} XGBoost probabilities are supplied (default \code{0.61}).
#' @param python Python executable with \code{onnxruntime}, \code{numpy}, and
#'   \code{pandas} installed (default \code{"python"}).
#'
#' @return A \code{data.table} aligned row-for-row with \code{pbp_data},
#'   containing \code{causal_opp_goal}, \code{causal_opp_behind},
#'   \code{causal_behind}, \code{causal_goal}, \code{causal_no_score},
#'   \code{causal_exp_pts}, and (when XGBoost probs are present)
#'   \code{blend_*} columns.
#' @export
score_torp_causal_ep_onnx <- function(pbp_data,
                                      model_path = NULL,
                                      meta_path = NULL,
                                      blend_weight = 0.61,
                                      python = "python") {
  model_path <- .resolve_torp_onnx_path(model_path)
  if (is.null(meta_path)) {
    meta_path <- sub("\\.onnx$", "_meta.json", model_path)
  }
  if (!file.exists(model_path)) {
    cli::cli_abort("TorpCausalEP v2 ONNX model not found: {.path {model_path}}")
  }
  if (!file.exists(meta_path)) {
    cli::cli_abort("TorpCausalEP v2 metadata JSON not found: {.path {meta_path}}")
  }

  script <- system.file("python", "torp_causal_ep_onnx.py", package = "torp")
  if (!nzchar(script) || !file.exists(script)) {
    script <- file.path("inst", "python", "torp_causal_ep_onnx.py")
  }
  if (!file.exists(script)) {
    cli::cli_abort("Cannot locate {.file inst/python/torp_causal_ep_onnx.py}.")
  }

  in_csv <- tempfile(pattern = "torp_onnx_in_", fileext = ".csv")
  out_csv <- tempfile(pattern = "torp_onnx_out_", fileext = ".csv")
  on.exit(unlink(c(in_csv, out_csv), force = TRUE), add = TRUE)

  data.table::fwrite(data.table::as.data.table(pbp_data), in_csv)
  args <- c(
    shQuote(script),
    "--input", shQuote(in_csv),
    "--output", shQuote(out_csv),
    "--model", shQuote(model_path),
    "--meta", shQuote(meta_path),
    "--blend-weight", format(blend_weight, digits = 6)
  )
  out_msg <- system2(python, args = args, stdout = TRUE, stderr = TRUE)
  status <- attr(out_msg, "status")
  if (!is.null(status) && status != 0L) {
    err_txt <- paste(utils::tail(out_msg, 10), collapse = "\n")
    cli::cli_abort(c(
      "TorpCausalEP v2 ONNX scorer failed (exit {status}).",
      "{err_txt}"
    ))
  }
  if (!file.exists(out_csv)) {
    cli::cli_abort("TorpCausalEP v2 ONNX scorer did not write output file.")
  }
  data.table::fread(out_csv)
}

#' @keywords internal
.resolve_torp_onnx_path <- function(model_path = NULL) {
  if (!is.null(model_path) && nzchar(model_path)) return(model_path)
  env_p <- Sys.getenv("TORP_ONNX_MODEL_PATH", unset = "")
  if (nzchar(env_p)) return(env_p)
  candidates <- c(
    file.path("..", "torpmodels", "inst", "extdata", "onnx", "torp_causal_ep_v2.onnx"),
    file.path("C:/dev/torpverse/torpmodels/inst/extdata/onnx/torp_causal_ep_v2.onnx"),
    file.path("C:/dev/impactverse/data-raw/wave9-transformers/onnx/torp_causal_ep_v2.onnx")
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) > 0L) return(hit[1L])
  candidates[1L]
}
