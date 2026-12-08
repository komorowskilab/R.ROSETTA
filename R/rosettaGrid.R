#' @title rosetta Grid search
#' @author Timo Schoon
#' @description function to construct gridsearch around rosetta
#' 
#' @import ps
#' @import dplyr
#' 
#' @param dt Decision table. The LAST column should be the decision; 
#' all other columns are features. Column names must be unique.
#' @param ... Fixed arguments for \code{rosetta()}. 
#' @param roc Calculate ROC/AUC (passed to \code{rosetta()}). Default
#'   \code{TRUE}.
#' @param feature_steps Feature-set sizes to try, e.g. \code{c(20, 50, 100)}.
#'   A size of N uses the first N feature columns (left to right). Sizes
#'   larger than the number of features are skipped. \code{NULL} uses full set 
#'   of features.
#' @param reducer \code{"Johnson"} (default) or \code{"Genetic"}.
#' @param cheap_reducer If \code{TRUE}, the automatic reducer settings use
#'   \code{BRTprec} and \code{Fraction} values 0.85, 0.90, 0.95 (9 settings)
#'   instead of 1 down to 0.7 (49 settings). Default \code{FALSE}.
#' @param configs_reducer Optional named list that replaces the automatic reducer
#'   settings, e.g. \code{list(G01 = list(reducer = "Genetic",
#'   GeneticParam = list(...)), J01 = list(reducer = "Johnson"))}. Entries
#'   without \code{reducer} use the \code{reducer} argument.
#' @param grid Optional named list of extra arguments to try, e.g.
#'   \code{list(discreteParam = c(2, 3), ruleFiltrSupport = c(0, 5, 10))}.
#'   ruleFiltrSupport, ruleFiltrAccuracy, ruleFiltrCoverage and
#'   ruleFiltrStability are specified as their upper threshold only.
#'   For example ruleFiltrSupport = c(2,5,8) is automatically expanded
#'   to c(0,2), c(0,5) and c(0,8). If any ruleFiltr is present set
#'   \code{ruleFiltration = TRUE} 
#' @param reject_perfect Ignore models with accuracy of exactly 1 when picking
#'   the best model. Default \code{TRUE}.
#' @param n_workers Number of parallel workers.
#' @param keep_models \code{"best"} (default), \code{"none"} or \code{"all"}.
#' @param out_dir Optional folder to write the result tables, the best models
#'   (.Rds) and their recalculated rules (_rec_rules.csv) to. Model files are
#'   named ros_<Task_ID>_Top_<number of features>.
#' @param overwrite If \code{FALSE} (default), stop before running when
#'   \code{out_dir} already contains results from an earlier run.
#'
#' @return A \code{rosetta_grid} object: a list with \code{results} (one row
#'   per run), \code{best} (best run per setting), \code{best_overall},
#'   \code{best_model}, \code{models} (named by Task_ID), \code{failed},
#'   \code{settings}, \code{decision_name}, \code{started}, \code{finished} and
#'   \code{runtime_secs}.
#'
#' @examples
#' \dontrun{
#' res <- rosettaGrid(dt, discrete = TRUE, clroc = "yes",
#'                    reducer = "Genetic",
#'                    feature_steps = seq(20, 150, 5),
#'                    grid = list(ruleFiltrSupport = c(0, 5, 10)),
#'                    cheap_reducer = TRUE,
#'                    n_workers = 4)
#'
#' # own settings
#' res <- rosettaGrid(dt, discrete = TRUE, clroc = "yes",
#'   feature_steps = seq(20, 150, 5),
#'   configs_reducer = list(
#'     G01 = list(reducer = "Genetic", GeneticParam = list(Modulo = TRUE, BRT = FALSE,
#'            BRTprec = 0.95, Precompute = TRUE, Approximate = FALSE,
#'            Fraction = 0.95, Algorithm = "Complex")),
#'     J01 = list(reducer = "Johnson")),
#'   n_workers = 4, out_dir = "/rosetta_out")
#' res$best_overall
#' res$best_model
#' }
#' @export



rosettaGrid <- function(dt,
                        ...,
                        roc = TRUE,
                        feature_steps = NULL,
                        reducer = c("Johnson", "Genetic"),
                        configs_reducer = NULL,
                        grid = NULL,
                        reject_perfect = TRUE,
                        n_workers = 1,
                        keep_models = c("best", "none", "all"),
                        out_dir = NULL,
                        overwrite = FALSE,
                        cheap_reducer = FALSE) {
  
  keep_models <- match.arg(keep_models)
  reducer <- match.arg(reducer)
  
  # Error messages before creation of workers
  n_workers <- as.integer(n_workers)
  if (is.na(n_workers) || n_workers < 1) stop("`n_workers` must be a whole number >= 1.")
  n_cores <- parallel::detectCores()
  if (n_workers > 1 && !is.na(n_cores) && n_workers >= n_cores) {
    warning("n_workers (", n_workers, ") is at or above the number of cores (", n_cores,
            "). Every worker starts its own R.ROSETTA process; consider a lower number.",
            immediate. = TRUE)
  }
  
  # Check out_dir
  if (!is.null(out_dir) && !overwrite &&
      file.exists(file.path(out_dir, "ALL_ROSETTA_RESULTS_RANKED.csv"))) {
    stop("`out_dir` already contains results (", out_dir,
         "). Use another folder, remove the files, or set overwrite = TRUE.")
  }
  
  if (!is.null(out_dir) && !.rg_dir_writable(out_dir)) {
    warning("`out_dir` is not writable (", out_dir, "). Results will NOT be written ",
            "to disk; they are only returned in the result object.",
            call. = FALSE, immediate. = TRUE)
    out_dir <- NULL
  }
  
  # Check decision table validity
  dt <- as.data.frame(dt)
  if (ncol(dt) < 2) stop("`dt` needs at least one feature column and a decision column.")
  
  if (anyDuplicated(colnames(dt))) {
    stop("`dt` has duplicated column names: ",
         paste(unique(colnames(dt)[duplicated(colnames(dt))]), collapse = ", "))
  }
  decision <- colnames(dt)[ncol(dt)]
  orig_decision <- decision
  features <- colnames(dt)[-ncol(dt)]
  n_feat <- length(features)
  fixed <- list(...)
  grid <- grid %||% list()
  
  # ---- fixed and grid overlap ------------------------------------------------
  grid_eff <- names(grid)
  overlap <- intersect(names(fixed), grid_eff)
  if (length(overlap)) {
    stop("Overlap fixed and grid parameters: ",
         paste(overlap, collapse = ", "),
         ". Pass each parameter either fixed (in ...) or in `grid`, not both.",
         call. = FALSE)
  }
  if (anyDuplicated(grid_eff)) {
    stop("Overlap within grid parameters: ",
         paste(unique(grid_eff[duplicated(grid_eff)]), collapse = ", "),
         ".",
         call. = FALSE)
  }
  
  fixed$roc <- roc
  
  # ---- ROC class: pick a default, then check it ------------------------------
  dec_vals <- unique(as.character(dt[[decision]]))
  dec_vals <- dec_vals[!is.na(dec_vals)]
  
  clroc_empty <- function(x) {
    is.null(x) || !length(x) || all(is.na(x) | !nzchar(trimws(as.character(x))))
  }
  if (isTRUE(fixed[["roc"]]) && clroc_empty(fixed$clroc) && clroc_empty(grid$clroc)) {
    if (length(dec_vals)) {
      fixed$clroc <- dec_vals[1]
      message("ROC classifier not specified, automatically selected '", dec_vals[1], "'")
    }
  }
  
  clroc_vals <- unique(as.character(unlist(c(fixed$clroc, grid$clroc))))
  clroc_vals <- clroc_vals[!is.na(clroc_vals) & nzchar(clroc_vals)]
  missing_cl <- setdiff(clroc_vals, dec_vals)
  if (length(missing_cl)) {
    warning("ROC classifier not in decision column: clroc = ",
            paste0("'", missing_cl, "'", collapse = ", "),
            " (decision values: ", paste0("'", sort(dec_vals), "'", collapse = ", "), ")",
            call. = FALSE, immediate. = TRUE)
  }
  
  # ---- stepwise selection ----------------------------------------------------
  steps <- if (is.null(feature_steps)) n_feat else sort(unique(as.integer(feature_steps)))
  too_big <- !is.na(steps) & steps > n_feat
  if (any(too_big)) {
    message("Skipping feature_steps larger than the number of features (", n_feat, "): ",
            paste(steps[too_big], collapse = ", "))
  }
  steps <- steps[!is.na(steps) & steps >= 1 & steps <= n_feat]
  if (!length(steps)) stop("No valid feature_steps (the table has ", n_feat, " feature columns).")
  step_tbl <- data.frame(Features = paste0("Top_", steps), Features_Size = steps,
                         stringsAsFactors = FALSE)
  
  # ---- settings: configs_reducer x <- ----------------------.-----------------
  if (is.null(configs_reducer)) {
    configs_reducer <- .rg_default_configs(reducer, cheap_reducer)
  } else if (!is.list(configs_reducer) || is.null(names(configs_reducer)) || any(!nzchar(names(configs_reducer)))) {
    stop("`configs_reducer` must be a named list, e.g. list(G01 = list(reducer = \"Genetic\", GeneticParam = list(...))).")
  }
  cfg_names <- names(configs_reducer)
  
  grid_idx <- if (length(grid)) {
    expand.grid(lapply(grid, seq_along), KEEP.OUT.ATTRS = FALSE)
  } else {
    data.frame(.none = 1L)
  }
  
  combos <- expand.grid(cfg = seq_along(configs_reducer), g = seq_len(nrow(grid_idx)),
                        KEEP.OUT.ATTRS = FALSE)
  
  settings <- vector("list", nrow(combos))
  setting_args <- vector("list", nrow(combos))
  for (s in seq_len(nrow(combos))) {
    cfg <- configs_reducer[[combos$cfg[s]]]
    args <- fixed
    args$reducer <- reducer         
    args[names(cfg)] <- cfg
    lab <- data.frame(Config = cfg_names[combos$cfg[s]], stringsAsFactors = FALSE)
    for (a in names(grid)) {
      i <- grid_idx[combos$g[s], a]
      val <- grid[[a]][[i]]
      if (a %in% c("ruleFiltrSupport", "ruleFiltrAccuracy",
                   "ruleFiltrCoverage", "ruleFiltrStability")) {
        args[[a]] <- c(0, val)
        lab[[a]] <- val
      } else {
        args[[a]] <- val
        lab[[a]] <- val
      }
    }
    if (any(grepl("^ruleFiltr[A-Z]", names(args)))) args$ruleFiltration <- TRUE
    lab$Group <- s
    settings[[s]] <- lab
    setting_args[[s]] <- args
  }
  
  # ---- tasks ----------------------------------------------------------------
  tasks <- list()
  task_meta <- list()
  for (s in seq_along(settings)) {
    for (k in seq_len(nrow(step_tbl))) {
      tid <- length(tasks) + 1L
      tasks[[tid]] <- list(id = tid,
                           features = features[seq_len(step_tbl$Features_Size[k])],
                           args = setting_args[[s]])
      task_meta[[tid]] <- cbind(Task_ID = tid, settings[[s]], step_tbl[k, , drop = FALSE])
    }
  }
  n_tasks <- length(tasks)
  
  t_start <- Sys.time()
  message("Started: ", format(t_start, "%Y-%m-%d %H:%M:%S"))
  message("rosettaGrid: ", length(settings), " settings x ", nrow(step_tbl),
          " feature sets = ", n_tasks, " rosetta runs on ", n_workers, " worker(s)")
  
  # ---- run rosetta -----------------------------------------------------------
  tmp_dir <- tempfile("rosetta_grid_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  
  # Jobs run in random order, so cheap and expensive jobs are mixed. This keeps
  # the workers busy and makes the time estimate reliable.
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
  ord <- sample(n_tasks)
  if (had_seed) assign(".Random.seed", old_seed, envir = globalenv())
  
  cl <- NULL
  finished_ok <- FALSE
  if (n_workers > 1) {
    cl <- parallel::makeCluster(n_workers)
    worker_pids <- .rg_worker_pids(cl)
    on.exit({
      try(parallel::stopCluster(cl), silent = TRUE)
      if (!finished_ok) .rg_kill_workers(worker_pids)
    }, add = TRUE)
  }
  
  # Jobs are sent in batches so the progress bar can be updated. The first batch
  # is reduced in size, so the time estimate shows up early. Inside a batch a 
  # worker gets its next job as soon as it is free.
  res <- vector("list", n_tasks)
  pos <- 0L
  .rg_progress(0, n_tasks, 0)
  while (pos < n_tasks) {
    size <- if (n_workers == 1) 1L else if (pos == 0L) 2L * n_workers else 8L * n_workers
    idx <- ord[(pos + 1L):min(n_tasks, pos + size)]
    res[idx] <- if (!is.null(cl)) {
      parallel::clusterApplyLB(cl, tasks[idx], .rg_run_task, dt = dt, decision = decision,
                               tmp_dir = tmp_dir, keep_models = keep_models != "none")
    } else {
      lapply(tasks[idx], .rg_run_task, dt = dt, decision = decision,
             tmp_dir = tmp_dir, keep_models = keep_models != "none")
    }
    pos <- pos + length(idx)
    .rg_progress(pos, n_tasks, as.numeric(difftime(Sys.time(), t_start, units = "secs")))
  }
  finished_ok <- TRUE
  t_end <- Sys.time()
  runtime_secs <- as.numeric(difftime(t_end, t_start, units = "secs"))
  message("Finished: ", format(t_end, "%Y-%m-%d %H:%M:%S"),
          " (total ", .rg_fmt_dur(runtime_secs), ")")
  
  # ---- collect --------------------------------------------------------------
  rows <- list()
  failed <- list()
  model_files <- character(0)
  for (tid in seq_along(res)) {
    r <- res[[tid]]
    if (inherits(r, "error") || !isTRUE(r$ok)) {
      msg <- if (inherits(r, "error")) conditionMessage(r) else r$error %||% "unknown error"
      failed[[length(failed) + 1]] <- cbind(task_meta[[tid]], Error = msg)
      next
    }
    rows[[length(rows) + 1]] <- cbind(task_meta[[tid]],
                                      Mean_Accuracy = r$acc, Mean_AUC = r$auc,
                                      AUC_Stability = r$auc_stab,
                                      Number_of_Rules = r$n_rules)
    if (!is.null(r$model_file)) model_files[as.character(tid)] <- r$model_file
  }
  failed <- if (length(failed)) do.call(rbind, failed) else NULL
  if (!is.null(failed)) warning(nrow(failed), " rosetta run(s) failed; see `$failed`.")
  if (!length(rows)) {
    warning("All rosetta runs failed. Unique errors: ",
            paste(unique(failed$Error), collapse = " | "))
    return(structure(list(results = NULL, best = NULL, best_overall = NULL,
                          best_model = NULL, models = list(), failed = failed,
                          settings = do.call(rbind, settings),
                          decision_name = orig_decision,
                          started = t_start, finished = t_end,
                          runtime_secs = runtime_secs),
                     class = "rosetta_grid"))
  }
  
  results <- do.call(rbind, rows)
  results <- results[.rg_order(results), , drop = FALSE]
  rownames(results) <- NULL
  
  cand <- results
  ok <- !is.na(cand$Mean_Accuracy)
  if (reject_perfect) ok <- ok & cand$Mean_Accuracy < 1
  cand <- cand[ok, , drop = FALSE]
  
  best <- cand[!duplicated(cand$Group), , drop = FALSE]
  best_overall <- cand[0, , drop = FALSE]
  if (nrow(cand)) best_overall <- cand[1, , drop = FALSE]
  rownames(best) <- NULL
  
  models <- list()
  if (keep_models != "none") {
    ids <- if (keep_models == "all") results$Task_ID else best$Task_ID
    for (id in ids) {
      f <- model_files[as.character(id)]
      if (!is.na(f) && file.exists(f)) models[[as.character(id)]] <- readRDS(f)
    }
  }
  best_model <- if (nrow(best_overall)) models[[as.character(best_overall$Task_ID)]] else NULL
  
  out <- structure(list(results = results, best = best, best_overall = best_overall,
                        best_model = best_model, models = models, failed = failed,
                        settings = do.call(rbind, settings),
                        decision_name = orig_decision,
                        started = t_start, finished = t_end,
                        runtime_secs = runtime_secs),
                   class = "rosetta_grid")
  
  if (!is.null(out_dir)) .rg_write(out, dt, decision, features, fixed, out_dir)
  out
}

#' @export
print.rosetta_grid <- function(x, ...) {
  if (is.null(x$results)) {
    cat("<rosetta_grid> all runs failed; see $failed\n")
    return(invisible(x))
  }
  cat("<rosetta_grid>", nrow(x$results), "runs,", nrow(x$settings), "settings,",
      NROW(x$failed), "failed, total", .rg_fmt_dur(x$runtime_secs), "\n")
  if (nrow(x$best_overall)) {
    cat("Best overall:\n")
    print(x$best_overall, row.names = FALSE)
  }
  invisible(x)
}

# ---- internal help functions -------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

.rg_fmt_dur <- function(secs) {
  if (!is.finite(secs)) return("?")
  if (secs < 90) sprintf("%.0f s", secs)
  else if (secs < 5400) sprintf("%.1f min", secs / 60)
  else sprintf("%.1f h", secs / 3600)
}

# TRUE if dir exists (or can be created) and a file can be written into it
.rg_dir_writable <- function(dir) {
  if (!dir.exists(dir) &&
      !isTRUE(suppressWarnings(dir.create(dir, recursive = TRUE, showWarnings = FALSE)))) {
    return(FALSE)
  }
  probe <- tempfile(".rg_probe_", tmpdir = dir)
  ok <- suppressWarnings(file.create(probe))
  if (isTRUE(ok)) unlink(probe)
  isTRUE(ok)
}

# PIDs of the worker processes
.rg_worker_pids <- function(cl) {
  tryCatch(unlist(parallel::clusterCall(cl, Sys.getpid)), error = function(e) integer(0))
}

# Hard-kill workers and (if the 'ps' package is installed) their child processes
.rg_kill_workers <- function(pids) {
  if (!length(pids)) return(invisible())
  if (requireNamespace("ps", quietly = TRUE)) {
    for (p in pids) {
      h <- tryCatch(ps::ps_handle(p), error = function(e) NULL)
      if (is.null(h)) next
      kids <- tryCatch(ps::ps_children(h, recursive = TRUE), error = function(e) list())
      for (k in c(kids, list(h))) try(ps::ps_kill(k), silent = TRUE)
    }
  } else {
    tools::pskill(pids)   # kills the workers only, not any java children
  }
  invisible()
}

.rg_state <- new.env(parent = emptyenv())

.rg_progress <- function(done, total, elapsed, width = 30) {
  frac <- done / total
  remaining <- if (done > 0) elapsed / done * (total - done) else NA_real_
  eta <- if (is.finite(remaining)) format(Sys.time() + remaining, "%H:%M:%S") else "?"
  
  if (!interactive()) {
    if (done == 0) .rg_state$decile <- 0L
    d <- floor(10 * frac)
    if (done > 0 && (d > .rg_state$decile || done >= total)) {
      .rg_state$decile <- d
      cat(sprintf("%3.0f%% [%d/%d] elapsed %s | remaining ~%s | finish ~%s\n",
                  100 * frac, done, total, .rg_fmt_dur(elapsed),
                  .rg_fmt_dur(remaining), eta))
    }
    return(invisible())
  }
  
  filled <- floor(frac * width)
  bar <- paste0(strrep("=", filled), strrep(" ", width - filled))
  cat(sprintf("\r|%s| %3.0f%% [%d/%d] elapsed %s | remaining ~%s | finish ~%s   ",
              bar, 100 * frac, done, total, .rg_fmt_dur(elapsed),
              .rg_fmt_dur(remaining), eta))
  if (done >= total) cat("\n")
  utils::flush.console()
}

# Automatic settings for single reducer: reducer in {NULL, Johnson, Genetic}
# Every combination of BRTprec and Fraction from 1 down to 0.7 (step 0.05), 
#     (7 x 7 = 49 settings). 
# With cheap_reducer = TRUE only 0.85, 0.90, 0.95 are used (3 x 3 = 9 settings). 
.rg_default_configs <- function(reducer, cheap_reducer = FALSE) {
  levels <- if (cheap_reducer) {
    round(seq(0.85, 0.95, by = 0.05), 2)
  } else {
    round(seq(1, 0.7, by = -0.05), 2)
  }
  param_name <- paste0(reducer, "Param")
  cfgs <- list()
  for (prec in levels) {
    for (frac in levels) {
      p <- list(Modulo = TRUE, BRT = TRUE, BRTprec = prec, Precompute = TRUE,
                Approximate = TRUE, Fraction = frac)
      if (reducer == "Genetic") p$Algorithm <- "Complex"
      cfg <- list(reducer = reducer)
      cfg[[param_name]] <- p
      cfgs[[sprintf("BRTprec%.2f_Fraction%.2f", prec, frac)]] <- cfg
    }
  }
  cfgs
}

.rg_label <- function(x, i) {
  nm <- names(x)
  if (!is.null(nm) && nzchar(nm[i])) return(nm[i])
  v <- x[[i]]
  if (is.atomic(v) && length(v) == 1) as.character(v) else paste0("#", i)
}

# Rank: descending in order of Mean_Accuracy, Mean_AUC, AUC_Stability
.rg_order <- function(dt) {
  select <- intersect(c("Mean_Accuracy", "Mean_AUC", "AUC_Stability"), colnames(dt))
  keys <- c(lapply(select, function(m) -dt[[m]]), list(dt$Features_Size))
  do.call(order, keys)  
}

# One rosetta() call. Self-contained so it can be shipped to workers.
.rg_run_task <- function(task, dt, decision, tmp_dir, keep_models) {
  work_dir <- tempfile("job_", tmpdir = tmp_dir)
  dir.create(work_dir, showWarnings = FALSE)
  old_wd <- setwd(work_dir)
  on.exit({ setwd(old_wd); unlink(work_dir, recursive = TRUE) }, add = TRUE)
  
  sub <- dt[, c(task$features, decision), drop = FALSE]
  ros <- tryCatch(do.call(R.ROSETTA::rosetta, c(list(sub), task$args)),
                  error = function(e) e)
  if (inherits(ros, "error")) {
    return(list(id = task$id, ok = FALSE, error = conditionMessage(ros)))
  }
  
  tryCatch({
    q <- ros$quality
    acc <- suppressWarnings(as.numeric(q$accuracyMean))
    
    auc <- NA_real_
    if ("ROC.AUC.MEAN" %in% names(q)) {
      auc <- as.numeric(q[["ROC.AUC.MEAN"]])
    } else if ("ROC.AUC" %in% names(q)) {
      v <- suppressWarnings(as.numeric(q[["ROC.AUC"]]))
      v <- v[!is.na(v)]
      if (length(v)) auc <- mean(v)
    }
    
    auc_stab <- NA_real_
    if (all(c("ROC.AUC.MEAN", "ROC.AUC.STDEV") %in% names(q))) {
      m <- as.numeric(q[["ROC.AUC.MEAN"]])
      s <- as.numeric(q[["ROC.AUC.STDEV"]])
      if (!is.na(m) && m > 0 && !is.na(s)) auc_stab <- 1 - s / m
    }
    
    n_rules <- tryCatch(nrow(ros$main), error = function(e) NA_integer_)
    
    model_file <- NULL
    if (keep_models) {
      model_file <- file.path(tmp_dir, paste0("model_", task$id, ".Rds"))
      saveRDS(ros, model_file)
    }
    list(id = task$id, ok = TRUE, acc = acc, auc = auc, auc_stab = auc_stab,
         n_rules = n_rules, model_file = model_file)
  }, error = function(e) {
    list(id = task$id, ok = FALSE, error = conditionMessage(e))
  })
}

# Writes the summary tables (and FAILED_RUNS.csv if anything failed) and,
# for the best run of each setting, the model (.Rds) and its recalculated rules.
# Naming convention ros_<Task_ID>_Top_<n features>.Rds / _rec_rules.csv
.rg_write <- function(x, dt, decision, features, fixed, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x$results, file.path(out_dir, "ALL_ROSETTA_RESULTS_RANKED.csv"),
                   row.names = FALSE)
  utils::write.csv(x$best, file.path(out_dir, "BEST_ROSETTA_PER_SETTING.csv"),
                   row.names = FALSE)
  if (!is.null(x$failed)) {
    utils::write.csv(x$failed, file.path(out_dir, "FAILED_RUNS.csv"), row.names = FALSE)
  }
  for (i in seq_len(nrow(x$best))) {
    id <- as.character(x$best$Task_ID[i])
    mod <- x$models[[id]]
    if (is.null(mod)) next
    prefix <- sprintf("ros_%s_Top_%d", id, x$best$Features_Size[i])
    saveRDS(mod, file.path(out_dir, paste0(prefix, ".Rds")))
    if (!is.null(mod$main)) {
      sel <- features[seq_len(x$best$Features_Size[i])]
      rec <- tryCatch(
        R.ROSETTA::recalculateRules(dt[, c(sel, decision), drop = FALSE], mod$main,
                                    discrete = isTRUE(fixed$discrete)),
        error = function(e) NULL)
      if (!is.null(rec)) {
        utils::write.csv(rec, file.path(out_dir, paste0(prefix, "_rec_rules.csv")),
                         row.names = FALSE)
      }
    }
  }
  invisible(out_dir)
}