# ======================================================================
# EFA + Reliability + Factor Dropping Evaluation for Rounds R1, R2, R3
# with Column Selection Controls at the Top
# ----------------------------------------------------------------------
# Assumes:
# - File: "All Round Well Being Factors.csv"
# - Columns: R1*, R2*, R3* (Likert 1-7)
# - Packages: psych, GPArotation, readr, dplyr, purrr, stringr, tidyr
# ======================================================================

sink("Gerard_EFA_Output_R123_Well_Being_250930.txt")

# --------- Package setup ----------
ensure_packages <- function(pkgs) {
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) {
      install.packages(p)
    }
  }
}
pkgs <- c("psych", "GPArotation", "readr", "dplyr", "purrr", "stringr", "tidyr")
ensure_packages(pkgs)
suppressPackageStartupMessages({
  library(psych)
  library(GPArotation)
  library(readr)
  library(dplyr)
  library(purrr)
  library(stringr)
  library(tidyr)
})

# --------- Helper: clean column names (optional; safe no-op) ----------
clean_names <- function(x) {
  x %>% gsub("[^A-Za-z0-9_]", "_", .) %>% gsub("_+", "_", .)
}

# --------- Load data ----------
set.seed(1234)
file_path <- "All Round Well Being Factors.csv"
dat <- readr::read_csv(file_path, show_col_types = FALSE)

# If you prefer to keep original names, set this FALSE.
use_clean_names <- TRUE
if (use_clean_names) {
  names(dat) <- clean_names(names(dat))
}

# ======================================================================
# CONFIG: Column selection controls (edit this section only)
# ----------------------------------------------------------------------
# 1) Choose which rounds to run
cfg <- list(
  use_rounds = c("R1", "R2", "R3"),
  
  # 2) Keep-only (restrict to these items). NULL means keep all by default.
  #    Use cleaned names if use_clean_names == TRUE.
  keep_only_global = NULL,  # e.g., c("R1PsychologicalWellBeing1", "R2PhysicalWellBeing2")
  keep_only_by_round = list(
    R1 = NULL,              # e.g., c("R1PsychologicalWellBeing1","R1PsychologicalWellBeing2","R1PhysicalWellBeing1")
    R2 = NULL,
    R3 = NULL
  ),
  
  # 3) Drop items (remove these from analysis)
  drop_items_global = character(0),  # e.g., c("R1PhysicalWellBeing3","R2PsychologicalWellBeing5")
  drop_by_round = list(
    R1 = c("R1PsychologicalWellBeing1", "R1PsychologicalWellBeing3", "R1PsychologicalWellBeing5", "R1PhysicalWellBeing1", "R1PhysicalWellBeing3"),
    R2 = c("R2PsychologicalWellBeing1", "R2PsychologicalWellBeing3", "R2PsychologicalWellBeing5", "R2PhysicalWellBeing1", "R2PhysicalWellBeing3"),
    R3 = c("R3PsychologicalWellBeing1", "R3PsychologicalWellBeing3", "R3PsychologicalWellBeing5", "R3PhysicalWellBeing1", "R3PhysicalWellBeing3")
  ),
  
  # 4) Regex filters (optional). Example: keep_regex = "Psychological", drop_regex = "Physical"
  keep_regex = NULL,
  drop_regex = NULL,
  
  # 5) Minimal items required to run a round (skip if below)
  min_items_required = 3
)

# Helper to show what’s available per round
list_available_by_round <- function(dat, rounds = c("R1","R2","R3")) {
  out <- lapply(rounds, function(rd) grep(paste0("^", rd), names(dat), value = TRUE))
  names(out) <- rounds
  out
}

available_items <- list_available_by_round(dat, cfg$use_rounds)
cat("\nAvailable columns per round (after optional cleaning):\n")
purrr::iwalk(available_items, function(v, nm) {
  cat(sprintf("- %s (%d): %s\n", nm, length(v), paste(v, collapse = ", ")))
})

# Resolve selected items per round from config
resolve_round_items <- function(dat, round_id, cfg) {
  candidates <- grep(paste0("^", round_id), names(dat), value = TRUE)
  keep <- candidates
  
  # keep-only filters
  if (!is.null(cfg$keep_only_global) && length(cfg$keep_only_global) > 0) {
    keep <- intersect(keep, cfg$keep_only_global)
  }
  if (!is.null(cfg$keep_only_by_round[[round_id]]) && length(cfg$keep_only_by_round[[round_id]]) > 0) {
    keep <- intersect(keep, cfg$keep_only_by_round[[round_id]])
  }
  if (!is.null(cfg$keep_regex) && nzchar(cfg$keep_regex)) {
    keep <- keep[grepl(cfg$keep_regex, keep)]
  }
  
  # drop filters
  if (length(cfg$drop_items_global) > 0) {
    keep <- setdiff(keep, cfg$drop_items_global)
  }
  if (!is.null(cfg$drop_by_round[[round_id]]) && length(cfg$drop_by_round[[round_id]]) > 0) {
    keep <- setdiff(keep, cfg$drop_by_round[[round_id]])
  }
  if (!is.null(cfg$drop_regex) && nzchar(cfg$drop_regex)) {
    keep <- keep[!grepl(cfg$drop_regex, keep)]
  }
  
  # Notifications for missing names
  missing_keep <- setdiff(c(cfg$keep_only_global, cfg$keep_only_by_round[[round_id]]), names(dat))
  missing_drop <- setdiff(c(cfg$drop_items_global, cfg$drop_by_round[[round_id]]), names(dat))
  if (length(missing_keep) > 0) warning(sprintf("[%s] keep_only names not found: %s", round_id, paste(missing_keep, collapse = ", ")))
  if (length(missing_drop) > 0) warning(sprintf("[%s] drop names not found: %s", round_id, paste(missing_drop, collapse = ", ")))
  
  keep
}

selected_items <- lapply(cfg$use_rounds, function(rd) resolve_round_items(dat, rd, cfg))
names(selected_items) <- cfg$use_rounds

cat("\nSelected columns per round (post-config):\n")
purrr::iwalk(selected_items, function(v, nm) {
  cat(sprintf("- %s (%d): %s\n", nm, length(v), paste(v, collapse = ", ")))
})

# ======================================================================
# EFA functions and pipeline (unchanged logic)
# ======================================================================

# --------- Utility: Pretty loadings table ----------
loadings_table <- function(fa_fit) {
  L <- as.data.frame(unclass(fa_fit$loadings))
  L$item <- rownames(L)
  dplyr::relocate(L, item)
}

# --------- Evaluate loadings and flag problematic items ----------
evaluate_loadings <- function(fa_fit, min_loading = 0.40, cross_loading_diff = 0.20) {
  L <- as.data.frame(unclass(fa_fit$loadings))
  factor_names <- colnames(L)
  M <- as.matrix(L)
  absM <- abs(M)
  items <- rownames(M)
  p <- ncol(M)
  
  primary_idx <- max.col(absM, ties.method = "first")
  primary_name <- factor_names[primary_idx]
  primary_loading <- sapply(seq_len(nrow(M)), function(i) M[i, primary_idx[i]])
  
  if (p >= 2) {
    second_idx <- apply(absM, 1, function(x) order(x, decreasing = TRUE)[2])
    second_name <- factor_names[second_idx]
    second_loading <- sapply(seq_len(nrow(M)), function(i) M[i, second_idx[i]])
    cross_diff <- abs(primary_loading) - abs(second_loading)
  } else {
    second_idx <- rep(NA_integer_, length(items))
    second_name <- rep(NA_character_, length(items))
    second_loading <- rep(NA_real_, length(items))
    cross_diff <- rep(NA_real_, length(items))
  }
  
  tibble::tibble(
    item = items,
    primary_factor = primary_name,
    primary_loading = primary_loading,
    secondary_factor = second_name,
    secondary_loading = second_loading,
    cross_diff = cross_diff,
    flag_low_loading = abs(primary_loading) < min_loading,
    flag_cross_loading = if (p >= 2) (cross_diff < cross_loading_diff & abs(secondary_loading) >= min(0.30, min_loading)) else FALSE
  ) %>%
    dplyr::arrange(primary_factor, dplyr::desc(abs(primary_loading)))
}

# --------- Reliability for each factor cluster ----------
compute_reliability <- function(df_round, clusters, check_keys = TRUE) {
  rel <- purrr::imap(clusters, function(items, fac) {
    items <- intersect(items, colnames(df_round))
    if (length(items) < 2) {
      return(list(
        factor = fac,
        n_items = length(items),
        alpha_raw = NA_real_,
        alpha_ord = NA_real_,
        alpha_drop = NULL,
        item_stats = NULL
      ))
    }
    
    sub <- df_round[, items, drop = FALSE]
    
    a_raw <- tryCatch(psych::alpha(sub, check.keys = check_keys, warnings = FALSE), error = function(e) NULL)
    a_ord <- tryCatch({
      R <- psych::polychoric(sub)$rho
      psych::alpha(R, n.obs = nrow(sub), warnings = FALSE)
    }, error = function(e) NULL)
    
    list(
      factor = fac,
      n_items = length(items),
      alpha_raw = if (!is.null(a_raw)) a_raw$total$std.alpha else NA_real_,
      alpha_ord = if (!is.null(a_ord)) a_ord$total$std.alpha else NA_real_,
      alpha_drop = if (!is.null(a_raw)) a_raw$alpha.drop else NULL,
      item_stats = if (!is.null(a_raw)) a_raw$item.stats else NULL
    )
  })
  rel
}

# --------- KMO and Bartlett ----------
factorability_tests <- function(R, n) {
  list(
    KMO = tryCatch(psych::KMO(R), error = function(e) NULL),
    Bartlett = tryCatch(psych::cortest.bartlett(R, n = n), error = function(e) NULL)
  )
}

# --------- Decide number of factors via parallel analysis ----------
decide_nfactors <- function(df_round, fm = "pa", use_poly = TRUE, min_factors = 1, max_factors = NULL, plot = FALSE) {
  pa <- tryCatch({
    psych::fa.parallel(df_round, fa = "fa", fm = fm, cor = if (use_poly) "poly" else "cor", plot = plot)
  }, error = function(e) NULL)
  n_suggest <- if (!is.null(pa) && !is.null(pa$nfact)) pa$nfact else min(2, ncol(df_round))
  if (!is.null(max_factors)) n_suggest <- min(n_suggest, max_factors)
  n_suggest <- max(min_factors, n_suggest)
  n_suggest
}

# --------- Build clusters from loadings (by primary factor) ----------
clusters_from_loadings <- function(load_eval) {
  split(load_eval$item, load_eval$primary_factor)
}

# --------- Pick items to drop (based on loadings + reliability) ----------
pick_items_to_drop <- function(load_eval, rel_list, min_items_per_factor = 3, alpha_threshold = 0.70) {
  flagged <- load_eval %>%
    dplyr::mutate(
      reason_loading = dplyr::case_when(
        flag_low_loading ~ "low_loading",
        flag_cross_loading ~ "cross_loading",
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(reason_loading)) %>%
    dplyr::select(item, primary_factor, primary_loading, cross_diff, reason_loading)
  
  rel_flags <- purrr::map_dfr(rel_list, function(r) {
    if (is.null(r$item_stats) || is.null(r$alpha_drop)) return(tibble::tibble())
    item_stats <- r$item_stats
    alpha_drop <- r$alpha_drop
    items <- rownames(item_stats)
    
    rdrop <- item_stats[, "r.drop", drop = TRUE]
    rdrop_flag <- ifelse(is.na(rdrop), FALSE, rdrop < 0.30)
    
    std_alpha_drop <- alpha_drop[, "std.alpha", drop = TRUE]
    improve <- std_alpha_drop - r$alpha_raw
    improve_flag <- ifelse(is.na(improve), FALSE, improve > 0.02)
    
    tibble::tibble(
      item = items,
      primary_factor = r$factor,
      reason_reliability = dplyr::case_when(
        rdrop_flag & improve_flag ~ "low_r.drop_and_alpha_improves",
        rdrop_flag ~ "low_r.drop",
        improve_flag ~ "alpha_improves_if_dropped",
        TRUE ~ NA_character_
      ),
      r_drop = rdrop,
      alpha_improve = improve
    ) %>% dplyr::filter(!is.na(reason_reliability))
  })
  
  combined <- dplyr::full_join(flagged, rel_flags, by = c("item", "primary_factor"))
  
  if (nrow(combined) == 0) {
    return(character(0))
  }
  
  decide_within_factor <- function(df_factor) {
    df_factor %>%
      dplyr::mutate(
        sev_loading = dplyr::if_else(!is.na(primary_loading), abs(primary_loading), Inf),
        sev_cross = dplyr::if_else(!is.na(cross_diff), cross_diff, Inf),
        sev_rdrop = dplyr::if_else(!is.na(r_drop), r_drop, Inf),
        sev_aimpr = dplyr::if_else(!is.na(alpha_improve), -alpha_improve, 0)
      ) %>%
      dplyr::arrange(sev_loading, sev_cross, sev_rdrop, sev_aimpr) %>%
      dplyr::pull(item)
  }
  
  current_clusters <- clusters_from_loadings(load_eval)
  drop_candidates <- character(0)
  for (fac in unique(combined$primary_factor)) {
    fac_items <- current_clusters[[fac]]
    if (is.null(fac_items)) next
    n_can_drop <- max(0, length(fac_items) - min_items_per_factor)
    if (n_can_drop <= 0) next
    
    fac_flags <- combined %>% dplyr::filter(primary_factor == fac)
    if (nrow(fac_flags) == 0) next
    
    ordered_items <- decide_within_factor(fac_flags)
    drop_candidates <- c(drop_candidates, head(ordered_items, n_can_drop))
  }
  
  unique(drop_candidates)
}

# --------- Single-round EFA pipeline ----------
run_round_efa <- function(df_round,
                          round_id = "R1",
                          fm = "pa",
                          rotation = "oblimin",
                          use_poly = TRUE,
                          min_loading = 0.40,
                          cross_loading_diff = 0.20,
                          min_items_per_factor = 3,
                          alpha_threshold = 0.70,
                          auto_refine = TRUE,
                          min_factors = 1,
                          max_factors = NULL,
                          force_nfactors = NULL,
                          plot_parallel = FALSE,
                          verbose = TRUE) {
  df_round <- df_round %>% dplyr::mutate(dplyr::across(everything(), as.numeric))
  n <- nrow(df_round)
  
  nf <- if (!is.null(force_nfactors)) {
    force_nfactors
  } else {
    decide_nfactors(df_round, fm = fm, use_poly = use_poly, min_factors = min_factors, max_factors = max_factors, plot = plot_parallel)
  }
  
  R <- if (use_poly) psych::polychoric(df_round)$rho else stats::cor(df_round, use = "pairwise.complete.obs")
  fact_test <- factorability_tests(R, n)
  
  fa_fit <- psych::fa(R, nfactors = nf, n.obs = n, fm = fm, rotate = rotation)
  load_eval <- evaluate_loadings(fa_fit, min_loading = min_loading, cross_loading_diff = cross_loading_diff)
  clusters <- clusters_from_loadings(load_eval)
  reliability <- compute_reliability(df_round, clusters, check_keys = TRUE)
  
  results <- list(
    round = round_id,
    n = n,
    nfactors_initial = nf,
    factorability = fact_test,
    efa_initial = fa_fit,
    loadings_initial = loadings_table(fa_fit),
    load_eval_initial = load_eval,
    clusters_initial = clusters,
    reliability_initial = reliability
  )
  
  iter <- 0
  kept_items <- colnames(df_round)
  while (auto_refine) {
    iter <- iter + 1
    if (iter > 6) break
    
    to_drop <- pick_items_to_drop(load_eval, reliability, min_items_per_factor = min_items_per_factor, alpha_threshold = alpha_threshold)
    if (length(to_drop) == 0) break
    
    kept_items <- setdiff(kept_items, to_drop)
    if (length(kept_items) < max(2, nf)) break
    df_iter <- df_round[, kept_items, drop = FALSE]
    
    # If you want to re-decide nfactors dynamically, uncomment:
    # nf <- if (!is.null(force_nfactors)) force_nfactors else decide_nfactors(df_iter, fm = fm, use_poly = use_poly, min_factors = min_factors, max_factors = max_factors, plot = FALSE)
    
    R_iter <- if (use_poly) psych::polychoric(df_iter)$rho else stats::cor(df_iter, use = "pairwise.complete.obs")
    fa_fit <- psych::fa(R_iter, nfactors = nf, n.obs = nrow(df_iter), fm = fm, rotate = rotation)
    load_eval <- evaluate_loadings(fa_fit, min_loading = min_loading, cross_loading_diff = cross_loading_diff)
    clusters <- clusters_from_loadings(load_eval)
    reliability <- compute_reliability(df_iter, clusters, check_keys = TRUE)
    
    if (verbose) {
      cat(sprintf("\n[%s] Iteration %d: Dropped items: %s\n", round_id, iter, paste(to_drop, collapse = ", ")))
    }
  }
  
  results$final_items <- kept_items
  results$efa_final <- fa_fit
  results$loadings_final <- loadings_table(fa_fit)
  results$load_eval_final <- load_eval
  results$clusters_final <- clusters
  results$reliability_final <- reliability
  results$iterations <- iter - 1
  
  if (verbose) {
    cat(sprintf("\n=== %s SUMMARY ===\n", round_id))
    cat(sprintf("N = %d; Initial nfactors = %d; Final items kept = %d of %d; Iterations = %d\n",
                results$n, results$nfactors_initial, length(results$final_items), ncol(df_round), results$iterations))
    if (!is.null(results$factorability$KMO)) {
      cat("KMO overall MSA: ", round(results$factorability$KMO$MSA, 3), "\n")
    }
    if (!is.null(results$factorability$Bartlett)) {
      cat("Bartlett chi2(df): ", round(results$factorability$Bartlett$chisq, 2), " (df=", results$factorability$Bartlett$df, "), p=",
          signif(results$factorability$Bartlett$p.value, 3), "\n", sep = "")
    }
    cat("\nFinal factor loadings (sorted):\n")
    print(psych::fa.sort(results$efa_final)$loadings, cutoff = 0.30)
    cat("\nReliability by factor (std. alpha, raw | ordinal):\n")
    purrr::iwalk(results$reliability_final, function(r, fac) {
      if (!is.list(r) || is.null(r$factor)) return()
      cat(sprintf("- %s: items=%d | alpha_raw=%s | alpha_ord=%s\n",
                  r$factor, r$n_items,
                  ifelse(is.na(r$alpha_raw), "NA", sprintf("%.3f", r$alpha_raw)),
                  ifelse(is.na(r$alpha_ord), "NA", sprintf("%.3f", r$alpha_ord))))
    })
  }
  
  invisible(results)
}

# --------- Common args for all rounds ----------
common_args <- list(
  fm = "pa",
  rotation = "oblimin",
  use_poly = TRUE,
  min_loading = 0.40,
  cross_loading_diff = 0.20,
  min_items_per_factor = 3,
  alpha_threshold = 0.70,
  auto_refine = FALSE,         # set FALSE to only evaluate without dropping
  min_factors = 1,
  max_factors = 1,
  force_nfactors = NULL,      # set to 2 to force a 2-factor solution
  plot_parallel = FALSE,
  verbose = TRUE
)

# --------- Run for selected rounds with selected columns ----------
results_list <- list()
for (rd in cfg$use_rounds) {
  items_rd <- selected_items[[rd]]
  if (length(items_rd) < cfg$min_items_required) {
    cat(sprintf("\n[%s] Skipping: only %d items after selection; need at least %d.\n",
                rd, length(items_rd), cfg$min_items_required))
    next
  }
  df_round <- dat[, items_rd, drop = FALSE]
  res <- do.call(run_round_efa, c(list(df_round = df_round, round_id = rd), common_args))
  results_list[[rd]] <- res
}

all_results <- results_list

# --------- Accessing outputs ----------
# Example: final sorted loadings
# psych::fa.sort(all_results$R1$efa_final)$loadings
# psych::fa.sort(all_results$R2$efa_final)$loadings
# psych::fa.sort(all_results$R3$efa_final)$loadings

# Example: reliability tables (raw/ordinal)
# all_results$R1$reliability_final
# all_results$R2$reliability_final
# all_results$R3$reliability_final

# Example: full per-item evaluation (final)
# all_results$R1$load_eval_final
# all_results$R2$load_eval_final
# all_results$R3$load_eval_final

sink()