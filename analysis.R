args <- commandArgs(trailingOnly = TRUE)
config_path <- args[[1]]

suppressPackageStartupMessages({
  library(jsonlite)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(lme4)
  library(lmerTest)
  library(emmeans)
})

cfg <- jsonlite::fromJSON(config_path, simplifyVector = FALSE)
data_path <- cfg$data_path
out_dir <- cfg$out_dir
response <- cfg$response
formula_string <- cfg$formula
fixed_vars <- unlist(cfg$fixed_vars)
factor_vars <- unlist(cfg$factor_vars)
random_group <- cfg$random_group
anova_type <- cfg$anova_type
ddf <- cfg$ddf
pairwise_adjust <- cfg$pairwise_adjust
interaction_terms <- cfg$interaction_terms

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dat <- readr::read_csv(data_path, show_col_types = FALSE)


# ---------- Acoustic preprocessing ----------
prep <- cfg$preprocess

z_global <- function(x) {
  s <- sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - m) / s
}

z_by_group <- function(x, g) {
  ave(x, g, FUN = function(v) {
    s <- sd(v, na.rm = TRUE)
    m <- mean(v, na.rm = TRUE)
    if (is.na(s) || s == 0) return(rep(0, length(v)))
    (v - m) / s
  })
}

preprocess_log <- c()

if (!is.null(prep) && isTRUE(prep$enabled)) {
  scope <- prep$scope
  speaker_col <- prep$speaker_col
  rules <- prep$rules

  needs_speaker <- identical(scope, "Speaker-wise")
  if (length(rules) > 0) {
    for (i in seq_along(rules)) if (identical(rules[[i]]$mode, "Lobanov")) needs_speaker <- TRUE
  }
  if (needs_speaker) {
    if (is.null(speaker_col) || !nzchar(speaker_col) || !(speaker_col %in% names(dat))) {
      stop("Speaker-wise/Lobanov preprocessing requested but speaker column is missing.")
    }
  }

  if (length(rules) > 0) {
    for (i in seq_along(rules)) {
      rule <- rules[[i]]
      col <- rule$column
      kind <- rule$kind
      mode <- rule$mode
      if (!(col %in% names(dat))) stop(paste("Preprocess column not found:", col))
      if (!is.numeric(dat[[col]])) stop(paste("Preprocess column must be numeric:", col))
      original <- dat[[col]]

      if (kind == "duration") {
        if (mode == "log + Z-score") {
          if (any(original <= 0, na.rm = TRUE)) stop(paste("Duration must be > 0 for log transform:", col))
          transformed <- log(original)
          dat[[col]] <- if (scope == "Speaker-wise") z_by_group(transformed, dat[[speaker_col]]) else z_global(transformed)
        } else if (mode == "Z-score only") {
          dat[[col]] <- if (scope == "Speaker-wise") z_by_group(original, dat[[speaker_col]]) else z_global(original)
        }
      }

      if (kind == "pitch") {
        if (mode == "Semitone + Z-score") {
          ref <- if (!is.null(rule$pitch_ref_hz)) as.numeric(rule$pitch_ref_hz) else 1
          if (any(original <= 0, na.rm = TRUE)) stop(paste("F0 must be > 0 for semitone transform:", col))
          transformed <- 12 * log2(original / ref)
          dat[[col]] <- if (scope == "Speaker-wise") z_by_group(transformed, dat[[speaker_col]]) else z_global(transformed)
        } else if (mode == "Z-score only") {
          dat[[col]] <- if (scope == "Speaker-wise") z_by_group(original, dat[[speaker_col]]) else z_global(original)
        }
      }

      if (kind == "intensity" && mode == "Z-score only") {
        dat[[col]] <- if (scope == "Speaker-wise") z_by_group(original, dat[[speaker_col]]) else z_global(original)
      }

      if (kind == "formant" && mode == "Lobanov") {
        dat[[col]] <- z_by_group(original, dat[[speaker_col]])
      }

      scope_txt <- if (grepl("Z-score", mode)) paste0(" [", scope, "]") else if (mode == "Lobanov") " [Speaker-wise]" else ""
      preprocess_log <- c(preprocess_log, paste0(col, ": ", kind, " -> ", mode, scope_txt))
    }
  }
}
if (length(preprocess_log) == 0) preprocess_log <- "No acoustic preprocessing applied."
writeLines(preprocess_log, file.path(out_dir, "preprocessing_log.txt"))

for (v in factor_vars) {
  if (v %in% names(dat)) dat[[v]] <- as.factor(dat[[v]])
}
char_cols <- names(dat)[vapply(dat, is.character, logical(1))]
for (v in char_cols) dat[[v]] <- as.factor(dat[[v]])

options(contrasts = c('contr.sum', 'contr.poly'))
form <- as.formula(formula_string)
writeLines(formula_string, file.path(out_dir, 'model_formula.txt'))
has_random <- grepl('\\|', formula_string)

if (has_random) {
  model <- lmerTest::lmer(
    form,
    data = dat,
    REML = TRUE,
    na.action = na.omit,
    control = lmerControl(optimizer = 'bobyqa', optCtrl = list(maxfun = 2e5))
  )
} else {
  model <- lm(form, data = dat, na.action = na.omit)
}

sink(file.path(out_dir, 'model_summary.txt'))
print(summary(model))
sink()

coef_tab <- as.data.frame(coef(summary(model)))
coef_tab$term <- rownames(coef_tab)
rownames(coef_tab) <- NULL
coef_tab <- coef_tab %>% relocate(term)
readr::write_csv(coef_tab, file.path(out_dir, 'fixed_effect_t_tests.csv'))

if (has_random) {
  a <- as.data.frame(anova(model, type = anova_type, ddf = ddf))
} else {
  a <- as.data.frame(anova(model))
}
a$term <- rownames(a)
rownames(a) <- NULL
a <- a %>% relocate(term)
readr::write_csv(a, file.path(out_dir, 'anova_F_tests.csv'))

diag_lines <- c(paste('N used:', nobs(model)))
if (has_random) {
  singular <- lme4::isSingular(model, tol = 1e-4)
  diag_lines <- c(diag_lines, paste('Singular fit:', singular))
  conv <- model@optinfo$conv$lme4$messages
  if (is.null(conv)) {
    diag_lines <- c(diag_lines, 'Convergence messages: none')
  } else {
    diag_lines <- c(diag_lines, paste('Convergence:', paste(conv, collapse = ' | ')))
  }
}
writeLines(diag_lines, file.path(out_dir, 'model_diagnostics.txt'))

safe_name <- function(x) gsub('[^A-Za-z0-9_\\-]+', '_', x)
is_factor_like <- function(v) v %in% names(dat) && (is.factor(dat[[v]]) || is.character(dat[[v]]))

emm_targets <- unique(fixed_vars[vapply(fixed_vars, is_factor_like, logical(1))])
for (v in emm_targets) {
  specs <- as.formula(paste('~', paste0('`', v, '`')))
  emm <- try(emmeans(model, specs = specs), silent = TRUE)
  if (!inherits(emm, 'try-error')) {
    emm_df <- as.data.frame(emm)
    readr::write_csv(emm_df, file.path(out_dir, paste0('emmeans_', safe_name(v), '.csv')))
    if (nrow(emm_df) > 1) {
      pw <- as.data.frame(pairs(emm, adjust = pairwise_adjust))
      readr::write_csv(pw, file.path(out_dir, paste0('pairwise_', safe_name(v), '.csv')))
    }
  }
}

if (length(interaction_terms) > 0) {
  for (i in seq_along(interaction_terms)) {
    vars <- unlist(interaction_terms[[i]])
    if (length(vars) < 2 || !all(vars %in% names(dat))) next

    spec_text <- paste(paste0('`', vars, '`'), collapse = ' * ')
    emm <- try(emmeans(model, specs = as.formula(paste('~', spec_text))), silent = TRUE)
    label <- safe_name(paste(vars, collapse = '_X_'))
    if (!inherits(emm, 'try-error')) {
      emm_df <- as.data.frame(emm)
      readr::write_csv(emm_df, file.path(out_dir, paste0('emmeans_', label, '.csv')))
      pw <- try(as.data.frame(pairs(emm, adjust = pairwise_adjust)), silent = TRUE)
      if (!inherits(pw, 'try-error')) {
        readr::write_csv(pw, file.path(out_dir, paste0('pairwise_', label, '.csv')))
      }
    }

    if (length(vars) >= 2 && is_factor_like(vars[1]) && is_factor_like(vars[2])) {
      xvar <- vars[1]
      tracevar <- vars[2]
      emm2 <- try(as.data.frame(emmeans(model, specs = as.formula(paste('~', paste0('`', xvar, '`'), '*', paste0('`', tracevar, '`'))))), silent = TRUE)
      if (!inherits(emm2, 'try-error')) {
        ci_low <- if ('lower.CL' %in% names(emm2)) 'lower.CL' else 'asymp.LCL'
        ci_high <- if ('upper.CL' %in% names(emm2)) 'upper.CL' else 'asymp.UCL'
        p <- ggplot() +
          geom_jitter(
            data = dat,
            aes(x = .data[[xvar]], y = .data[[response]], colour = .data[[tracevar]]),
            width = 0.10, alpha = 0.16, size = 1.45
          ) +
          geom_line(
            data = emm2,
            aes(x = .data[[xvar]], y = emmean, colour = .data[[tracevar]], group = .data[[tracevar]]),
            linewidth = 1.15
          ) +
          geom_point(
            data = emm2,
            aes(x = .data[[xvar]], y = emmean, colour = .data[[tracevar]]),
            size = 3.4
          ) +
          geom_errorbar(
            data = emm2,
            aes(x = .data[[xvar]], ymin = .data[[ci_low]], ymax = .data[[ci_high]], colour = .data[[tracevar]]),
            width = 0.07, linewidth = 0.85
          ) +
          scale_colour_manual(values = pretty_palette) +
          labs(
            x = xvar,
            y = response_label,
            colour = tracevar,
            title = paste(xvar, "×", tracevar),
            subtitle = "Transformed observations + estimated marginal means + 95% CI"
          ) +
          pretty_theme()
        ggsave(file.path(out_dir, paste0('interaction_', label, '.png')), p, width = 8, height = 5.5, dpi = 180)
      }
    }
  }
}

plot_vars <- unique(c(fixed_vars, unlist(interaction_terms)))
plot_vars <- plot_vars[vapply(plot_vars, is_factor_like, logical(1))]
for (v in plot_vars) {
  p1 <- ggplot(dat, aes(x = .data[[v]], y = .data[[response]], fill = .data[[v]])) +
    geom_violin(trim = FALSE, alpha = 0.55, colour = NA) +
    geom_jitter(width = 0.10, alpha = 0.22, size = 1.35, colour = "#263238") +
    stat_summary(fun = mean, geom = 'point', size = 3.2, shape = 21, fill = "white", stroke = 1.0) +
    scale_fill_manual(values = pretty_palette) +
    guides(fill = "none") +
    labs(
      x = v,
      y = response_label,
      title = paste("Distribution by", v),
      subtitle = "Transformed observations + group mean"
    ) +
    pretty_theme()
  ggsave(file.path(out_dir, paste0('violin_raw_', safe_name(v), '.png')), p1, width = 7, height = 5, dpi = 180)

  if (!is.null(random_group) && nzchar(random_group) && random_group %in% names(dat)) {
    speaker_df <- dat %>%
      group_by(.data[[random_group]], .data[[v]]) %>%
      summarise(y_mean = mean(.data[[response]], na.rm = TRUE), .groups = 'drop')
    p2 <- ggplot(speaker_df, aes(x = .data[[v]], y = y_mean, group = .data[[random_group]])) +
      geom_line(alpha = 0.23, linewidth = 0.65, colour = "#7B8794") +
      geom_point(alpha = 0.50, size = 1.7, colour = "#607080") +
      stat_summary(aes(group = 1), fun = mean, geom = 'line', linewidth = 1.35, colour = "#263238") +
      stat_summary(aes(group = 1), fun = mean, geom = 'point', size = 3.3, colour = "#263238") +
      labs(
        x = v,
        y = paste("Speaker mean:", response_label),
        title = paste("Speaker-wise change by", v),
        subtitle = paste("Thin lines =", random_group, "· dark line = grand mean")
      ) +
      pretty_theme()
    ggsave(file.path(out_dir, paste0('speakerwise_', safe_name(v), '.png')), p2, width = 7, height = 5, dpi = 180)
  }
}

cat('Analysis completed successfully.\n')
cat('Formula:', formula_string, '\n')
