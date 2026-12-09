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


# ---------- emmeans / mixed-model degrees-of-freedom settings ----------
# emmeans disables finite-df calculations above 3000 observations by default.
# Raise the limits to the current dataset size so Satterthwaite / Kenward-Roger
# can be used when requested.
df_limit <- max(3000L, nrow(dat) + 100L)
emmeans::emm_options(
  lmer.df = if (identical(ddf, "Kenward-Roger")) "kenward-roger" else "satterthwaite",
  lmerTest.limit = df_limit,
  pbkrtest.limit = df_limit
)

# ---------- Plot labels and visual theme ----------
response_label <- response

if (!is.null(prep) && isTRUE(prep$enabled) && length(prep$rules) > 0) {
  for (i in seq_along(prep$rules)) {
    rule <- prep$rules[[i]]
    if (identical(rule$column, response)) {
      mode <- rule$mode

      if (identical(mode, "Lobanov")) {
        response_label <- paste0(response, " (Lobanov-normalized)")
      } else if (identical(mode, "log + Z-score")) {
        scope_txt <- if (identical(prep$scope, "Speaker-wise")) "speaker-wise z" else "global z"
        response_label <- paste0(response, " (log + ", scope_txt, ")")
      } else if (identical(mode, "Semitone + Z-score")) {
        scope_txt <- if (identical(prep$scope, "Speaker-wise")) "speaker-wise z" else "global z"
        response_label <- paste0(response, " (semitone + ", scope_txt, ")")
      } else if (identical(mode, "Z-score only")) {
        scope_txt <- if (identical(prep$scope, "Speaker-wise")) "speaker-wise z" else "global z"
        response_label <- paste0(response, " (", scope_txt, ")")
      }
    }
  }
}

pretty_palette <- c(
  "#466A8F",
  "#C96F55",
  "#668D6D",
  "#8A71A8",
  "#C39A45",
  "#4F8C8D",
  "#B66B7A",
  "#707D8C"
)

pretty_theme <- function() {
  ggplot2::theme_minimal(base_size = 14, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = 16, face = "bold",
        colour = "#1F2933",
        margin = ggplot2::margin(b = 6)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 11.5,
        colour = "#66727D",
        margin = ggplot2::margin(b = 10)
      ),
      axis.title = ggplot2::element_text(
        size = 12.5, face = "bold", colour = "#303840"
      ),
      axis.text = ggplot2::element_text(
        size = 11, colour = "#36414A"
      ),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        colour = "#E6EAED", linewidth = 0.45
      ),
      legend.position = "top",
      legend.title = ggplot2::element_text(face = "bold"),
      legend.text = ggplot2::element_text(size = 10.5),
      plot.margin = ggplot2::margin(12, 14, 12, 12)
    )
}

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

      # All cell-to-cell comparisons are retained as an advanced output.
      pw <- try(as.data.frame(pairs(emm, adjust = pairwise_adjust)), silent = TRUE)
      if (!inherits(pw, 'try-error')) {
        readr::write_csv(pw, file.path(out_dir, paste0('pairwise_', label, '.csv')))
      }

      # For a two-factor interaction, provide the follow-ups that map directly
      # onto the interaction question: simple effects and contrasts of contrasts.
      if (length(vars) == 2 && all(vapply(vars, is_factor_like, logical(1)))) {
        xvar <- vars[1]
        tracevar <- vars[2]

        simple_x <- try(
          as.data.frame(pairs(emm, simple = xvar, adjust = pairwise_adjust)),
          silent = TRUE
        )
        if (!inherits(simple_x, 'try-error')) {
          readr::write_csv(
            simple_x,
            file.path(out_dir, paste0('simple_effects_', safe_name(xvar), '_by_', safe_name(tracevar), '.csv'))
          )
        }

        simple_trace <- try(
          as.data.frame(pairs(emm, simple = tracevar, adjust = pairwise_adjust)),
          silent = TRUE
        )
        if (!inherits(simple_trace, 'try-error')) {
          readr::write_csv(
            simple_trace,
            file.path(out_dir, paste0('simple_effects_', safe_name(tracevar), '_by_', safe_name(xvar), '.csv'))
          )
        }

        int_con <- try(
          as.data.frame(contrast(emm, interaction = c('pairwise', 'pairwise'), adjust = pairwise_adjust)),
          silent = TRUE
        )
        if (!inherits(int_con, 'try-error')) {
          readr::write_csv(
            int_con,
            file.path(out_dir, paste0('interaction_contrasts_', label, '.csv'))
          )
        }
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
