needed <- c('lme4','lmerTest','emmeans','ggplot2','readr','jsonlite','dplyr','tidyr')
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = 'https://cloud.r-project.org')
