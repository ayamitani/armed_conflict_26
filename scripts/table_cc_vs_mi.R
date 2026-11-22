library(tidyverse)
library(mice)
library(sandwich)
library(kableExtra)

# Comparison of complete-case (HC1) and multiple-imputation estimates.
# Multilevel imputation (2l.lmer) uses country as the cluster. Analysis models
# include country and year fixed effects. MI intervals use Rubin's rules.

finaldata <- read.csv("./data/processed/final_data.csv", header = TRUE)
names(finaldata) <- make.names(names(finaldata))

midata <- finaldata |>
  mutate(
    iso_num = as.numeric(as.factor(iso)),
    loggdp = log(gdp_1000)
  ) |>
  select(-iso)

# Dry run to obtain the default method vector and predictor matrix.
mice0 <- mice(midata, seed = 100, m = 5, maxit = 0, printFlag = FALSE)

imputed_vars <- c(
  "urban", "male_edu", "temp", "rainfall_1000", "loggdp", "pop_dens",
  "maternal_mortality", "infant_mortality", "neonatal_mortality", "under5_mortality"
)

meth <- mice0$method
meth[imputed_vars] <- "2l.lmer"

pred <- mice0$predictorMatrix
pred[imputed_vars, "iso_num"] <- -2

message("Running multiple imputation (m = 10, maxit = 20)...")
mice.multi.out <- mice(
  midata,
  seed = 100,
  m = 10,
  maxit = 20,
  method = meth,
  predictorMatrix = pred,
  printFlag = FALSE
)

dir.create("./outputs", showWarnings = FALSE)

png(
  "./outputs/mice_convergence.png",
  width = 11,
  height = 8,
  units = "in",
  res = 150
)
plot(mice.multi.out)
dev.off()

save(mice.multi.out, file = "./outputs/mice_out.RData")

form_base <- paste(
  "-1 + armed_conflict + loggdp + oecd + pop_dens + urban +",
  "age_dep + male_edu + temp + rainfall_1000 + earthquake + drought +",
  "as.factor(iso_num) + as.factor(year)"
)

outcomes <- c(
  Maternal = "maternal_mortality",
  "Under-5" = "under5_mortality",
  Infant = "infant_mortality",
  Neonatal = "neonatal_mortality"
)

fmt_ci <- function(est, lo, hi) {
  sprintf("%.3f\n(%.3f, %.3f)", est, lo, hi)
}

fit_mi <- function(outcome) {
  with(mice.multi.out, lm(as.formula(paste(outcome, "~", form_base))))
}

mi_summaries <- lapply(outcomes, function(outcome) {
  sm <- as.data.frame(
    summary(mice::pool(fit_mi(outcome)), conf.int = TRUE, conf.level = 0.95)
  )
  lo_col <- if ("2.5 %" %in% names(sm)) "2.5 %" else "conf.low"
  hi_col <- if ("97.5 %" %in% names(sm)) "97.5 %" else "conf.high"
  sm |>
    dplyr::filter(!grepl("iso_num|year", term)) |>
    transmute(
      Variable = term,
      MI_CI = fmt_ci(.data$estimate, .data[[lo_col]], .data[[hi_col]])
    )
})

complete_data <- midata |> drop_na()

get_cc <- function(outcome, data) {
  mod <- lm(as.formula(paste(outcome, "~", form_base)), data = data)
  est <- coef(mod)
  se <- sqrt(diag(sandwich::vcovHC(mod, type = "HC1")))
  keep <- !grepl("iso_num|year", names(est)) & !is.na(est)
  tibble(
    Variable = names(est)[keep],
    CC_CI = fmt_ci(
      est[keep],
      est[keep] - 1.96 * se[keep],
      est[keep] + 1.96 * se[keep]
    )
  )
}

cc_models <- lapply(outcomes, get_cc, data = complete_data)

var_labels <- c(
  armed_conflict = "Armed conflict (Yes vs No)",
  loggdp = "log(GDP per capita, \u00d71000 USD)",
  oecd = "OECD member",
  pop_dens = "Population density",
  urban = "Urban residence (%)",
  age_dep = "Age dependency ratio",
  male_edu = "Male education (years)",
  temp = "Mean annual temperature (\u00b0C)",
  rainfall_1000 = "Mean annual rainfall (\u00d71000 mm)",
  earthquake = "Earthquake",
  drought = "Drought"
)

combined <- Map(function(cc, mi) full_join(cc, mi, by = "Variable"), cc_models, mi_summaries)

final_table <- tibble(Variable = unname(var_labels))
outcome_names <- names(outcomes)
for (i in seq_along(combined)) {
  piece <- combined[[i]]
  if (!setequal(piece$Variable, names(var_labels))) {
    stop(
      "Unexpected coefficients for ", outcome_names[i], ": ",
      paste(piece$Variable, collapse = ", ")
    )
  }
  matched <- piece[match(names(var_labels), piece$Variable), ]
  final_table[[paste0("cc_", i)]] <- matched$CC_CI
  final_table[[paste0("mi_", i)]] <- matched$MI_CI
}

# Column order is CC then MI within each outcome.
final_table <- final_table |>
  select(Variable, cc_1, mi_1, cc_2, mi_2, cc_3, mi_3, cc_4, mi_4)

est_cols <- setdiff(names(final_table), "Variable")
final_table[est_cols] <- lapply(final_table[est_cols], linebreak, align = "c")

table_out <- final_table |>
  kable(
    format = "latex",
    caption = "Comparison of Complete Case (CC) and Multiple Imputation (MI) Estimates (95 percent CI)",
    booktabs = TRUE,
    escape = FALSE,
    align = "lcccccccc",
    col.names = c(
      "Variable",
      "Maternal CC", "Maternal MI",
      "Under-5 CC", "Under-5 MI",
      "Infant CC", "Infant MI",
      "Neonatal CC", "Neonatal MI"
    )
  ) |>
  kable_styling(
    full_width = FALSE,
    position = "center",
    font_size = 8,
    latex_options = "hold_position"
  ) |>
  row_spec(0, bold = TRUE, background = "#f0f0f0") |>
  column_spec(1, bold = TRUE) |>
  column_spec(2, background = "#cce5ff") |>
  column_spec(3, background = "#d4edda") |>
  column_spec(4, background = "#cce5ff") |>
  column_spec(5, background = "#d4edda") |>
  column_spec(6, background = "#cce5ff") |>
  column_spec(7, background = "#d4edda") |>
  column_spec(8, background = "#cce5ff") |>
  column_spec(9, background = "#d4edda") |>
  add_header_above(c(
    " " = 1,
    "Maternal Mortality" = 2,
    "Under-5 Mortality" = 2,
    "Infant Mortality" = 2,
    "Neonatal Mortality" = 2
  )) |>
  footnote(
    general = "Values are coefficient estimates with 95 percent confidence intervals. CC = Complete Case (blue); robust HC1 standard errors. MI = Multiple Imputation (green); Rubin rules, m = 10. All models include country and year fixed effects.",
    general_title = "Note: ",
    escape = FALSE,
    threeparttable = TRUE
  )

# kableExtra::save_kable() wraps LaTeX in a standalone document, which cannot
# hold a floating table. Compile an article instead so the caption and note fit.
tex_file <- "./outputs/Table_CC_vs_MI.tex"
# fixed = TRUE copies the replacement literally, so one backslash is enough for \%.
table_tex <- gsub(
  "95 percent",
  paste0("95", "\\", "%"),
  as.character(table_out),
  fixed = TRUE
)
table_tex <- gsub("(%)", paste0("(", "\\", "%)"), table_tex, fixed = TRUE)
writeLines(
  c(
    "\\documentclass[10pt]{article}",
    "\\usepackage{amssymb,amsmath,booktabs,array,multirow,float,colortbl,xcolor,makecell,threeparttable,graphicx,pdflscape,caption}",
    "\\usepackage{geometry}",
    "\\geometry{landscape,margin=0.45in}",
    "\\begin{document}",
    "\\thispagestyle{empty}",
    table_tex,
    "\\end{document}"
  ),
  tex_file
)

owd <- setwd("./outputs")
on.exit(setwd(owd), add = TRUE)
tinytex::xelatex("Table_CC_vs_MI.tex")
setwd(owd)
unlink(c(
  "./outputs/Table_CC_vs_MI.tex",
  "./outputs/Table_CC_vs_MI.aux",
  "./outputs/Table_CC_vs_MI.log"
))
message("Wrote ./outputs/Table_CC_vs_MI.pdf")
