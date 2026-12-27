#!/usr/bin/env Rscript

# Horizontal bar chart of health conditions represented in the review.

export_svg <- Sys.getenv("REVIEW_SVG") == "1"
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_file <- if (length(script_arg) > 0L) {
  normalizePath(sub("^--file=", "", script_arg[1]), mustWork = FALSE)
} else {
  normalizePath("scripts/evidence_mapping/plot_health_conditions_bar.R", mustWork = FALSE)
}

project_dir <- dirname(dirname(dirname(script_file)))

required_packages <- c("ggplot2", "dplyr", "scales")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install missing packages first: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(scales)
})

# Explicit healthy groups include periodontal and implant health.
# Absence of caries alone is not evidence of general health.
studies <- read.csv(file.path(project_dir, "data", "evidence_mapping", "health_conditions.csv"),
                    encoding = "UTF-8", check.names = FALSE)
rules <- c(
  "Generally healthy" = "Includes explicitly healthy or apparently healthy groups, including periodontal or implant health. Caries-free alone is insufficient.",
  "Dental caries" = "Includes reported caries, caries severity and mixed caries status.",
  "Not assessed/reported" = "No specific condition reported. Includes Velsko 2023, described as mixed oral health status without details in Table 1. Exclusive category.",
  "Periodontal / peri-implant conditions" = "Includes gingival, periodontal and peri-implant conditions.",
  "Systemic conditions" = "Includes diabetes (including self-report) and mixed cardiometabolic health.",
  "Dental fluorosis" = "Includes reported dental fluorosis."
)
studies[["Not assessed/reported"]] <- pmax(studies[["Not assessed/reported"]], studies[["Mixed oral health (unspecified)"]])
flags <- as.matrix(studies[,names(rules)])
stopifnot(nrow(studies)==37, !anyDuplicated(studies[[1]]), !anyDuplicated(studies$Title),
          all(flags %in% 0:1), all(rowSums(flags)>0),
          all(rowSums(flags)[flags[,3]==1]==1))
health_conditions <- data.frame(Health_Condition=colnames(flags), n=colSums(flags)) |>
  arrange(desc(n))
# Preserve the supplied order for tied values and display the largest at the top.
health_conditions <- health_conditions |>
  mutate(
    display_order = row_number(),
    Health_Condition = factor(
      Health_Condition,
      levels = rev(Health_Condition)
    )
  )

donut_blue <- "#4F83B6"

bar_plot <- ggplot(
  health_conditions,
  aes(x = n, y = Health_Condition)
) +
  geom_col(
    width = 0.68,
    fill = donut_blue
  ) +
  geom_text(
    aes(label = n),
    hjust = -0.45,
    size = 3.8,
    fontface = "bold",
    color = "#222222"
  ) +
  scale_x_continuous(
    breaks = seq(0, max(health_conditions$n) + 1, by = 2),
    limits = c(0, max(health_conditions$n) + 1.5),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    x = "Number of studies",
    y = NULL
  ) +
  theme_minimal(base_family = "sans", base_size = 10) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "#D9E1E7", linewidth = 0.45),
    axis.text.x = element_text(size = 9, color = "#333333"),
    axis.text.y = element_text(size = 9.5, color = "#222222"),
    axis.title.x = element_text(size = 10, color = "#222222"),
    axis.ticks = element_blank(),
    plot.margin = margin(8, 18, 8, 8)
  )

output_dir <- file.path(project_dir, "figures", "evidence_mapping")
result_dir <- file.path(project_dir, "results", "evidence_mapping")
dir.create(result_dir, recursive=TRUE, showWarnings=FALSE)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
labels <- as.character(health_conditions$Health_Condition)
ids <- sprintf("%02d: %s %s", studies[[1]], studies$Author, studies$Year)
audit <- data.frame(
  Category = labels, Studies = health_conditions$n, Denominator = nrow(studies),
  Percent = sprintf("%.1f", 100 * health_conditions$n / nrow(studies)),
  Coding_rule = unname(rules[labels]),
  Included_studies = vapply(labels, function(k)
    paste(ids[flags[,k] == 1], collapse = "; "), character(1)),
  Note = "Each study counts once per applicable category. Percentages use all studies and may sum to more than 100%. IDs refer to health_conditions.csv.",
  row.names = NULL
)
con <- file(file.path(result_dir, "health_conditions_summary.csv"), "wb")
writeBin(as.raw(c(239,187,191)), con)
csv_line <- function(x) paste0('"', gsub('"', '""', enc2utf8(x), fixed=TRUE), '"', collapse=",")
lines <- c(csv_line(names(audit)), apply(audit, 1, csv_line))
writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\r\n"), "\r\n"))), con)
close(con)
base_file <- file.path(output_dir, "health_conditions_bar")

ggsave(
  paste0(base_file, ".png"), bar_plot,
  width = 180, height = 88, units = "mm", dpi = 600, bg = "white"
)


if (export_svg) {
  if (export_svg) ggsave(
    paste0(base_file, ".svg"), bar_plot,
    width = 180, height = 88, units = "mm",
    device = svglite::svglite, bg = "white"
  )
}

message("Saved bar chart files to: ", normalizePath(output_dir, winslash = "/"))
