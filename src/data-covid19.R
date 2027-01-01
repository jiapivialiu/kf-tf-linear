#!/usr/bin/env Rscript

# Rebuild Figure 5 at the data horizon reported in the paper.
# Usage: Rscript src/data-covid19.R [INPUT_CSV]

compat_dll <- Sys.getenv("TVD_COMPAT_DLL", "")
if (nzchar(compat_dll)) {
  suppressPackageStartupMessages(library(tvdenoising))
  dyn.load(normalizePath(compat_dll, mustWork = TRUE))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(rtestim)
})

if (packageVersion("rtestim") != package_version("1.0.2")) {
  stop("Figure 5 is pinned to rtestim 1.0.2 for reproducible estimates.")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) {
  stop("Expected at most one optional INPUT_CSV argument.")
}

out_pdf <- Sys.getenv(
  "FIGURE_OUTPUT",
  unset = here::here("fig", "bc-covid.pdf")
)
dir.create(dirname(out_pdf), recursive = TRUE, showWarnings = FALSE)

pdf14 <- function(filename, width, height, ...) {
  grDevices::pdf(
    file = filename,
    width = width,
    height = height,
    version = "1.4",
    useDingbats = FALSE,
    ...
  )
}

input_csv <- if (length(args) == 1L) {
  args[[1]]
} else {
  here::here("data", "health-infobase-covid19.csv")
}
can_dat <- read_csv(normalizePath(input_csv, mustWork = TRUE),
                    show_col_types = FALSE)

bc_dat <- can_dat %>%
  filter(prname == "British Columbia") %>%
  transmute(
    date = as.Date(date, format = "%d-%m-%Y"),
    totalcases = suppressWarnings(as.numeric(totalcases))
  ) %>%
  filter(date <= as.Date("2024-06-30"), !is.na(totalcases)) %>%
  arrange(date)

# Exclude the first 60 calendar days before differencing weekly totals.
cutoff <- min(bc_dat$date) + 60L
bc_dat <- filter(bc_dat, date >= cutoff)
stopifnot(nrow(bc_dat) > 1L, all(diff(as.integer(bc_dat$date)) == 7L))

# Keep the same regularization path as in the analysis-window comparison.
fit <- estimate_rt(observed_counts = pmax(diff(bc_dat$totalcases), 0),
                   korder = 2L,
                   x = bc_dat$date[-1],
                   nsol = 50L,
                   lambdamax = 567836.06598575879,
                   lambda_min_ratio = 1e-4)
fig <- plot(fit) +
  scale_x_date(expand = expansion()) +
  scale_color_viridis_c(trans = "log10",
                        breaks = c(1, 10, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L),
                        labels = c(1, 10, expression(10^2), expression(10^3),
                                   expression(10^4), expression(10^5),
                                   expression(10^6)),
                        name = expression(lambda)) +
  labs(y = expression("Estimated " * R[t]), x = "Reporting time") +
  theme_bw(base_size = 16, base_family = "sans") +
  theme(
    legend.position = "bottom",
    legend.key.width = grid::unit(.1, "npc"),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 12.5),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 15)
  )

ggsave(out_pdf, plot = fig, width = 8, height = 4, device = pdf14)
message("Wrote ", normalizePath(out_pdf))
