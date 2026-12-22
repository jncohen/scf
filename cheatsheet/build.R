# build.R -- Rebuild the scf cheat sheet from scratch
#
# Runs every example shown on the cheat sheet against the public SCF data,
# saves the plot thumbnails (figures/) and printed output (output/), writes
# the numbers quoted in the text (output/values.tex), and compiles
# scf-cheatsheet.tex with XeLaTeX.
#
# Usage (from this folder):
#   Rscript build.R                        # data in ./data or $SCF_DATA_DIR
#   Rscript build.R D:/Dropbox/Data/scf    # data directory as an argument
#
# Requirements: scf (>= 1.2.0), ggplot2, hexbin; XeLaTeX (TeX Live, MiKTeX,
# or TinyTeX). Fonts ship in fonts/ (SIL Open Font License), so no system
# fonts are needed. The full build takes 5-10 minutes because every standard
# error uses the SCF's 999 replicate weights in each of the 5 implicates.

# ---- Settings --------------------------------------------------------------
args     <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[1] else Sys.getenv("SCF_DATA_DIR", "data")
year     <- 2025
compile  <- as.logical(Sys.getenv("SCF_COMPILE", "TRUE"))  # set FALSE to make figures and output only

suppressPackageStartupMessages({
  library(scf)
  library(ggplot2)
})
stopifnot(packageVersion("scf") >= "1.2.0")

dir.create("figures", showWarnings = FALSE)
dir.create("output",  showWarnings = FALSE)

if (!file.exists(file.path(data_dir, paste0("scf", year, ".rds")))) {
  message("Downloading the ", year, " SCF to ", data_dir, " ...")
  dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)
  old <- setwd(data_dir); scf_download(year); setwd(old)
}

# ---- Helpers ---------------------------------------------------------------
# Console output for the page. Each block is the text print() shows, with
# whole columns removed so it fits a column of the sheet. Numbers are never
# reformatted. `keep` names the columns to keep, as they appear in the header.
console_cols <- function(x, keep, header = NULL) {
  lines <- capture.output(print(x))
  has_all <- vapply(strsplit(trimws(lines), "\\s+"), function(t) all(keep %in% t), TRUE)
  h <- if (is.null(header)) which(has_all)[1] else header
  hdr <- lines[h]
  tok <- gregexpr("\\S+", hdr)[[1]]
  ends <- tok + attr(tok, "match.length") - 1
  names(ends) <- regmatches(hdr, list(tok))[[1]]
  starts <- c(1, head(ends, -1) + 1)
  names(starts) <- names(ends)
  body <- h
  while (body + 1 <= length(lines) && nzchar(trimws(lines[body + 1]))) body <- body + 1
  out <- vapply(lines[h:body], function(l) {
    l <- formatC(l, width = max(ends), flag = "-")
    paste(vapply(keep, function(k) substr(l, starts[[k]], ends[[k]]), ""),
          collapse = "")
  }, "")
  paste("#>", out)
}
write_lines <- function(x, file) writeLines(x, file.path("output", file))

# Thumbnail sizing: shrink the text of the package's own theme to fit a
# 2.5-inch plot. Sizes and margins change; anything else changed for the
# page (axis labels on the histogram, dollar labels) is marked below.
thumb <- function(p, file, w = 2.55, h = 1.30) {
  p <- p +
    theme(text = element_text(size = 7),plot.title = element_blank(), plot.subtitle = element_blank(),
          plot.margin = margin(2, 4, 2, 2),
          legend.key.size = unit(6, "pt"),
          legend.text = element_text(size = 5.5),
          legend.title = element_text(size = 6),
          axis.title = element_text(size = 5.6),
          axis.text = element_text(size = 5.5))
  ggsave(file.path("figures", file), p, width = w, height = h,
         device = grDevices::pdf, useDingbats = FALSE)
  invisible(p)
}
dollars <- function(x) {   # axis labels such as $300K
  ifelse(abs(x) >= 1e6, paste0("$", formatC(x / 1e6, format = "f", digits = 1), "M"),
         ifelse(abs(x) >= 1e3, paste0("$", formatC(x / 1e3, format = "f", digits = 0), "K"),
                paste0("$", x)))
}

# ---- 1. Load and prepare (front, columns 1-2) -----------------------------
scf25 <- scf_load(year, data_directory = data_dir)
write_lines(paste("#>", capture.output(print(scf25))), "load.txt")

scf25 <- scf_update(scf25,
  educ  = factor(edcl, 1:4, c("No HS", "HS/GED", "Some coll.", "BA+")),
  race  = factor(racecl4, 1:4, c("White", "Black", "Hispanic", "Other")),
  sex   = factor(hhsex, 1:2, c("Male", "Female")),
  owner = hhouses == 1,
  rich  = networth >= 1e6,
  log_inc = log(pmax(income, 1)),
  log_nw  = log(pmax(networth, 1))
)

# ---- 2. Describe (front, column 3) -----------------------------------------
f <- scf_freq(scf25, ~educ)
write_lines(console_cols(f, c("category", "proportion", "se_proportion")), "freq.txt")

x <- scf_xtab(scf25, ~educ, ~owner, scale = "row")
write_lines(paste("#>", capture.output(print(x))[-(1:4)]), "xtab.txt")

md <- scf_median(scf25, ~networth, by = ~educ)
write_lines(console_cols(md, c("group", "estimate", "se", "n")), "median.txt")

mn <- scf_mean(scf25, ~income)
pc <- scf_percentile(scf25, ~networth, q = 0.9)
rt <- scf_ratio(scf25, ~debt, ~income)
ps <- scf_pctile_sum(scf25, ~networth, probs = c(0, 0.5, 0.9, 1),
                     labels = c("Bottom 50", "50-90", "Top 10"))
write_lines(console_cols(ps, c("group", "estimate", "se", "n")), "pctile_sum.txt")

# ---- 3. Visualize (back, columns 1-2) ---------------------------------------
thumb(scf_plot_dbar(scf25, ~educ), "dbar.pdf")
thumb(scf_plot_bbar(scf25, ~educ, ~owner, percent_by = "row",
                    fill_colors = c("grey75", "#0072B2")) +
        theme(legend.position = "top", legend.margin = margin(0, 0, -4, 0)),
      "bbar.pdf")
thumb(scf_plot_cbar(scf25, ~networth, ~race, stat = "median") +
        scale_y_continuous(labels = dollars), "cbar.pdf")
thumb(scf_plot_dist(scf25, ~age, bins = 8), "dist.pdf")
# The histogram labels every bin; for the thumbnail, label every 10th.
h <- scf_plot_hist(scf25, ~income, bins = 40, xlim = c(0, 4e5))
lv <- levels(h$data$category)
thumb(h + scale_x_discrete(drop = FALSE, breaks = lv[c(1, 11, 21, 31)],
                           labels = c("$0", "$100K", "$200K", "$300K")) +
        theme(axis.text.x = element_text(angle = 0, hjust = 0.5)), "hist.pdf")
thumb(scf_plot_smooth(scf25, ~networth, xlim = c(0, 2e6), color = "#0072B2") +
        scale_x_continuous(labels = dollars), "smooth.pdf")
thumb(scf_plot_hex(scf_subset(scf25, income > 0), ~age, ~log_inc, bins = 30) +
        theme(legend.position = "right"), "hex.pdf")

# ---- 4. Test and model (back, columns 3-4) ---------------------------------
tt <- scf_ttest(scf25, ~networth, ~sex)
pt <- scf_prop_test(scf25, ~owner, ~sex)
write_lines(c(console_cols(pt, c("estimate", "std.error", "t.value", "p.value")),
              console_cols(pt, c("group", "proportion"))), "prop_test.txt")

m1 <- scf_ols(scf25, log_nw ~ age + log_inc + educ)
m2 <- scf_logit(scf25, owner ~ age + log_inc + educ)
reg <- capture.output(invisible(scf_regtable(m1, m2,
                       model.names = c("OLS", "Logit (OR)"))))
reg <- reg[seq_len(grep("^AIC", reg)[1])]          # console table only
write_lines(paste("#>", reg), "regtable.txt")

imp <- scf_implicates(scf_median(scf25, ~networth), long = TRUE)
write_lines(console_cols(imp, c("implicate", "estimate", "se")), "implicates.txt")

# ---- 5. Numbers quoted in the text -----------------------------------------
v <- c(
  scfYear      = year,
  scfDollarYr  = scf25$dollar_year,
  scfNresp     = format(nrow(scf25$mi_design[[1]]$variables), big.mark = ","),
  scfNhh       = format(round(scf25$n_households / 1e6)),
  scfMeanInc   = format(mn$results$estimate),
  scfPninety   = format(pc$results$estimate),
  scfDebtInc   = formatC(rt$results$estimate, format = "f", digits = 2),
  scfTtDiff    = sprintf("%.2f", tt$results$estimate),  # as print() shows it
  scfVersion   = as.character(packageVersion("scf")),
  scfBuildDate = format(Sys.Date(), "%B %Y")
)
writeLines(sprintf("\\newcommand{\\%s}{%s}", names(v), v),
           file.path("output", "values.tex"))

# ---- 6. Compile -------------------------------------------------------------
if (compile) {
  for (i in 1:2) {
    status <- system2("xelatex", c("-interaction=nonstopmode", "-halt-on-error",
                                   "scf-cheatsheet.tex"), stdout = FALSE)
    if (status != 0) stop("XeLaTeX failed; see scf-cheatsheet.log")
  }
  message("Done: scf-cheatsheet.pdf")
}
