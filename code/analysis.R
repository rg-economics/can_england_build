# Permissions and supply: builds the charts in the blog and writes out every number it quotes.
# How to run: Rscript code/analysis.R <data folder> <output folder>
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(readr); library(scales); library(ragg)})
args <- commandArgs(trailingOnly = TRUE)
data_dir <- args[1]; out_dir <- args[2]
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Saves each chart twice. The main copy has no title or source line, because the website adds them
# around the image (they are saved alongside in a .caption.json file). The copy in output/standalone/
# keeps the title and source, for anyone who wants to download or share the chart on its own.
save_web_chart <- function(filename, plot, ..., bg = "white") {
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  metadata <- list(file = basename(filename), title = plot$labels$title,
                   subtitle = plot$labels$subtitle, source = plot$labels$caption)
  jsonlite::write_json(metadata, paste0(filename, ".caption.json"), auto_unbox = TRUE, pretty = TRUE)
  standalone <- file.path(dirname(filename), "standalone", basename(filename))
  dir.create(dirname(standalone), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(standalone, plot = plot, ..., bg = bg)
  artwork <- plot + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL) +
    ggplot2::theme(plot.title = ggplot2::element_blank(),
                   plot.subtitle = ggplot2::element_blank(),
                   plot.caption = ggplot2::element_blank())
  ggplot2::ggsave(filename, plot = artwork, ..., bg = bg)
}

# Chart style: navy for the main series, the lighter RG brand blue for comparisons, Poppins font, a black box around the plot,
# no gridlines, and labels next to the data instead of a legend.
NAVY <- "#051542"; GREY <- "#00A6CC"; INK <- "#000000"; INK2 <- "#4d4d4d"; PANEL <- "#f7f7f7"; BG <- "#ffffff"
theme_rg <- theme_classic(base_size = 15, base_family = "Poppins") +
  theme(plot.background = element_rect(fill = BG, colour = NA),
        panel.background = element_rect(fill = PANEL, colour = NA),
        panel.border = element_rect(fill = NA, colour = INK, linewidth = 1.3),
        panel.grid = element_blank(),
        axis.line = element_blank(),
        axis.ticks = element_line(colour = INK, linewidth = 0.7), axis.ticks.length = unit(5, "pt"),
        axis.text = element_text(colour = INK, size = 13), axis.title = element_text(colour = INK, face = "bold"),
        plot.title = element_text(face = "bold", colour = NAVY, size = 17),
        plot.subtitle = element_text(colour = INK2, size = 14), plot.caption = element_text(colour = INK2, size = 10, hjust = 0),
        legend.position = "none",
        plot.title.position = "plot", plot.caption.position = "plot", plot.margin = margin(14, 18, 10, 14))
save <- function(p, f) save_web_chart(file.path(out_dir, f), p, device = agg_png, width = 10, height = 6.25, dpi = 160, bg = BG)
log <- c()
n0 <- function(x) format(round(x), big.mark = ",", trim = TRUE)   # whole numbers with commas
pc <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
fy_label <- function(y) paste0(y, "-", substr(y + 1, 3, 4))      # 2024 -> "2024-25"

# ---------------------------------------------------------------------------------------------
# 1. Read the data
# ---------------------------------------------------------------------------------------------
# Housing Pipeline outline units: the number of homes proposed through outline planning applications each
# calendar year, from Datta, Kulka and Badii (CAGE, University of Warwick). "Published" is the government's
# own series, which is only available from 2022.
pipe <- read_csv(file.path(data_dir, "housing_pipeline_outline_units.csv"), na = "NA", show_col_types = FALSE) %>%
  rename(year = Year, pipeline = `Housing Pipeline Dataset units`, published = `Published statistics units`)

# Net additional dwellings in England by financial year (April to March), from MHCLG Live Table 118.
# The year in the label is the year the financial year starts, so 2019 means 2019-20.
netadd <- read_csv(file.path(data_dir, "net_additions_england.csv"), show_col_types = FALSE) %>%
  mutate(fy = as.integer(substr(Year, 1, 4))) %>% select(fy, net = England)

# Live Table 118 (November 2026) now has the final figure for 2025-26, so the latest year is an outturn, not an estimate.
LATEST <- max(netadd$fy); NET_LATEST <- netadd$net[netadd$fy == LATEST]
# Homes delivered since the start of this Parliament (9 July 2024). MHCLG's indicators of new supply (17 December 2026)
# estimate 492,600 to 13 December 2026, using the final 2025-26 figure. The 137,900 for 1 April to 13 December 2026 is
# still an early estimate based on energy performance certificates. EPC_2025_26 is the early estimate for 2025-26 that
# MHCLG published before the final figure, used to show how much such estimates have been revised.
EPC_2025_26 <- 196900; EPC_2026_PART <- 137900
DELIVERED <- 492600
DELIVERED_TO <- as.Date("2026-12-13"); TARGET <- 1500000
# Savills' June 2026 forecast of new-build completions in England: an average of 167,500 a year to 2029-30.
# Savills' own completions series: 190,602 in 2024-25, down 4.1% on a year earlier and 10.2% on two years earlier,
# and an estimated 189,000 in 2025-26. The earlier years are backed out of those percentage falls.
SAVILLS_AVG <- 167500
sav_comp <- c(`2022` = 190602 / (1 - 0.102), `2023` = 190602 / (1 - 0.041), `2024` = 190602, `2025` = 189000)

# ---------------------------------------------------------------------------------------------
# 2. Does the pipeline lead net additions? Correlation at each lag, 0 to 8 years
# ---------------------------------------------------------------------------------------------
# For each lag k: compare outline units in calendar year t with net additions in the financial year starting
# in t + k. Only years where both exist are used.
lagcor <- bind_rows(lapply(0:8, function(k) {
  d <- pipe %>% mutate(fy = year + k) %>% inner_join(netadd, by = "fy")
  tibble(lag = k, n = nrow(d), r = cor(d$pipeline, d$net))
}))
write_csv(lagcor %>% mutate(r = round(r, 3)), file.path(out_dir, "lag_correlations.csv"))
best <- lagcor %>% slice_max(r, n = 1)
log <- c(log, sprintf("L lag correlations (lag in years: r, n): %s", paste0(lagcor$lag, ": ", sprintf("%.2f", lagcor$r), " (", lagcor$n, ")", collapse = "; ")),
         sprintf("L best lag %d years (r = %.2f, n = %d); the lag is chosen from the data, so this is the best of nine tries", best$lag, best$r, best$n))

# The same test on year-on-year changes, which strips out slow drifts that both series share.
dlagcor <- bind_rows(lapply(0:8, function(k) {
  d <- pipe %>% mutate(fy = year + k) %>% inner_join(netadd, by = "fy") %>% arrange(fy)
  tibble(lag = k, r_change = cor(diff(d$pipeline), diff(d$net)))
}))
lagcor <- lagcor %>% left_join(dlagcor, by = "lag")
log <- c(log, sprintf("L correlations of year-on-year changes by lag: %s", paste0(dlagcor$lag, ": ", sprintf("%.2f", dlagcor$r_change), collapse = "; ")))

# A spread-out lag. A large site is built over several years and outline is the first stage for only about half of
# proposed homes (Badii, Datta and Kulka 2026), so each year's net additions should reflect proposals made over several
# earlier years rather than one. Here net additions are compared with the average outline units proposed 2 to 5 years
# earlier. Every window from lags a to b (a = 0 to 4, b = a + 1 to 8, at least 10 years of data) is also tried and logged.
win_avg <- function(fy, a, b) sapply(fy, function(y) { xs <- y - (a:b); v <- pipe$pipeline[match(xs, pipe$year)]; if (anyNA(v)) NA else mean(v) })
wins <- bind_rows(lapply(0:4, function(a) bind_rows(lapply((a + 1):8, function(b) {
  d <- netadd %>% mutate(w = win_avg(fy, a, b)) %>% filter(!is.na(w)) %>% arrange(fy)
  if (nrow(d) < 10) return(NULL)
  tibble(a = a, b = b, n = nrow(d), r = cor(d$w, d$net), r_change = cor(diff(d$w), diff(d$net)))
}))))
write_csv(wins %>% mutate(across(c(r, r_change), ~ round(.x, 3))), file.path(out_dir, "window_correlations.csv"))
WA <- 2; WB <- 5
dw <- netadd %>% mutate(w = win_avg(fy, WA, WB)) %>% filter(!is.na(w)) %>% arrange(fy)
mw <- lm(net ~ w, data = dw); ctw <- cor.test(diff(dw$w), diff(dw$net))
w25 <- wins %>% filter(a == WA, b == WB)
log <- c(log, sprintf("W average of outline units %d to %d years earlier: levels r = %.2f, year-on-year changes r = %.2f (p = %.3f; 95%% interval %.2f to %.2f), n = %d (%s to %s)",
                      WA, WB, w25$r, w25$r_change, ctw$p.value, ctw$conf.int[1], ctw$conf.int[2], nrow(dw), fy_label(min(dw$fy)), fy_label(max(dw$fy))),
         sprintf("W windows tried: %d; rank of the %d-%d window by levels r: %d; by changes r: %d; best by levels: lags %d-%d (r = %.2f); best by changes: lags %d-%d (r = %.2f)",
                 nrow(wins), WA, WB, which(arrange(wins, desc(r))$a == WA & arrange(wins, desc(r))$b == WB), which(arrange(wins, desc(r_change))$a == WA & arrange(wins, desc(r_change))$b == WB),
                 slice_max(wins, r)$a, slice_max(wins, r)$b, max(wins$r), slice_max(wins, r_change)$a, slice_max(wins, r_change)$b, max(wins$r_change)),
         sprintf("W line: net additions = %s + %.2f x average outline units; R-squared %.2f; typical error %s; prediction for 2025-26 %s (actual %s)",
                 n0(coef(mw)[1]), coef(mw)[2], summary(mw)$r.squared, n0(summary(mw)$sigma), n0(fitted(mw)[dw$fy == 2025]), n0(NET_LATEST)),
         sprintf("W predictions: 2026-27 %s; 2027-28 %s", n0(predict(mw, tibble(w = win_avg(2026, WA, WB)))), n0(predict(mw, tibble(w = win_avg(2027, WA, WB))))))
# How often would two unrelated drifting series give a change correlation this high for at least one of the windows tried?
sim_window <- function(phi, B = 2000) {
  set.seed(2026); hits <- 0
  for (i in seq_len(B)) {
    o <- as.numeric(arima.sim(list(ar = phi), n = nrow(pipe))); v <- as.numeric(arima.sim(list(ar = phi), n = nrow(netadd)))
    best <- -1
    for (a in 0:4) for (b in (a + 1):8) {
      fy <- netadd$fy[sapply(netadd$fy, function(y) all((y - (a:b)) %in% pipe$year))]
      if (length(fy) < 10) next
      w <- sapply(fy, function(y) mean(o[match(y - (a:b), pipe$year)])); n <- v[match(fy, netadd$fy)]
      best <- max(best, cor(diff(w), diff(n)))
    }
    hits <- hits + (best >= w25$r_change)
  }
  hits / B
}
PHI_W <- unname(ar(netadd$net, order.max = 1, aic = FALSE)$ar)
log <- c(log, sprintf("W null simulation (2,000 runs of two unrelated series, best of all %d windows): chance of a change correlation of %.2f or more: %s (persistence %.2f, estimated from net additions) and %s (persistence 0.95)",
                      nrow(wins), w25$r_change, pc(sim_window(PHI_W)), PHI_W, pc(sim_window(0.95))))
# How much of the 2025 rebound reaches net additions before 9 July 2029 on the 2 to 5 year window? Each outline year
# carries a quarter of the window's weight, so the 2025 rise over 2024 adds slope x rise / 4 a year from 2027-28.
rebound_yr <- coef(mw)[2] * (pipe$pipeline[pipe$year == 2025] - pipe$pipeline[pipe$year == 2024]) / (WB - WA + 1)
rebound_to_july <- rebound_yr * (2 + as.numeric(as.Date("2029-07-09") - as.Date("2029-03-31")) / 365)
log <- c(log, sprintf("W on the 2 to 5 year window the 2025 rise in outline units adds about %s a year from 2027-28 and about %s in total by 9 July 2029", n0(rebound_yr), n0(rebound_to_july)))
# How much each series swings.
log <- c(log, sprintf("V outline units fell %s from their 2014 peak to 2024; net additions fell %s from their 2019-20 peak to 2025-26; typical yearly change (sd of log changes): outline %.2f, net additions %.2f",
                      pc(1 - min(pipe$pipeline[pipe$year >= 2014]) / max(pipe$pipeline), 0), pc(1 - NET_LATEST / max(netadd$net), 0),
                      sd(diff(log(pipe$pipeline))), sd(diff(log(netadd$net[netadd$fy >= 2006])))))

# Peaks: the pipeline peaks in 2014 and net additions in 2019-20.
pk_p <- pipe %>% slice_max(pipeline, n = 1); pk_n <- netadd %>% slice_max(net, n = 1)
log <- c(log, sprintf("P outline units peak: %s in %d; low: %s in %d; 2025: %s",
                      n0(pk_p$pipeline), pk_p$year, n0(min(pipe$pipeline)), pipe$year[which.min(pipe$pipeline)], n0(pipe$pipeline[pipe$year == 2025])),
         sprintf("P net additions peak: %s in %s; 2024-25: %s; 2025-26 (final): %s; falls every year since 2021-22: %s",
                 n0(pk_n$net), fy_label(pk_n$fy), n0(netadd$net[netadd$fy == 2024]), n0(NET_LATEST),
                 all(diff(netadd$net[netadd$fy >= 2021]) < 0)),
         sprintf("P years between the two peaks: %d", pk_n$fy - pk_p$year),
         sprintf("P outline units 2024 -> 2025: %s -> %s (%+.1f%%)", n0(pipe$pipeline[pipe$year == 2024]), n0(pipe$pipeline[pipe$year == 2025]),
                 100 * (pipe$pipeline[pipe$year == 2025] / pipe$pipeline[pipe$year == 2024] - 1)))

# ---------------------------------------------------------------------------------------------
# 3. A simple model: net additions explained by outline units four years earlier
# ---------------------------------------------------------------------------------------------
K <- 4
fit_data <- function(k) pipe %>% mutate(fy = year + k) %>% inner_join(netadd, by = "fy")
d4 <- fit_data(K); m4 <- lm(net ~ pipeline, data = d4)
r2 <- summary(m4)$r.squared; se <- summary(m4)$sigma
log <- c(log, sprintf("M model (lag %d): net additions = %s + %.2f x outline units; R-squared %.2f; typical error (residual standard error) %s; n = %d (outline years %d-%d)",
                      K, n0(coef(m4)[1]), coef(m4)[2], r2, n0(se), nrow(d4), min(d4$year), max(d4$year)))

# Project forward: outline units in 2022 to 2025 give net additions for 2026-27 to 2029-30.
# The ranges are 80% prediction intervals, meaning that about four out of five years should land inside them.
new <- pipe %>% mutate(fy = year + K) %>% filter(fy > LATEST)
pr <- as_tibble(predict(m4, newdata = new, interval = "prediction", level = 0.8)) %>% rename(fit = fit, lo = lwr, hi = upr)
proj <- bind_cols(new, pr)
write_csv(proj %>% mutate(across(c(fit, lo, hi), round)), file.path(out_dir, "projection.csv"))
log <- c(log, sprintf("M projection %s: %s (80%% range %s to %s)", fy_label(proj$fy), n0(proj$fit), n0(proj$lo), n0(proj$hi)))

# Check 1: how well did the model do on the one year we can test? Fit to outline years up to 2019 only, then
# predict net additions for 2024-25 (outline units in 2020) and compare with what actually happened.
m_early <- lm(net ~ pipeline, data = d4 %>% filter(year <= 2019))
pred_2024 <- unname(predict(m_early, newdata = pipe %>% filter(year == 2020)))
actual_2024 <- netadd$net[netadd$fy == 2024]
log <- c(log, sprintf("M test on 2024-25: fitted on outline years to 2019 (n = %d) predicts %s; actual %s (miss %s)",
                      nrow(d4 %>% filter(year <= 2019)), n0(pred_2024), n0(actual_2024), n0(actual_2024 - pred_2024)),
         sprintf("M full-sample fit for 2024-25: %s (miss %s)", n0(fitted(m4)[d4$year == 2020]), n0(actual_2024 - fitted(m4)[d4$year == 2020])))

# Check 2: leave one year out, refit, and predict that year. The average miss shows how well the model
# predicts years it has not seen.
loo <- sapply(seq_len(nrow(d4)), function(i) d4$net[i] - predict(lm(net ~ pipeline, data = d4[-i, ]), newdata = d4[i, ]))
log <- c(log, sprintf("M leave-one-out average miss (root mean square): %s", n0(sqrt(mean(loo^2)))))

# Check 3: does the answer depend on the four-year lag? Repeat the projection with lags of three and five years.
alt <- bind_rows(lapply(c(3, 4, 5), function(k) {
  dk <- fit_data(k); mk <- lm(net ~ pipeline, data = dk)
  nk <- pipe %>% mutate(fy = year + k) %>% filter(fy >= 2025, fy <= 2029)
  tibble(lag = k, r = cor(dk$pipeline, dk$net), n = nrow(dk), fy = nk$fy, fit = predict(mk, newdata = nk))
}))
write_csv(alt %>% mutate(across(c(r, fit), ~ round(.x, 2))), file.path(out_dir, "projection_by_lag.csv"))
for (k in c(3, 4, 5)) {
  a <- alt %>% filter(lag == k, fy %in% 2026:2028)
  log <- c(log, sprintf("M lag %d: r = %.2f; projected %s", k, a$r[1], paste0(fy_label(a$fy), " ", n0(a$fit), collapse = ", ")))
}

# Check 4: refit using only 2010 onwards, which leaves out the 2008 to 2009 crash years.
d4b <- d4 %>% filter(year >= 2010); m4b <- lm(net ~ pipeline, data = d4b)
log <- c(log, sprintf("M fit from 2010 only: r = %.2f (n = %d); projected %s", cor(d4b$pipeline, d4b$net), nrow(d4b),
                      paste0(fy_label(proj$fy[1:3]), " ", n0(predict(m4b, newdata = new[1:3, ])), collapse = ", ")))

# Check 5: year-on-year changes instead of levels. This removes any trend the two series share.
dd <- d4 %>% arrange(year) %>% mutate(dp = c(NA, diff(pipeline)), dn = c(NA, diff(net)))
ct <- cor.test(dd$dp, dd$dn)
log <- c(log, sprintf("M correlation of year-on-year changes at lag %d: %.2f (n = %d; p = %.2f; 95%% interval %.2f to %.2f)", K, ct$estimate, sum(!is.na(dd$dp)), ct$p.value, ct$conf.int[1], ct$conf.int[2]),
         sprintf("M correlation of levels at lag %d: 95%% interval %.2f to %.2f", K, cor.test(d4$pipeline, d4$net)$conf.int[1], cor.test(d4$pipeline, d4$net)$conf.int[2]))

# Check 6: is one straight line right? Test for a break between outline years 2006-2009 and 2010 onwards. The
# break point is chosen after looking at the residuals, so this is a warning and not a proof. Years 2006-2009
# are paired with net additions for 2010-11 to 2013-14, in the years after the crash.
d4$post <- as.integer(d4$year >= 2010)
m_break <- lm(net ~ pipeline + post, data = d4)
rss_all <- sum(resid(m4)^2); rss_split <- sum(resid(lm(net ~ pipeline, d4 %>% filter(year < 2010)))^2) + sum(resid(m4b)^2)
chow_f <- ((rss_all - rss_split) / 2) / (rss_split / (nrow(d4) - 4))
log <- c(log, sprintf("B break check: with a shift for outline years from 2010 R-squared is %.2f (against %.2f); shift %s; Chow test F = %.1f, p = %s",
                      summary(m_break)$r.squared, r2, n0(coef(m_break)["post"]), chow_f, format.pval(pf(chow_f, 2, nrow(d4) - 4, lower.tail = FALSE), digits = 2)),
         sprintf("B fit from 2010 only: net additions = %s + %.2f x outline units; R-squared %.2f; residuals of the single line for outline years 2006-2009: %s",
                 n0(coef(m4b)[1]), coef(m4b)[2], summary(m4b)$r.squared, paste(n0(resid(m4)[d4$year < 2010]), collapse = ", ")))

# Check 7: how often does a correlation this high show up at some lag between two unrelated series that both
# drift slowly? Two independent AR(1) series of the same length as the data (outline 2006-2025; net additions 2000-01 to 2025-26),
# and the best correlation over lags 0 to 8 each time.
sim_null <- function(phi, B = 5000) {
  set.seed(1); yx <- pipe$year; yy <- netadd$fy; best_any <- 0; best_k4 <- 0
  for (i in seq_len(B)) {
    x <- as.numeric(arima.sim(list(ar = phi), length(yx))); y <- as.numeric(arima.sim(list(ar = phi), length(yy)))
    rs <- sapply(0:8, function(k) { ix <- match(yx + k, yy); ok <- !is.na(ix); cor(x[ok], y[ix[ok]]) })
    best_any <- best_any + (max(rs) >= best$r); best_k4 <- best_k4 + (rs[5] >= best$r) }
  c(any_lag = best_any / B, lag4 = best_k4 / B) }
# Persistence is set to the value estimated from net additions (an AR(1) fit), with 0.95 as a stricter check.
# This is the spurious correlation problem described by Granger and Newbold (1974).
PHI <- unname(ar(netadd$net, order.max = 1, aic = FALSE)$ar)
s_hat <- sim_null(PHI); s95 <- sim_null(0.95)
log <- c(log, sprintf("S null simulation (5,000 runs of two unrelated series): chance of a correlation of %.2f or more at some lag 0-8: %s (persistence %.2f, estimated from net additions) and %s (persistence 0.95); at lag 4 alone: %s and %s",
                      best$r, pc(s_hat["any_lag"]), PHI, pc(s95["any_lag"]), pc(s_hat["lag4"]), pc(s95["lag4"])),
         sprintf("S autocorrelation of the lag-%d model's residuals: %.2f (errors carry over from year to year, so the textbook prediction interval is too narrow)", K, cor(head(resid(m4), -1), tail(resid(m4), -1))))

# Check 8: a fair test in real time. For each target year 2019-20 to 2025-26 fit the model using only data that
# would have been known four years earlier and predict four years ahead. Compare with the simple rule that
# delivery stays at the last known level.
ro <- bind_rows(lapply(2019:LATEST, function(y) {
  tr <- d4 %>% filter(year <= y - 8); m <- lm(net ~ pipeline, tr)
  tibble(target = y, n_fit = nrow(tr), model = unname(predict(m, newdata = pipe %>% filter(year == y - 4))),
         naive = netadd$net[netadd$fy == y - 4], actual = netadd$net[netadd$fy == y]) }))
log <- c(log, sprintf("R real-time test for 2019-20 to %s (four years ahead): average miss model %s; average miss if delivery stayed at its last known level %s; model was below actual in %d of %d years", fy_label(LATEST),
                      n0(sqrt(mean((ro$actual - ro$model)^2))), n0(sqrt(mean((ro$actual - ro$naive)^2))), sum(ro$model < ro$actual), nrow(ro)),
         sprintf("R real-time detail: %s", paste0(fy_label(ro$target), " actual ", n0(ro$actual), " model ", n0(ro$model), " held ", n0(ro$naive), collapse = "; ")),
         sprintf("R full-sample fit for %s: %s against actual %s (%s below)", fy_label(LATEST), n0(fitted(m4)[d4$fy == LATEST]), n0(NET_LATEST), n0(NET_LATEST - fitted(m4)[d4$fy == LATEST])))
write_csv(ro %>% mutate(across(c(model, naive, actual), round)), file.path(out_dir, "real_time_test.csv"))


# ---------------------------------------------------------------------------------------------
# 3b. Do planning figures help predict delivery? Warwick outline units against Glenigan permissions
# ---------------------------------------------------------------------------------------------
# Units granted planning permission in England (detailed permission or reserved matters), Glenigan for MHCLG, calendar
# years. 2009-2021 come from Table 5 of MHCLG's Planning applications in England: October to December 2021 (one snapshot,
# 4 March 2022, rounded to the nearest 1,000); 2022-2025 from MHCLG Glenigan tables data file (September 2026, published 17 December 2026), Table 3 detailed permissions, Q4.
perm <- read_csv(file.path(data_dir, "permissions_england.csv"), show_col_types = FALSE) %>% select(year, x = units_granted)
inds <- list(`Warwick outline proposals` = pipe %>% select(year, x = pipeline), `Glenigan permissions` = perm)
permcor <- bind_rows(lapply(0:5, function(k) { d <- perm %>% mutate(fy = year + k) %>% inner_join(netadd, by = "fy") %>% arrange(fy)
  tibble(lag = k, n = nrow(d), r = cor(d$x, d$net), r_change = cor(diff(d$x), diff(d$net))) }))
log <- c(log, sprintf("G permissions lag correlations (lag: levels r, changes r, n): %s", paste0(permcor$lag, ": ", sprintf("%.2f", permcor$r), ", ", sprintf("%.2f", permcor$r_change), " (", permcor$n, ")", collapse = "; ")),
         sprintf("G permissions averaged %s a year in 2016-2021 against net additions of %s a year in 2016-17 to 2021-22",
                 n0(mean(perm$x[perm$year %in% 2016:2021])), n0(mean(netadd$net[netadd$fy %in% 2016:2021]))))
# For each horizon h (1 to 4 years) and each indicator: predict net additions in year y from the indicator h years
# earlier, with a straight line fitted only on pairs that were already known at the time (target year up to y - h).
# Compare with simply assuming net additions stay at the level of year y - h. Same target years for both indicators.
rt_test <- function(X, h, targets) bind_rows(lapply(targets, function(y) {
  d <- X %>% mutate(fy = year + h) %>% inner_join(netadd, by = "fy"); tr <- d %>% filter(fy <= y - h); xn <- X$x[X$year == y - h]
  if (nrow(tr) < 5 || length(xn) == 0) return(NULL)
  tibble(y = y, n_fit = nrow(tr), model = unname(predict(lm(net ~ x, tr), tibble(x = xn))), naive = netadd$net[netadd$fy == y - h], actual = netadd$net[netadd$fy == y]) }))
rmse <- function(e) sqrt(mean(e^2))
HR_TARGETS <- 2021:LATEST
hr <- bind_rows(lapply(1:4, function(h) bind_rows(lapply(names(inds), function(nm) {
  r <- rt_test(inds[[nm]], h, HR_TARGETS)
  tibble(h = h, indicator = nm, years = nrow(r), min_fit = min(r$n_fit), model = rmse(r$actual - r$model), naive = rmse(r$actual - r$naive), bias = mean(r$model - r$actual)) }))))
hr <- hr %>% mutate(ratio = model / naive)
write_csv(hr %>% mutate(across(c(model, naive, bias), round), ratio = round(ratio, 2)), file.path(out_dir, "forecast_test.csv"))
log <- c(log, sprintf("F forecast test, target years %s to %s: %s", fy_label(min(HR_TARGETS)), fy_label(max(HR_TARGETS)),
         paste0(hr$h, " yr ahead, ", hr$indicator, ": model miss ", n0(hr$model), ", simple rule miss ", n0(hr$naive), ", ratio ", sprintf("%.2f", hr$ratio), ", average bias ", n0(hr$bias), " (fit on at least ", hr$min_fit, " years)", collapse = "; ")))
hr_long <- bind_rows(lapply(1:4, function(h) { r <- rt_test(inds[[1]], h, 2019:LATEST); tibble(h = h, ratio = rmse(r$actual - r$model) / rmse(r$actual - r$naive)) }))
log <- c(log, sprintf("F outline only, target years 2019-20 to %s: ratios by horizon %s", fy_label(LATEST), paste0(hr_long$h, " yr ", sprintf("%.2f", hr_long$ratio), collapse = "; ")))

# ---------------------------------------------------------------------------------------------
# 4. What it adds up to by the end of this Parliament
# ---------------------------------------------------------------------------------------------
# Time left from the date the official count stops. The Parliament first met on 9 July 2024, so the target
# runs to mid-2029. Two end dates are used: the end of the financial year (31 March 2029) and 9 July 2029.
ends <- c(`31 March 2029` = as.Date("2029-03-31"), `9 July 2029` = as.Date("2029-07-09"))
years_left <- as.numeric(ends - DELIVERED_TO) / 365
log <- c(log, sprintf("T target %s; delivered to %s: %s (MHCLG, 17 December 2026); still to build: %s", n0(TARGET), format(DELIVERED_TO, "%d %B %Y"), n0(DELIVERED), n0(TARGET - DELIVERED)),
         sprintf("T rate needed per year to %s: %s; to %s: %s", names(ends)[1], n0((TARGET - DELIVERED) / years_left[1]), names(ends)[2], n0((TARGET - DELIVERED) / years_left[2])))
# Adds up a yearly rate over the days left, financial year by financial year.
sum_to <- function(rate_by_fy, end) {
  days <- function(fy) as.numeric(pmax(0, pmin(as.Date(paste0(fy + 1, "-03-31")), end) - pmax(as.Date(paste0(fy, "-04-01")) - 1, DELIVERED_TO)))
  sum(sapply(2026:2029, function(fy) rate_by_fy[as.character(fy)] * days(fy) / 365))
}
rate_fit <- setNames(proj$fit, proj$fy); rate_lo <- setNames(proj$lo, proj$fy); rate_hi <- setNames(proj$hi, proj$fy)
# Savills forecasts new-build completions. Net additions run higher because they also count conversions and
# changes of use, so completions are scaled up by the average ratio over 2022-23 to 2025-26.
ratios <- netadd$net[match(as.integer(names(sav_comp)), netadd$fy)] / sav_comp
conv <- mean(ratios)
rate_sav <- setNames(rep(SAVILLS_AVG * conv, 4), 2026:2029)
log <- c(log, sprintf("T net additions / Savills completions: %s; average %.3f; Savills average converted: %s a year", paste0(fy_label(as.integer(names(ratios))), " ", sprintf("%.3f", ratios), collapse = ", "), conv, n0(SAVILLS_AVG * conv)))
cum <- bind_rows(lapply(seq_along(ends), function(i) tibble(
  end = names(ends)[i],
  model_central = DELIVERED + sum_to(rate_fit, ends[i]), model_low = DELIVERED + sum_to(rate_lo, ends[i]), model_high = DELIVERED + sum_to(rate_hi, ends[i]),
  savills_converted = DELIVERED + sum_to(rate_sav, ends[i]))))
# Sensitivity: the same sum using the lag 3 and lag 5 fits and the fit from 2010 only.
rates_for <- function(mk, k) { nk <- pipe %>% mutate(fy = year + k) %>% filter(fy %in% 2026:2029); r <- setNames(predict(mk, newdata = nk), nk$fy)
  # With a three-year lag the outline units for 2026 are not yet known, so 2029-30 repeats the 2028-29 rate.
  for (y in as.character(2026:2029)) if (is.na(r[y]) || !(y %in% names(r))) r[y] <- r[as.character(as.integer(y) - 1)]
  r[order(names(r))] }
sens <- bind_rows(lapply(seq_along(ends), function(i) tibble(end = names(ends)[i],
  lag3 = DELIVERED + sum_to(rates_for(lm(net ~ pipeline, data = fit_data(3)), 3), ends[i]),
  lag5 = DELIVERED + sum_to(rates_for(lm(net ~ pipeline, data = fit_data(5)), 5), ends[i]),
  from_2010 = DELIVERED + sum_to(rates_for(m4b, 4), ends[i]))))
for (i in seq_len(nrow(sens))) log <- c(log, sprintf("T sensitivity, total by %s: lag 3 %s; lag 5 %s; fit from 2010 %s", sens$end[i], n0(sens$lag3[i]), n0(sens$lag5[i]), n0(sens$from_2010[i])))
write_csv(cum %>% mutate(across(where(is.numeric), round)), file.path(out_dir, "cumulative_to_2029.csv"))
for (i in seq_len(nrow(cum))) log <- c(log, sprintf("T total by %s: model %s (80%% range %s to %s); Savills converted %s; shortfall against %s: model %s, Savills %s",
  cum$end[i], n0(cum$model_central[i]), n0(cum$model_low[i]), n0(cum$model_high[i]), n0(cum$savills_converted[i]), n0(TARGET),
  n0(TARGET - cum$model_central[i]), n0(TARGET - cum$savills_converted[i])))

# Plain arithmetic with no regression: what if delivery simply stays at a recent level from 20 September 2026?
hold <- c(`Held at the 2025-26 level` = NET_LATEST, `Held at the 2024-25 level` = actual_2024, `Held at the 2022-23 level` = netadd$net[netadd$fy == 2022])
scen <- bind_rows(lapply(names(hold), function(nm) tibble(scenario = nm, rate = hold[[nm]],
  by_31_March_2029 = DELIVERED + sum_to(setNames(rep(hold[[nm]], 4), 2026:2029), ends[1]),
  by_9_July_2029 = DELIVERED + sum_to(setNames(rep(hold[[nm]], 4), 2026:2029), ends[2]))))
write_csv(scen %>% mutate(across(where(is.numeric), round)), file.path(out_dir, "scenarios_to_2029.csv"))
for (i in seq_len(nrow(scen))) log <- c(log, sprintf("H %s (%s a year): total by 31 March 2029 %s; by 9 July 2029 %s; shortfall by 9 July 2029 %s",
  scen$scenario[i], n0(scen$rate[i]), n0(scen$by_31_March_2029[i]), n0(scen$by_9_July_2029[i]), n0(TARGET - scen$by_9_July_2029[i])))
# How much of the 9 July total comes from the last 100 days of 2029-30, which rests on the 2025 rebound?
last_days <- as.numeric(ends[2] - as.Date("2029-03-31"))
log <- c(log, sprintf("H model total by 9 July 2029 includes %s from the %d days of 2029-30 (rate %s a year, from the 2025 outline units)",
                      n0(rate_fit["2029"] * last_days / 365), last_days, n0(rate_fit["2029"])),
         sprintf("H EPC estimate for 2025-26 was %s against a final %s (%+.1f%%); the same revision on the %s estimated for 1 April to 13 December 2026 would add about %s",
                 n0(EPC_2025_26), n0(NET_LATEST), 100 * (NET_LATEST / EPC_2025_26 - 1), n0(EPC_2026_PART), n0(EPC_2026_PART * (NET_LATEST / EPC_2025_26 - 1))))

# ---------------------------------------------------------------------------------------------
# 5. The counting problem: Housing Pipeline against the published series, 2022 to 2025
# ---------------------------------------------------------------------------------------------
cmp <- pipe %>% filter(!is.na(published)) %>% mutate(ratio = published / pipeline)
log <- c(log, sprintf("C published / Housing Pipeline by year: %s; average gap %s",
                      paste0(cmp$year, " ", sprintf("%.3f", cmp$ratio), collapse = ", "), pc(mean(cmp$ratio) - 1)),
         sprintf("C 2024 -> 2025 change: Housing Pipeline %+.1f%%; published %+.1f%%", 100 * (cmp$pipeline[4] / cmp$pipeline[3] - 1), 100 * (cmp$published[4] / cmp$published[3] - 1)))

# ---------------------------------------------------------------------------------------------
# 7. Charts
# ---------------------------------------------------------------------------------------------
SRC <- "Badii, Datta and Kulka (2026), CAGE, University of Warwick"
LIGHT <- "#bdbdbd"
need <- (TARGET - DELIVERED) / years_left   # yearly rate needed to each end date

# Chart 1: how far off are we? Net additions each year against the rate the target needs.
c1 <- netadd %>% filter(fy >= 2015)
p1 <- ggplot(c1, aes(fy, net)) +
  geom_col(width = 0.72, fill = NAVY) +
  geom_hline(yintercept = need[2], colour = GREY, linewidth = 1.2) +
  geom_hline(yintercept = 300000, colour = INK2, linewidth = 0.9, linetype = "dashed") +
  geom_text(aes(label = n0(net)), vjust = -0.5, size = 3.3, colour = INK, family = "Poppins") +
  annotate("text", x = 2014.6, y = 300000 + 5000, label = "300,000 a year: the average pace the target implied in July 2024", hjust = 0, vjust = 0, size = 3.8, colour = INK2, family = "Poppins") +
  annotate("text", x = 2014.6, y = need[2] + 9000, label = sprintf("%s a year: the pace now needed to 9 July 2029", n0(round(need[2], -3))), hjust = 0, size = 3.8, colour = NAVY, fontface = "bold", family = "Poppins") +
  scale_x_continuous(breaks = c1$fy, labels = fy_label(c1$fy)) +
  scale_y_continuous(labels = comma, limits = c(0, 460000), expand = c(0, 0)) +
  labs(title = "England now needs homes at almost twice its recent pace", subtitle = "Net additional dwellings, England, financial years, against the yearly pace the 1.5 million target needs",
       x = NULL, y = "Net additional dwellings", caption = sprintf("Source: MHCLG Live Table 118 (November 2026) and indicators of new supply (December 2026); author's calculations.\nPace now needed: the %s homes still to build spread from 13 December 2026 to 9 July 2029,\nwhen this Parliament must end at the latest.", n0(round(TARGET - DELIVERED, -2)))) +
  theme_rg + theme(axis.text.x = element_text(size = 10.5))
save(p1, "chart1_how_far_off.png")

# Chart 2: the same homes counted two ways, 2022 to 2025, with the size of the gap above each pair.
c2 <- cmp %>% select(year, `Warwick Housing Pipeline` = pipeline, `MHCLG published` = published) %>%
  pivot_longer(-year, names_to = "series", values_to = "units")
gap2 <- cmp %>% mutate(lab = sprintf("Published %s%% higher", round(100 * (ratio - 1))))
p2 <- ggplot(c2, aes(factor(year), units, fill = series)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72, colour = INK, linewidth = 0.3) +
  geom_text(aes(label = n0(units)), position = position_dodge(width = 0.8), vjust = -0.5, size = 3.8, colour = INK, family = "Poppins") +
  geom_text(data = gap2, aes(factor(year), pmax(pipeline, published) + 26000, label = lab), inherit.aes = FALSE, size = 4, fontface = "bold", colour = NAVY, family = "Poppins") +
  geom_text(aes(y = 12000, label = ifelse(series == "MHCLG published", "MHCLG\npublished", "Warwick\nHousing\nPipeline")), position = position_dodge(width = 0.8),
            vjust = 0, size = 3.3, colour = "white", fontface = "bold", family = "Poppins", lineheight = 0.9) +
  scale_fill_manual(values = c(`Warwick Housing Pipeline` = NAVY, `MHCLG published` = GREY)) +
  scale_y_continuous(labels = comma, limits = c(0, 270000), expand = c(0, 0)) +
  labs(title = "The published figures count many of the same homes more than once", subtitle = sprintf("Homes proposed through outline planning applications, England, 2022 to 2025.\nOn average the published figure was %s higher", pc(mean(cmp$ratio - 1))),
       x = NULL, y = "Homes proposed", caption = paste0("Source: ", SRC, ". Calendar years.\nWarwick Housing Pipeline: the new dataset, which links repeat applications for the same homes.\nMHCLG published: the government's series (from Glenigan), which removes repeats only within 12 months.")) + theme_rg
save(p2, "chart2_counting_homes.png")

# Chart 3: outline units and net additions over time. Net additions are plotted at the year their financial year starts.
c3 <- bind_rows(pipe %>% transmute(year, units = pipeline, series = "Outline units"), netadd %>% transmute(year = fy, units = net, series = "Net additions")) %>% filter(year >= 2006, year <= 2025)
lab3 <- c3 %>% group_by(series) %>% filter(year == max(year))
p3 <- ggplot(c3, aes(year, units, colour = series)) +
  geom_line(linewidth = 1.5) + geom_point(size = 2.2) +
  geom_text(data = lab3 %>% mutate(units = ifelse(series == "Net additions", units + 6000, units - 6000)), aes(label = ifelse(series == "Net additions", "Net additions\n(to 2025-26)", "Outline units\n(to 2025)")), hjust = 0, nudge_x = 0.5, size = 4.3, lineheight = 0.95, fontface = "bold", family = "Poppins") +
  annotate("text", x = pk_p$year, y = pk_p$pipeline + 12000, label = "Peak 2014", size = 3.8, colour = NAVY, family = "Poppins") +
  annotate("text", x = pk_n$fy, y = pk_n$net + 12000, label = "Peak 2019-20", size = 3.8, colour = INK2, family = "Poppins") +
  scale_colour_manual(values = c(`Outline units` = NAVY, `Net additions` = GREY)) +
  scale_x_continuous(breaks = seq(2006, 2024, 2), limits = c(2006, 2029.5)) + scale_y_continuous(labels = comma, limits = c(60000, 290000)) +
  labs(title = "Proposals peaked in 2014 and homes five years later", subtitle = "Outline units proposed (calendar years) and net additional dwellings (financial years), England",
       x = NULL, y = "Homes", caption = paste0("Source: ", SRC, "; MHCLG Live Table 118. Net additions are plotted at the year their financial year starts (2019 = 2019-20).")) + theme_rg
save(p3, "chart3_proposals_and_net_additions.png")

# Chart 4: correlation between outline units and net additions k years later.
c4 <- lagcor %>% select(lag, Levels = r, `Year-on-year changes` = r_change) %>% pivot_longer(-lag, names_to = "measure", values_to = "r")
p4 <- ggplot(c4, aes(lag, r, fill = measure)) +
  geom_hline(yintercept = 0, colour = INK, linewidth = 0.4) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72, colour = INK, linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.2f", r), y = ifelse(r >= 0, r + 0.03, r - 0.03), vjust = ifelse(r >= 0, 0, 1)), position = position_dodge(width = 0.8), size = 3.2, family = "Poppins") +
  annotate("text", x = -0.4, y = 0.9, label = "Levels", hjust = 0, size = 4.2, fontface = "bold", colour = NAVY, family = "Poppins") +
  annotate("text", x = 1.1, y = 0.9, label = "Year-on-year changes", hjust = 0, size = 4.2, fontface = "bold", colour = GREY, family = "Poppins") +
  scale_fill_manual(values = c(Levels = NAVY, `Year-on-year changes` = GREY)) +
  scale_x_continuous(breaks = 0:8) + scale_y_continuous(limits = c(-0.65, 1), breaks = seq(-0.6, 0.8, 0.2), labels = number_format(accuracy = 0.1)) +
  labs(title = "The levels line up best after three to four years but the yearly changes barely do", subtitle = "Correlation of outline units with net additions a given number of years later",
       x = "Lag (years)", y = "Correlation", caption = paste0("Source: ", SRC, "; MHCLG Live Table 118; author's calculations.\n1 = move perfectly together, 0 = no link. Lags chosen from the data, so treat as indicative.")) + theme_rg
save(p4, "chart4_lag_correlations.png")

# Chart 5: net additions against the average outline units proposed two to five years earlier, by delivery year.
c5w <- bind_rows(dw %>% transmute(fy, v = net, series = "Net additions"), dw %>% transmute(fy, v = w, series = "Average outline units\n2 to 5 years earlier"))
lab5w <- c5w %>% filter(fy == max(fy))
p5w <- ggplot(c5w, aes(fy, v, colour = series)) +
  geom_line(linewidth = 1.5) + geom_point(size = 2.2) +
  geom_text(data = lab5w, aes(label = series), hjust = 0, nudge_x = 0.3, size = 4, fontface = "bold", family = "Poppins", lineheight = 0.95) +
  scale_colour_manual(values = c(`Net additions` = NAVY, `Average outline units\n2 to 5 years earlier` = GREY)) +
  scale_x_continuous(breaks = seq(min(dw$fy), max(dw$fy), 2), labels = fy_label(seq(min(dw$fy), max(dw$fy), 2)), limits = c(min(dw$fy), max(dw$fy) + 4.5)) +
  scale_y_continuous(labels = comma, limits = c(60000, 270000)) +
  labs(title = "Homes have moved with the proposals of two to five years earlier", subtitle = "Net additional dwellings, England, against the average outline units proposed 2 to 5 years earlier",
       x = NULL, y = "Homes", caption = paste0("Source: ", SRC, "; MHCLG Live Table 118 (November 2026); author's calculations.\nThe 2 to 5 year window was chosen after trying others, so treat it as indicative.")) +
  theme_rg + theme(axis.text.x = element_text(size = 10.5))
save(p5w, "chart5_spread_out_lag.png")

# Chart 7: where delivery could go from here. The central path holds net additions at their latest level, which beat
# both planning measures in the real-time test. The fan shows how far delivery has moved over 1 to 4 years in the past:
# every k-year change since 2000-01 is applied to the latest level. Dark band: 10th to 90th percentile of those changes.
# Light band: the fastest rise and steepest fall ever seen over that many years. The planning line (outline units four
# years earlier, fitted from 2010) is shown for comparison.
grow <- bind_rows(lapply(1:4, function(k) { v <- netadd$net; r <- v[(k + 1):length(v)] / v[1:(length(v) - k)]
  tibble(k = k, n = length(r), p10 = unname(quantile(r, 0.1)), p90 = unname(quantile(r, 0.9)), lo = min(r), hi = max(r),
         hi_from = fy_label(netadd$fy[which.max(r)]), hi_to = fy_label(netadd$fy[which.max(r) + k])) }))
fan <- grow %>% mutate(fy = LATEST + k, central = NET_LATEST, p10 = NET_LATEST * p10, p90 = NET_LATEST * p90, lo = NET_LATEST * lo, hi = NET_LATEST * hi)
fan0 <- bind_rows(tibble(fy = LATEST, central = NET_LATEST, p10 = NET_LATEST, p90 = NET_LATEST, lo = NET_LATEST, hi = NET_LATEST), fan %>% select(fy, central, p10, p90, lo, hi))
path_tot <- function(v) DELIVERED + sum_to(setNames(v, 2026:2029), ends[2])
fan_tot <- c(central = path_tot(fan$central), p10 = path_tot(fan$p10), p90 = path_tot(fan$p90), lo = path_tot(fan$lo), hi = path_tot(fan$hi))
write_csv(fan %>% mutate(across(c(central, p10, p90, lo, hi), round)), file.path(out_dir, "fan_to_2029.csv"))
log <- c(log, sprintf("P fan, k-year changes in net additions since 2000-01 applied to %s: %s", n0(NET_LATEST),
         paste0(fy_label(fan$fy), ": 10th-90th ", n0(fan$p10), " to ", n0(fan$p90), ", lowest ", n0(fan$lo), ", highest ", n0(fan$hi), " (fastest rise ", grow$hi_from, " to ", grow$hi_to, ")", collapse = "; ")),
         sprintf("P totals by 9 July 2029: held at latest %s; 10th pct %s; 90th pct %s; steepest fall %s; fastest rise ever %s; shortfall at fastest rise %s; at 90th pct %s",
                 n0(fan_tot["central"]), n0(fan_tot["p10"]), n0(fan_tot["p90"]), n0(fan_tot["lo"]), n0(fan_tot["hi"]), n0(TARGET - fan_tot["hi"]), n0(TARGET - fan_tot["p90"])))
plan_b <- bind_rows(d4b %>% transmute(fy, v = fitted(m4b)), new %>% transmute(fy, v = predict(m4b, newdata = new))) %>% filter(fy <= LATEST + 4) %>% arrange(fy)
hist7 <- netadd %>% filter(fy >= 2010)
p7f <- ggplot() +
  geom_hline(yintercept = 300000, colour = INK2, linewidth = 0.9, linetype = "dashed") +
  geom_ribbon(data = fan0, aes(fy, ymin = lo, ymax = hi), fill = NAVY, alpha = 0.10) +
  geom_ribbon(data = fan0, aes(fy, ymin = p10, ymax = p90), fill = NAVY, alpha = 0.22) +
  geom_line(data = plan_b, aes(fy, v), colour = GREY, linewidth = 1.2) +
  geom_line(data = hist7, aes(fy, net), colour = NAVY, linewidth = 1.6) + geom_point(data = hist7, aes(fy, net), colour = NAVY, size = 2.2) +
  geom_line(data = fan0, aes(fy, central), colour = NAVY, linewidth = 1.3, linetype = "22") +
  annotate("text", x = 2010, y = 311000, label = "300,000 a year (the average the target implied)", hjust = 0, size = 3.9, colour = INK2, family = "Poppins") +
  annotate("text", x = 2016.5, y = 132000, label = "Actual net additions", size = 4.1, colour = NAVY, fontface = "bold", family = "Poppins") +
  annotate("text", x = LATEST + 4.25, y = NET_LATEST - 14000, label = "Held at 2025-26\nlevel", hjust = 0, size = 3.7, colour = NAVY, fontface = "bold", family = "Poppins", lineheight = 0.95) +
  annotate("text", x = LATEST + 4.25, y = tail(fan$hi, 1), label = "Fastest rise\never seen", hjust = 0, size = 3.7, colour = NAVY, family = "Poppins", lineheight = 0.95) +
  annotate("text", x = LATEST + 4.25, y = tail(fan$lo, 1), label = "Steepest fall\never seen", hjust = 0, size = 3.7, colour = NAVY, family = "Poppins", lineheight = 0.95) +
  annotate("text", x = LATEST + 4.25, y = tail(fan$p90, 1) - 12000, label = "Most past\nchanges", hjust = 0, size = 3.7, colour = NAVY, family = "Poppins", lineheight = 0.95) +
  annotate("text", x = LATEST + 4.25, y = tail(plan_b$v, 1) + 16000, label = "Planning\ndata line", hjust = 0, size = 3.7, colour = GREY, fontface = "bold", family = "Poppins", lineheight = 0.95) +
  scale_x_continuous(breaks = seq(2010, 2028, 3), labels = fy_label(seq(2010, 2028, 3)), limits = c(2010, LATEST + 6.6)) +
  scale_y_continuous(labels = comma, limits = c(60000, 360000)) +
  labs(title = "Even a record-breaking rise would not get England to 1.5 million", subtitle = "Net additional dwellings, England, with past changes applied to the 2025-26 level",
       x = NULL, y = "Net additional dwellings",
       caption = paste0("Source: MHCLG Live Table 118 (November 2026); ", SRC, "; author's calculations.\nDark band: middle 80% of changes over 1 to 4 years since 2000-01. Light band: the largest rise and fall.\nPlanning data line: net additions fitted to outline units four years earlier, outline years 2010 onwards.")) + theme_rg
save(p7f, "chart7_projection.png")

# Chart 6: do planning figures help predict delivery? Each indicator's average miss divided by the miss from simply
# assuming net additions stay at their last known level. Below 1 means the indicator did better than the simple rule.
c6 <- hr %>% mutate(hlab = factor(paste0(h, ifelse(h == 1, " year", " years"), " ahead"), levels = paste0(1:4, c(" year", " years", " years", " years"), " ahead")),
                    indicator = factor(indicator, levels = names(inds)))
p6 <- ggplot(c6, aes(hlab, ratio, fill = indicator)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_hline(yintercept = 1, colour = INK, linewidth = 1, linetype = "dashed") +
  geom_text(aes(label = sprintf("%.2f", ratio), y = ratio + 0.15), position = position_dodge(width = 0.78), size = 4, fontface = "bold", colour = INK, family = "Poppins") +
  annotate("text", x = 0.55, y = 5.6, label = "Warwick outline proposals", hjust = 0, size = 4.2, fontface = "bold", colour = NAVY, family = "Poppins") +
  annotate("text", x = 0.55, y = 5.15, label = "Glenigan planning permissions", hjust = 0, size = 4.2, fontface = "bold", colour = GREY, family = "Poppins") +
  scale_fill_manual(values = setNames(c(NAVY, GREY), names(inds)), guide = "none") +
  scale_y_continuous(limits = c(0, 5.9), breaks = 0:5, expand = expansion(mult = c(0, 0.02))) +
  labs(title = "No planning measure beats 'assume last year' more than a year ahead",
       subtitle = sprintf("Average miss predicting net additions in England, %s to %s, relative to\nassuming they stay at their last known level (dashed line; below 1 is better)", fy_label(min(HR_TARGETS)), fy_label(max(HR_TARGETS))),
       x = NULL, y = "Miss relative to simple rule", caption = paste0("Source: ", SRC, ";\nGlenigan for MHCLG (Planning applications in England, Oct to Dec 2021, and September 2026 data file);\nMHCLG Live Table 118 (November 2026); author's calculations. Each prediction uses only data known at the time.")) + theme_rg
save(p6, "chart6_forecast_test.png")

# Chart 8: homes by 9 July 2029 against the 1.5 million target.
e <- "9 July 2029"
tot <- c(`Held at 2025-26 level` = unname(fan_tot["central"]),
         `Fastest rise ever seen` = unname(fan_tot["hi"]),
         `Planning data line` = sens$from_2010[sens$end == e])
lev <- rev(names(tot))
c7 <- tibble(scenario = factor(names(tot), levels = lev), total = unname(tot)) %>%
  mutate(delivered = DELIVERED, to_come = total - DELIVERED) %>%
  pivot_longer(c(delivered, to_come), names_to = "part", values_to = "units") %>% mutate(part = factor(part, levels = c("to_come", "delivered")))
p7 <- ggplot(c7, aes(units, scenario, fill = part)) +
  geom_col(width = 0.6, colour = INK, linewidth = 0.3) +
  geom_vline(xintercept = TARGET, colour = INK, linewidth = 1, linetype = "dashed") +
  annotate("text", x = TARGET - 15000, y = length(tot) + 0.55, label = "Target: 1.5 million", hjust = 1, size = 4.2, fontface = "bold", colour = INK, family = "Poppins") +
  geom_text(data = tibble(scenario = factor(names(tot), levels = lev), total = unname(tot)),
            aes(total - 15000, scenario, label = sprintf("%.2f million", total / 1e6)), inherit.aes = FALSE, hjust = 1, size = 4.4, fontface = "bold", colour = NAVY, family = "Poppins") +
  annotate("text", x = DELIVERED / 2, y = length(tot), label = "Added to\n13 Dec 2026", size = 3.6, colour = "white", fontface = "bold", family = "Poppins", lineheight = 0.95) +
  annotate("text", x = DELIVERED + 40000, y = length(tot) - 1, label = "Still to come", hjust = 0, size = 3.6, colour = NAVY, fontface = "bold", family = "Poppins") +
  scale_fill_manual(values = c(delivered = NAVY, to_come = GREY)) +
  scale_x_continuous(labels = comma, limits = c(0, 1750000), breaks = seq(0, 1500000, 500000)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
  labs(title = "Even the fastest rise on record leaves England short", subtitle = "Net additional dwellings, 9 July 2024 to 9 July 2029",
       x = "Homes", y = NULL, caption = paste0("Source: MHCLG Live Table 118 (November 2026) and indicators of new supply (December 2026);\n", SRC, "; author's calculations. Illustrations and not forecasts.")) + theme_rg
save(p7, "chart8_target_gap.png")

writeLines(log, file.path(out_dir, "key_numbers.txt"))
cat(log, sep = "\n")
