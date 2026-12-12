# =====================================================================
# Absolute and relative inequalities in the diffusion of digital health
# services: testing the inverse equity hypothesis in European countries
#
# Replication script. Produces every number, table and figure in the
# manuscript and its supplementary files.
#
# Author : Hilal Gurbet Metin
# License: MIT (code). Eurostat data: CC BY 4.0, (c) European Union.
#
# How to run
#   1. Open digital-health-inequalities-europe.Rproj in RStudio.
#   2. In the console: renv::restore()
#   3. source("analysis.R")   (about 5-15 minutes, mostly the bootstrap)
#
# Data
#   If data/raw/isoc_ci_ac_i_extract.csv exists, the script uses it.
#   This is the extract used in the manuscript. Delete it to download
#   the current Eurostat table instead. Eurostat revises its data, so a
#   fresh download may give slightly different numbers.
#
# Output files (folder outputs/)
#   C0  raw extract and cleaned analysis data
#   C1  data audit, flagged observations, model coverage
#   C2  constant odds ratio reference                 (Supplementary)
#   C3  Lind-Mehlum U test and turning points          (Supplementary)
#   C4  robustness checks, wild cluster bootstrap      (Supplementary)
#   C5  six-age profile                                (Figure 2)
#   C6  leave-one-country-out prediction intervals     (Table 3, Table S9, Figure S1)
#   C7  full regression output, C8 session info
#   C9  absolute-gap models, marginal effects          (Tables 1 and 2)
#   Figure_1, Figure_2, Figure_S1 (.png and .tiff)
#
# Column names in the CSV files are in Turkish. A codebook is in README.md.
# =====================================================================

library(eurostat)
library(dplyr)
library(tidyr)
library(readr)
library(fixest)
library(ggplot2)
library(patchwork)

set.seed(20261209)
B <- as.integer(Sys.getenv("N_BOOT", "999"))   # bootstrap replications
OUT <- "outputs"
dir.create(OUT, showWarnings = FALSE)
RAW <- file.path("data", "raw", "isoc_ci_ac_i_extract.csv")
yaz <- function(x, ad) write_csv(x, file.path(OUT, ad))

# ---- C0. Raw data with fixed Eurostat codes ----------------------------
GOST <- c(bilgi = "I_IHIF", randevu = "I_IUMAPP", kayit = "I_IUAPR")
GRUP <- c("IND_TOTAL", "I0_2", "I5_8", "HHI_Q1", "HHI_Q4",
          "Y16_24", "Y25_34", "Y35_44", "Y45_54", "Y55_64", "Y65_74", "Y25_64")
if (file.exists(RAW)) {
  ac <- read_csv(RAW, show_col_types = FALSE, col_types = cols(flags = col_character()))
  message("Using the stored extract: ", RAW)
} else {
  ac <- get_eurostat("isoc_ci_ac_i", time_format = "num", keepFlags = TRUE, cache = FALSE)
  message("Downloaded isoc_ci_ac_i from Eurostat on ", Sys.Date())
}
if (!"flags" %in% names(ac)) ac$flags <- NA_character_
ham <- ac %>%
  filter(indic_is %in% GOST, unit == "PC_IND", ind_type %in% GRUP, !grepl("^EU|^EA", geo)) %>%
  mutate(gosterge = names(GOST)[match(indic_is, GOST)])
yaz(ham, "C0_ham_isoc_ci_ac_i.csv")
cat("Group codes not found in the data:", setdiff(GRUP, unique(ham$ind_type)), "\n")

tem <- ham %>% filter(!is.na(values)) %>%
  select(geo, yil = TIME_PERIOD, gosterge, ind_type, values) %>%
  pivot_wider(names_from = ind_type, values_from = values) %>% arrange(gosterge, geo, yil)
for (k in GRUP) if (!k %in% names(tem)) tem[[k]] <- NA_real_
yaz(tem, "C0_temiz_analiz_verisi.csv")

# ---- C1. Data audit ----------------------------------------------------
yil_s <- function(y) paste(sort(unique(y)), collapse = " ")
den <- ham %>% group_by(gosterge, kod = indic_is, ind_type) %>%
  summarise(ilk_yil = min(TIME_PERIOD[!is.na(values)]), son_yil = max(TIME_PERIOD[!is.na(values)]),
            yillar = yil_s(TIME_PERIOD[!is.na(values)]), ulke = n_distinct(geo[!is.na(values)]),
            gozlem = sum(!is.na(values)), eksik_hucre = sum(is.na(values)),
            bayrak_u_dusuk_guven = sum(grepl("u", flags)), bayrak_b_seri_kirilmasi = sum(grepl("b", flags)),
            bayrak_diger = sum(!is.na(flags) & flags != "" & !grepl("u|b", flags)),
            TR_yillar = yil_s(TIME_PERIOD[geo == "TR" & !is.na(values)]), .groups = "drop")
yaz(den, "C1_veri_denetimi.csv")
yaz(ham %>% filter(!is.na(flags), flags != "", ind_type %in% GRUP) %>%
      select(gosterge, geo, yil = TIME_PERIOD, ind_type, values, flags), "C1_bayrakli_gozlemler.csv")

# ---- Shared definitions -------------------------------------------------
# Pairs: (disadvantaged, advantaged)
CIFT <- list(egitim = c("I0_2", "I5_8"), gelir = c("HHI_Q1", "HHI_Q4"),
             yas = c("Y65_74", "Y16_24"), yas_25_64 = c("Y65_74", "Y25_64"))
# Log odds with shares bounded at a% and (100 - a)%
lo <- function(p, a = 0.5) { p <- pmin(pmax(p, a), 100 - a) / 100; log(p / (1 - p)) }
# Analysis data for one service and one pair: countries with at least 3 years
veri <- function(g, cf, a = 0.5) {
  tem %>% filter(gosterge == g) %>%
    transmute(geo, yil, S = IND_TOTAL, pl = .data[[cf[1]]], ph = .data[[cf[2]]]) %>%
    filter(!is.na(S), !is.na(pl), !is.na(ph)) %>%
    mutate(lor = lo(ph, a) - lo(pl, a), gap = ph - pl, m = (pl + ph) / 2,
           kirp = pl < a | pl > 100 - a | ph < a | ph > 100 - a) %>%
    group_by(geo) %>% filter(n() >= 3) %>% ungroup()
}
fm <- lor ~ S + I(S^2) | geo + yil   # relative model, two-way fixed effects
modeller <- list()

# Model coverage: which countries are left out and why
kap <- list()
for (g in names(GOST)) for (d in names(CIFT)[1:3]) {
  tum <- tem %>% filter(gosterge == g, !is.na(IND_TOTAL), !is.na(.data[[CIFT[[d]][1]]]), !is.na(.data[[CIFT[[d]][2]]]))
  dd <- veri(g, CIFT[[d]])
  kap[[paste(g, d)]] <- tibble(gosterge = g, boyut = d, yillar = yil_s(tum$yil),
    ulke_tum = n_distinct(tum$geo), ulke_model = n_distinct(dd$geo), gozlem_model = nrow(dd),
    disarida_kalan = paste(setdiff(unique(tum$geo), unique(dd$geo)), collapse = " "),
    model_kuruldu = n_distinct(dd$geo) >= 10,
    neden = ifelse(n_distinct(dd$geo) >= 10, "", "fewer than 10 countries with 3+ years"))
}
yaz(bind_rows(kap), "C1_model_kapsami.csv")

# ---- C2. Analytic reference: constant odds ratio -----------------------
# With a constant odds ratio th, ph = th*pl/(1-pl+th*pl). The absolute gap
# ph - pl peaks at pl = 1/(1+sqrt(th)), where (pl+ph)/2 = 50%. The peak sits
# where the simple mean of the two groups is 50%, not where national use is 50%.
ref_rows <- list(); nokta <- list(); thq <- list()
for (g in names(GOST)) for (d in names(CIFT)[1:3]) {
  dd <- veri(g, CIFT[[d]]); if (n_distinct(dd$geo) < 10) next
  dd <- dd %>% arrange(geo, yil) %>% group_by(geo) %>%
    mutate(th_ilk = exp(first(lor)), th_son = exp(last(lor))) %>% ungroup() %>%
    mutate(th_medyan = median(tapply(th_ilk, geo, first)))
  pref <- function(th) { o <- exp(lo(dd$pl)); 100 * th * o / (1 + th * o) - dd$pl }
  for (v in c("th_ilk", "th_son", "th_medyan")) {
    dd$gref <- pref(dd[[v]])
    mr <- feols(gref ~ S + I(S^2) | geo + yil, data = dd)
    mo <- feols(gap ~ S + I(S^2) | geo + yil, data = dd, cluster = ~geo)
    ref_rows[[paste(g, d, v)]] <- tibble(gosterge = g, boyut = d, referans_OR = v, n = nrow(dd),
      ulke = n_distinct(dd$geo), r_gozlenen_referans = cor(dd$gap, dd$gref), R2 = cor(dd$gap, dd$gref)^2,
      ort_mutlak_sapma = mean(abs(dd$gap - dd$gref)),
      referans_tepe_ulusal = -coef(mr)[1] / (2 * coef(mr)[2]),
      gozlenen_tepe_ulusal = -coef(mo)[1] / (2 * coef(mo)[2]))
  }
  # Observed peak on the two-group-mean scale (theoretical value: 50)
  mm <- feols(gap ~ m + I(m^2) | geo + yil, data = dd, cluster = ~geo)
  b <- coef(mm); V <- vcov(mm); tp <- -b[1] / (2 * b[2]); gr <- c(-1 / (2 * b[2]), b[1] / (2 * b[2]^2))
  se <- sqrt(drop(t(gr) %*% V %*% gr)); tq <- qt(0.975, n_distinct(dd$geo) - 1)
  ref_rows[[paste(g, d, "m")]] <- tibble(gosterge = g, boyut = d, referans_OR = "tepe_iki_grup_ort",
    n = nrow(dd), ulke = n_distinct(dd$geo), gozlenen_tepe_m = tp, tepe_m_alt = tp - tq * se, tepe_m_ust = tp + tq * se)
  nokta[[paste(g, d)]] <- dd %>% transmute(gosterge = g, boyut = d, geo, m, gap)
  th0 <- tapply(dd$th_ilk, dd$geo, first)
  thq[[paste(g, d)]] <- tibble(gosterge = g, boyut = d, q = c("Q1", "Medyan", "Q3"), th = quantile(th0, c(.25, .5, .75)))
}
yaz(bind_rows(ref_rows), "C2_analitik_referans.csv")
yaz(bind_rows(thq), "C2_baslangic_OR_ceyrekleri.csv")

# ---- C3 and C4. Main models, robustness, wild cluster bootstrap, U test --
webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))   # Webb weights
wcb_p <- function(dd, m) {   # restricted wild cluster bootstrap p for H0: b1 = b2 = 0
  W0 <- wald(m, keep = "S", print = FALSE)$stat
  r0 <- feols(lor ~ 1 | geo + yil, data = dd)
  if (nobs(r0) != nrow(dd)) return(NA_real_)
  f0 <- fitted(r0); e0 <- resid(r0); u <- unique(dd$geo); id <- match(dd$geo, u)
  Wb <- replicate(B, {
    dd$ys <- f0 + sample(webb, length(u), TRUE)[id] * e0
    wald(feols(ys ~ S + I(S^2) | geo + yil, data = dd, cluster = ~geo), keep = "S", print = FALSE)$stat })
  mean(Wb >= W0)
}
utest <- function(m, dd) {   # Lind-Mehlum test and delta-method turning point
  b <- coef(m); V <- vcov(m); df <- n_distinct(dd$geo) - 1; s0 <- min(dd$S); s1 <- max(dd$S)
  eg <- function(s) { g <- c(1, 2 * s); c(sum(g * b), sqrt(drop(t(g) %*% V %*% g))) }
  a <- eg(s0); z <- eg(s1); tLM <- min(-a[1] / a[2], z[1] / z[2])
  tp <- -b[1] / (2 * b[2]); gr <- c(-1 / (2 * b[2]), b[1] / (2 * b[2]^2)); se <- sqrt(drop(t(gr) %*% V %*% gr))
  tibble(S_min = s0, S_max = s1, egim_Smin = a[1], t_Smin = a[1] / a[2], egim_Smax = z[1], t_Smax = z[1] / z[2],
         LM_t = tLM, LM_p = pt(tLM, df, lower.tail = FALSE),
         donum = tp, donum_alt_delta = tp - qt(.975, df) * se, donum_ust_delta = tp + qt(.975, df) * se)
}
boot_tp <- function(dd) {   # cluster bootstrap of the turning point
  sp <- split(dd, dd$geo); u <- names(sp)
  tps <- replicate(B, {
    s <- sample(u, length(u), TRUE)
    db <- bind_rows(Map(function(x, i) mutate(x, geo = paste0(geo, "_", i)), sp[s], seq_along(s)))
    mb <- tryCatch(feols(fm, data = db), error = function(e) NULL)
    if (is.null(mb)) NA_real_ else { b <- coef(mb); if (b[2] <= 0) NA_real_ else -b[1] / (2 * b[2]) } })
  tibble(boot_U_payi = mean(!is.na(tps)), donum_alt_boot = quantile(tps, .025, na.rm = TRUE),
         donum_ust_boot = quantile(tps, .975, na.rm = TRUE))
}
sag <- list(); ut <- list()
for (g in names(GOST)) for (d in names(CIFT)[1:3]) {
  dd0 <- veri(g, CIFT[[d]]); if (n_distinct(dd0$geo) < 10) next
  vars <- list(temel = dd0, TR_haric = filter(dd0, geo != "TR"),
               kirp_0.1 = veri(g, CIFT[[d]], 0.1), kirp_1 = veri(g, CIFT[[d]], 1),
               kirpilan_cikarildi = filter(dd0, !kirp))
  for (v in names(vars)) {
    dd <- vars[[v]]; if (n_distinct(dd$geo) < 10) next
    m <- feols(fm, data = dd, cluster = ~geo); b <- coef(m); w <- wald(m, keep = "S", print = FALSE)
    modeller[[paste(g, d, v)]] <- m
    me <- sapply(c(25, 50, 75), function(s) { gv <- c(1, 2 * s); 10 * sum(gv * b) })
    sag[[paste(g, d, v)]] <- tibble(gosterge = g, boyut = d, varyant = v, n = nobs(m), ulke = n_distinct(dd$geo),
      kirpilan_gozlem = sum(dd$kirp), b1 = b[1], b2 = b[2], wald_p = w$p,
      wcb_p = if (v %in% c("temel", "TR_haric")) wcb_p(dd, m) else NA_real_,
      etki10_S25 = me[1], etki10_S50 = me[2], etki10_S75 = me[3])
    if (v == "temel" && w$p < 0.05 && b[2] > 0) ut[[paste(g, d)]] <- bind_cols(tibble(gosterge = g, boyut = d), utest(m, dd), boot_tp(dd))
  }
}
yaz(bind_rows(sag), "C4_saglamlik_tum_modeller.csv")
yaz(bind_rows(ut), "C3_U_testi_donum_noktasi.csv")

# ---- C5. Türkiye: six age groups, latest year ---------------------------
YAS6 <- c("Y16_24", "Y25_34", "Y35_44", "Y45_54", "Y55_64", "Y65_74")
prof <- tem %>% group_by(gosterge) %>% filter(yil == max(yil)) %>% ungroup() %>%
  select(gosterge, yil, geo, all_of(YAS6)) %>% pivot_longer(all_of(YAS6), names_to = "yas", values_to = "kullanim") %>%
  filter(!is.na(kullanim)) %>% group_by(gosterge, yil, yas) %>%
  summarise(TR = kullanim[geo == "TR"][1], diger_medyan = median(kullanim[geo != "TR"]),
            diger_Q1 = quantile(kullanim[geo != "TR"], .25), diger_Q3 = quantile(kullanim[geo != "TR"], .75),
            ulke = n_distinct(geo), .groups = "drop")
yaz(prof, "C5_alti_yas_profili.csv")

# ---- C6. Leave-one-country-out prediction intervals ---------------------
# Pooled: all years of the other countries, with year effects.
# Cross-section: latest year only.
loo_pi <- function(g, d) {
  cf <- CIFT[[d]]
  dg <- tem %>% filter(gosterge == g) %>% transmute(geo, yil, S = IND_TOTAL, gap = .data[[cf[2]]] - .data[[cf[1]]]) %>%
    filter(!is.na(S), !is.na(gap))
  if (nrow(dg) == 0) return(NULL)
  son <- max(dg$yil); h <- filter(dg, yil == son)
  bind_rows(lapply(h$geo, function(u) {
    y <- filter(h, geo == u)
    p1 <- predict(lm(gap ~ S + I(S^2) + factor(yil), data = filter(dg, geo != u)), y, interval = "prediction")
    p2 <- predict(lm(gap ~ S + I(S^2), data = filter(h, geo != u)), y, interval = "prediction")
    tibble(gosterge = g, tanim = d, yil = son, geo = u, S = y$S, gozlenen = y$gap,
           havuz_beklenen = p1[1], havuz_alt = p1[2], havuz_ust = p1[3],
           kesit_beklenen = p2[1], kesit_alt = p2[2], kesit_ust = p2[3])
  }))
}
yon <- function(x, a, u) ifelse(x > u, "UST", ifelse(x < a, "ALT", ""))
loo <- bind_rows(lapply(names(GOST), function(g) bind_rows(loo_pi(g, "yas"), loo_pi(g, "yas_25_64")))) %>%
  mutate(havuz_disi = yon(gozlenen, havuz_alt, havuz_ust), kesit_disi = yon(gozlenen, kesit_alt, kesit_ust),
         artik_havuz = gozlenen - havuz_beklenen, artik_kesit = gozlenen - kesit_beklenen) %>%
  group_by(gosterge, tanim) %>%
  mutate(ulke_sayisi = n(), sira_gozlenen = rank(-gozlenen), sira_artik_havuz = rank(-artik_havuz),
         sira_artik_kesit = rank(-artik_kesit)) %>% ungroup()
yaz(loo, "C6_LOO_ongoru_tum_ulkeler.csv")
yaz(filter(loo, havuz_disi != "" | kesit_disi != "" | geo == "TR"), "C6_aralik_disi_ve_TR.csv")

# ---- C9. Tables 1 and 2: absolute models, Lind-Mehlum, marginal effects --
t2 <- list(); t3 <- list()
for (g in names(GOST)) for (d in names(CIFT)[1:3]) {
  dd <- veri(g, CIFT[[d]]); if (n_distinct(dd$geo) < 10) next
  df <- n_distinct(dd$geo) - 1; tq <- qt(.975, df); s0 <- min(dd$S); s1 <- max(dd$S)
  ma <- feols(gap ~ S + I(S^2) | geo + yil, data = dd, cluster = ~geo); b <- coef(ma); V <- vcov(ma)
  eg <- function(s) { gv <- c(1, 2 * s); c(sum(gv * b), sqrt(drop(t(gv) %*% V %*% gv))) }
  a <- eg(s0); z <- eg(s1); tp <- -b[1] / (2 * b[2]); gr <- c(-1 / (2 * b[2]), b[1] / (2 * b[2]^2)); se <- sqrt(drop(t(gr) %*% V %*% gr))
  t2[[paste(g, d)]] <- tibble(gosterge = g, boyut = d, n = nobs(ma), ulke = n_distinct(dd$geo),
    p_b1 = pvalue(ma)[1], p_b2 = pvalue(ma)[2], tepe = tp, tepe_alt = tp - tq * se, tepe_ust = tp + tq * se,
    egim_min = a[1], t_min = a[1] / a[2], egim_max = z[1], t_max = z[1] / z[2],
    LM_p = pt(min(a[1] / a[2], -z[1] / z[2]), df, lower.tail = FALSE))
  mr <- feols(fm, data = dd, cluster = ~geo); b <- coef(mr); V <- vcov(mr)
  for (s in c(25, 50, 75)) if (s >= s0 && s <= s1) {
    gv <- c(1, 2 * s); e <- 10 * sum(gv * b); se <- 10 * sqrt(drop(t(gv) %*% V %*% gv))
    t3[[paste(g, d, s)]] <- tibble(gosterge = g, boyut = d, kullanim = s, etki10 = e, alt = e - tq * se, ust = e + tq * se)
  }
}
yaz(bind_rows(t2), "C9_tablo2_mutlak.csv"); yaz(bind_rows(t3), "C9_tablo3_marjinal.csv")
# In a quadratic model the derivative effect of 10 points equals the
# symmetric finite difference between S-5 and S+5.

# ---- Figures --------------------------------------------------------------
SV  <- c(bilgi = "Health information", randevu = "Appointments", kayit = "Health records")
RED <- "#C0392B"; GREY <- "#9A9A9A"
th_ <- theme_classic(base_size = 9) +
  theme(plot.title = element_text(size = 9), legend.position = "bottom",
        legend.text = element_text(size = 7), legend.title = element_text(size = 7),
        plot.tag = element_text(face = "bold"))
save_fig <- function(p, name, w, h) {
  ggsave(file.path(OUT, paste0(name, ".png")), p, width = w, height = h, dpi = 400)
  ggsave(file.path(OUT, paste0(name, ".tiff")), p, width = w, height = h, dpi = 400, compression = "lzw")
}

# Figure 1. Education: absolute gap against the mean use of the two groups,
# with curves for a constant odds ratio (top), and log odds ratio against
# national use (bottom). Türkiye in red, in time order.
pl <- seq(0.002, 0.998, length.out = 400)
qlab <- c(Q1 = "25th percentile", Medyan = "Median", Q3 = "75th percentile")
f1_top <- list(); f1_bot <- list()
for (g in names(SV)) {
  x <- veri(g, CIFT$egitim); tr <- x %>% filter(geo == "TR") %>% arrange(yil)
  cv <- bind_rows(thq) %>% filter(gosterge == g, boyut == "egitim") %>%
    tidyr::crossing(pl = pl) %>%
    mutate(ph = th * pl / (1 - pl + th * pl), m = 100 * (pl + ph) / 2, gap = 100 * (ph - pl),
           q = factor(qlab[q], levels = qlab))
  f1_top[[g]] <- ggplot() +
    geom_point(data = x, aes(m, gap), colour = GREY, alpha = 0.5, size = 0.6) +
    geom_line(data = cv, aes(m, gap, linetype = q), linewidth = 0.4) +
    geom_vline(xintercept = 50, linetype = "dotted", linewidth = 0.3) +
    geom_path(data = tr, aes(m, gap, colour = "Türkiye"), linewidth = 0.4) +
    geom_point(data = tr, aes(m, gap, colour = "Türkiye"), size = 0.9) +
    scale_linetype_manual(values = c("dotted", "solid", "dashed"), name = "Constant odds ratio") +
    scale_colour_manual(values = c("Türkiye" = RED), name = NULL) +
    coord_cartesian(xlim = c(0, 100)) +
    labs(title = SV[[g]], x = "Mean use of the two groups (%)", y = if (g == "bilgi") "Absolute gap (pp)" else NULL) + th_
  f1_bot[[g]] <- ggplot(x, aes(S, lor)) +
    geom_hline(yintercept = 0, linewidth = 0.3) +
    geom_point(colour = GREY, alpha = 0.5, size = 0.6) +
    geom_path(data = tr, colour = RED, linewidth = 0.4) + geom_point(data = tr, colour = RED, size = 0.9) +
    coord_cartesian(xlim = c(0, 100)) +
    labs(x = "National use (%)", y = if (g == "bilgi") "Log odds ratio" else NULL) + th_
}
fig1 <- wrap_plots(c(f1_top, f1_bot), ncol = 3) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "a") & theme(legend.position = "bottom")
save_fig(fig1, "Figure_1", 7.2, 5.4)

# Figure 2. Six age groups, latest year: Türkiye against the median and
# interquartile range of the other countries.
f2 <- list()
for (g in names(SV)) {
  p <- prof %>% filter(gosterge == g) %>% mutate(yas = factor(yas, levels = YAS6))
  f2[[g]] <- ggplot(p, aes(yas, group = 1)) +
    geom_ribbon(aes(ymin = diger_Q1, ymax = diger_Q3), fill = "grey87") +
    geom_line(aes(y = diger_medyan, colour = "Other countries, median (IQR)")) +
    geom_point(aes(y = diger_medyan, colour = "Other countries, median (IQR)"), size = 1) +
    geom_line(aes(y = TR, colour = "Türkiye")) + geom_point(aes(y = TR, colour = "Türkiye"), size = 1) +
    scale_colour_manual(values = c("Other countries, median (IQR)" = "grey35", "Türkiye" = RED), name = NULL) +
    scale_x_discrete(labels = c("16-24", "25-34", "35-44", "45-54", "55-64", "65-74")) +
    coord_cartesian(ylim = c(0, 85)) +
    labs(title = paste0(SV[[g]], " (", p$yil[1], ")"), x = "Age group",
         y = if (g == "bilgi") "Use (% of individuals)" else NULL) +
    th_ + theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
fig2 <- wrap_plots(f2, ncol = 3) + plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a") & theme(legend.position = "bottom")
save_fig(fig2, "Figure_2", 7.2, 3.0)

# Figure S1. Age gap (16-24 minus 65-74), latest year: observed minus expected
# gap from the pooled leave-one-country-out model, with the 95% prediction
# interval centred on zero. Countries outside their interval are labelled.
fs <- list()
for (g in names(SV)) {
  z <- loo %>% filter(gosterge == g, tanim == "yas") %>% arrange(artik_havuz) %>%
    mutate(y = row_number(), out = havuz_disi %in% c("UST", "ALT"),
           grp = ifelse(geo == "TR", "TR", ifelse(out, "out", "in")))
  fs[[g]] <- ggplot(z, aes(y = y)) +
    geom_segment(aes(x = havuz_alt - havuz_beklenen, xend = havuz_ust - havuz_beklenen, yend = y),
                 colour = "grey83", linewidth = 1) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_point(aes(x = artik_havuz, colour = grp), size = 1) +
    geom_text(data = filter(z, out), aes(x = artik_havuz + ifelse(artik_havuz > 0, 2, -2), label = geo,
              hjust = ifelse(artik_havuz > 0, 0, 1), colour = grp), size = 2.4) +
    scale_colour_manual(values = c(TR = RED, out = "black", `in` = "grey50"), guide = "none") +
    coord_cartesian(xlim = c(-48, 52)) +
    labs(title = paste0(SV[[g]], " (", z$yil[1], ")"), x = "Observed minus expected (pp)", y = NULL) +
    th_ + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank())
}
figS1 <- wrap_plots(fs, ncol = 3) + plot_annotation(tag_levels = "a")
save_fig(figS1, "Figure_S1", 7.2, 4.6)

# ---- C7, C8. Full regression output and session info -------------------
sink(file.path(OUT, "C7_regresyon_ciktilari.txt"))
for (nm in names(modeller)) { cat("\n==========", nm, "==========\n"); print(summary(modeller[[nm]])) }
sink()
sink(file.path(OUT, "C8_oturum.txt"))
cat("Run date:", format(Sys.time()), "\nBootstrap replications B =", B,
    "\nData source:", if (file.exists(RAW)) RAW else "Eurostat download", "\n\n")
print(sessionInfo())
sink()

cat("\nDone. All results are in", OUT, "\n")
