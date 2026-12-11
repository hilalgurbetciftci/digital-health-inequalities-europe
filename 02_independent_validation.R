# =====================================================================
# MAKALE 3 - C: BAGIMSIZ DENETIM PAKETI (bastan sona, tek dosya)
# Ham veriyi Eurostat'tan sabit kodlarla ceker, temiz veriyi uretir,
# ChatGPT degerlendirmesindeki 1, 4, 5, 6, 7, 8. maddelerin analizlerini yapar.
#
# ADIMLAR:
#   a) RStudio konsolu: setwd(dirname(file.choose()))  -> iconsad26 klasorunde bir dosya sec
#   b) Bu dosyayi ac, "Source" dugmesine bas (bootstrap nedeniyle 5-15 dk surebilir)
#   c) cikti/C klasorundeki TUM dosyalari gonder
# =====================================================================
pk <- c("eurostat", "dplyr", "tidyr", "readr", "fixest", "ggplot2")
eksik <- pk[!sapply(pk, requireNamespace, quietly = TRUE)]
if (length(eksik)) install.packages(eksik)
invisible(lapply(pk, library, character.only = TRUE))
set.seed(20261209)
B <- 999
OUT <- "cikti/C"; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
yaz <- function(x, ad) write_csv(x, file.path(OUT, ad))

# ---- C0. Ham veri: sabit kodlar, metin eslestirmesi yok ----------------
GOST <- c(bilgi = "I_IHIF", randevu = "I_IUMAPP", kayit = "I_IUAPR")
GRUP <- c("IND_TOTAL", "I0_2", "I5_8", "HHI_Q1", "HHI_Q4",
          "Y16_24", "Y25_34", "Y35_44", "Y45_54", "Y55_64", "Y65_74", "Y25_64")
ac <- get_eurostat("isoc_ci_ac_i", time_format = "num", keepFlags = TRUE, cache = FALSE)
if (!"flags" %in% names(ac)) ac$flags <- NA_character_
ham <- ac %>%
  filter(indic_is %in% GOST, unit == "PC_IND", ind_type %in% GRUP, !grepl("^EU|^EA", geo)) %>%
  mutate(gosterge = names(GOST)[match(indic_is, GOST)])
yaz(ham, "C0_ham_isoc_ci_ac_i.csv")
cat("Veri setinde bulunmayan grup kodlari:", setdiff(GRUP, unique(ham$ind_type)), "\n")

tem <- ham %>% filter(!is.na(values)) %>%
  select(geo, yil = TIME_PERIOD, gosterge, ind_type, values) %>%
  pivot_wider(names_from = ind_type, values_from = values) %>% arrange(gosterge, geo, yil)
for (k in GRUP) if (!k %in% names(tem)) tem[[k]] <- NA_real_
yaz(tem, "C0_temiz_analiz_verisi.csv")

# Eski analiz verisiyle karsilastirma (Eurostat revizyonu var mi?)
if (file.exists("cikti/03_esitsizlik_olculeri.csv")) {
  es <- read_csv("cikti/03_esitsizlik_olculeri.csv", show_col_types = FALSE)
  k <- inner_join(es, tem, by = c("geo", "yil", "gosterge"))
  fk <- with(k, abs(c(toplam - IND_TOTAL, egitim_dusuk - I0_2, egitim_yuksek - I5_8,
                      yas_16_24 - Y16_24, yas_65_74 - Y65_74, gelir_q1 - HHI_Q1, gelir_q4 - HHI_Q4)))
  yaz(tibble(eski_satir = nrow(es), eslesen = nrow(k), max_fark = max(fk, na.rm = TRUE),
             fark_gt_0.01 = sum(fk > 0.01, na.rm = TRUE)), "C0_eski_veriyle_karsilastirma.csv")
}

# ---- C1. Veri denetim tablosu -----------------------------------------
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

# ---- Ortak tanimlar -----------------------------------------------------
CIFT <- list(egitim = c("I0_2", "I5_8"), gelir = c("HHI_Q1", "HHI_Q4"),
             yas = c("Y65_74", "Y16_24"), yas_25_64 = c("Y65_74", "Y25_64"))  # (dezavantajli, avantajli)
lo <- function(p, a = 0.5) { p <- pmin(pmax(p, a), 100 - a) / 100; log(p / (1 - p)) }
veri <- function(g, cf, a = 0.5) {
  tem %>% filter(gosterge == g) %>%
    transmute(geo, yil, S = IND_TOTAL, pl = .data[[cf[1]]], ph = .data[[cf[2]]]) %>%
    filter(!is.na(S), !is.na(pl), !is.na(ph)) %>%
    mutate(lor = lo(ph, a) - lo(pl, a), gap = ph - pl, m = (pl + ph) / 2,
           kirp = pl < a | pl > 100 - a | ph < a | ph > 100 - a) %>%
    group_by(geo) %>% filter(n() >= 3) %>% ungroup()
}
fm <- lor ~ S + I(S^2) | geo + yil
modeller <- list()

# Model kapsami: hangi ulkeler disarida kaldi, neden
kap <- list()
for (g in names(GOST)) for (d in names(CIFT)[1:3]) {
  tum <- tem %>% filter(gosterge == g, !is.na(IND_TOTAL), !is.na(.data[[CIFT[[d]][1]]]), !is.na(.data[[CIFT[[d]][2]]]))
  dd <- veri(g, CIFT[[d]])
  kap[[paste(g, d)]] <- tibble(gosterge = g, boyut = d, yillar = yil_s(tum$yil),
                               ulke_tum = n_distinct(tum$geo), ulke_model = n_distinct(dd$geo), gozlem_model = nrow(dd),
                               disarida_kalan = paste(setdiff(unique(tum$geo), unique(dd$geo)), collapse = " "),
                               model_kuruldu = n_distinct(dd$geo) >= 10,
                               neden = ifelse(n_distinct(dd$geo) >= 10, "", "3+ gozlemli ulke sayisi 10'dan az"))
}
yaz(bind_rows(kap), "C1_model_kapsami.csv")

# ---- C2. Analitik referans: sabit odds orani --------------------------
# Matematik: OR sabit = th ise ph = th*pl/(1-pl+th*pl). Mutlak fark ph-pl en buyuk degerine
# pl = 1/(1+sqrt(th)) noktasinda ulasir; orada ph = sqrt(th)/(1+sqrt(th)), yani (pl+ph)/2 = %50.
# Tepe, ULUSAL kullanim %50 iken degil, IKI UC GRUBUN basit ortalamasi %50 iken olusur.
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
  # Gozlenen tepe, iki grup ortalamasi (m) olceginde: kuramsal deger 50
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
egri <- bind_rows(thq) %>% tidyr::crossing(pl = seq(0.002, 0.998, length.out = 400)) %>%
  mutate(ph = th * pl / (1 - pl + th * pl), m = 100 * (pl + ph) / 2, gap = 100 * (ph - pl))
lab <- c(bilgi = "Health information", randevu = "Appointments", kayit = "Health records",
         egitim = "Education", gelir = "Income", yas = "Age (16-24 vs 65-74)")
p2 <- ggplot() +
  geom_point(data = bind_rows(nokta), aes(m, gap), colour = "grey55", size = 0.7, alpha = 0.6) +
  geom_point(data = bind_rows(nokta) %>% filter(geo == "TR"), aes(m, gap), colour = "#C0392B", size = 1.3) +
  geom_line(data = egri, aes(m, gap, linetype = q), linewidth = 0.5) +
  geom_vline(xintercept = 50, linetype = "dotted") +
  facet_grid(boyut ~ gosterge, labeller = as_labeller(lab)) +
  labs(x = "Mean use of the two extreme groups (%)", y = "Absolute gap (percentage points)",
       linetype = "Constant odds ratio\n(baseline quartile)") +
  theme_bw(base_size = 9) + theme(legend.position = "bottom")
ggsave(file.path(OUT, "C2_fig_analitik_referans.png"), p2, width = 7.2, height = 6.5, dpi = 300)

# ---- C3 ve C4. Ana modeller, saglamlik, wild cluster bootstrap, U testi --
webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
wcb_p <- function(dd, m) {
  W0 <- wald(m, keep = "S", print = FALSE)$stat
  r0 <- feols(lor ~ 1 | geo + yil, data = dd)
  if (nobs(r0) != nrow(dd)) return(NA_real_)
  f0 <- fitted(r0); e0 <- resid(r0); u <- unique(dd$geo); id <- match(dd$geo, u)
  Wb <- replicate(B, {
    dd$ys <- f0 + sample(webb, length(u), TRUE)[id] * e0
    wald(feols(ys ~ S + I(S^2) | geo + yil, data = dd, cluster = ~geo), keep = "S", print = FALSE)$stat })
  mean(Wb >= W0)
}
utest <- function(m, dd) {
  b <- coef(m); V <- vcov(m); df <- n_distinct(dd$geo) - 1; s0 <- min(dd$S); s1 <- max(dd$S)
  eg <- function(s) { g <- c(1, 2 * s); c(sum(g * b), sqrt(drop(t(g) %*% V %*% g))) }
  a <- eg(s0); z <- eg(s1); tLM <- min(-a[1] / a[2], z[1] / z[2])
  tp <- -b[1] / (2 * b[2]); gr <- c(-1 / (2 * b[2]), b[1] / (2 * b[2]^2)); se <- sqrt(drop(t(gr) %*% V %*% gr))
  tibble(S_min = s0, S_max = s1, egim_Smin = a[1], t_Smin = a[1] / a[2], egim_Smax = z[1], t_Smax = z[1] / z[2],
         LM_t = tLM, LM_p = pt(tLM, df, lower.tail = FALSE),
         donum = tp, donum_alt_delta = tp - qt(.975, df) * se, donum_ust_delta = tp + qt(.975, df) * se)
}
boot_tp <- function(dd) {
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
    df <- n_distinct(dd$geo) - 1; V <- vcov(m)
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

# ---- C5. Turkiye: alti yas grubu ve alternatif yas tanimi --------------
YAS6 <- c("Y16_24", "Y25_34", "Y35_44", "Y45_54", "Y55_64", "Y65_74")
prof <- tem %>% group_by(gosterge) %>% filter(yil == max(yil)) %>% ungroup() %>%
  select(gosterge, yil, geo, all_of(YAS6)) %>% pivot_longer(all_of(YAS6), names_to = "yas", values_to = "kullanim") %>%
  filter(!is.na(kullanim)) %>% group_by(gosterge, yil, yas) %>%
  summarise(TR = kullanim[geo == "TR"][1], diger_medyan = median(kullanim[geo != "TR"]),
            diger_Q1 = quantile(kullanim[geo != "TR"], .25), diger_Q3 = quantile(kullanim[geo != "TR"], .75),
            ulke = n_distinct(geo), .groups = "drop")
yaz(prof, "C5_alti_yas_profili.csv")
p5 <- ggplot(prof, aes(yas, group = 1)) +
  geom_ribbon(aes(ymin = diger_Q1, ymax = diger_Q3), fill = "grey85") +
  geom_line(aes(y = diger_medyan), colour = "grey30") + geom_point(aes(y = diger_medyan), colour = "grey30", size = 1) +
  geom_line(aes(y = TR), colour = "#C0392B") + geom_point(aes(y = TR), colour = "#C0392B", size = 1.3) +
  facet_wrap(~ gosterge, labeller = as_labeller(lab)) +
  scale_x_discrete(labels = c("16-24", "25-34", "35-44", "45-54", "55-64", "65-74")) +
  labs(x = "Age group", y = "Use (% of individuals)",
       caption = "Red: Turkiye. Grey line and band: median and interquartile range of other countries, latest year.") +
  theme_bw(base_size = 9) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(OUT, "C5_fig_alti_yas_profili.png"), p5, width = 7.2, height = 3.2, dpi = 300)

# ---- C6. Ongoru: havuzlanmis (yil etkili) ve son yil kesitsel LOO --------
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

# ---- C7. Butun regresyonlarin ayrintili ciktilari ---------------------
sink(file.path(OUT, "C7_regresyon_ciktilari.txt"))
for (nm in names(modeller)) { cat("\n==========", nm, "==========\n"); print(summary(modeller[[nm]])) }
sink()
sink(file.path(OUT, "C8_oturum.txt")); cat("Calisma tarihi:", format(Sys.time()), "\nB =", B, "\n\n"); print(sessionInfo()); sink()

cat("\n--- OZET ---\n")
print(bind_rows(ut), width = Inf)
print(filter(loo, geo == "TR") %>% select(gosterge, tanim, gozlenen, havuz_disi, kesit_disi, sira_gozlenen, sira_artik_kesit, ulke_sayisi))
cat("\nBitti. cikti/C klasorundeki TUM dosyalari gonder.\n")