# =====================================================================
# MAKALE 3 - REVIZYON BETIGI 
# 1) Kullanilan Eurostat kodlarini kayda gecirir
# 2) Goreli esitsizlik (log odds orani) modelleri: %95 GA, ortak Wald testi,
#    farkli kullanim duzeylerinde marjinal etki
# 3) Turkiye haric ve birini-disarida-birak (LOO) yas modeli
#
# ADIMLAR:
#   a) RStudio'da konsola yaz: setwd(dirname(file.choose()))
#      -> iconsad26 klasorundeki herhangi bir dosyayi sec
#   b) Bu dosyayi ac, "Source" dugmesine bas
#   c) cikti/ klasorunden adi B ile baslayan 5 dosyayi gonder
# Gerekli dosya: cikti/03_esitsizlik_olculeri.csv (daha once uretildi)
# =====================================================================
library(eurostat); library(dplyr); library(tidyr); library(readr); library(stringr); library(fixest)
dir.create("cikti", showWarnings = FALSE)

# ---- 1. Kullanilan kodlarin kaydi -------------------------------------
sz_ind  <- get_eurostat_dic("indic_is")
sz_type <- get_eurostat_dic("ind_type")
saglik  <- sz_ind %>% filter(str_detect(full_name, regex("health|medical|practitioner", ignore_case = TRUE)))
bul_tip <- function(desen) {
  x <- sz_type %>% filter(str_detect(full_name, regex(desen, ignore_case = TRUE)))
  if (nrow(x) == 0) return(NA_character_); x$code_name[which.min(nchar(x$full_name))]
}
kodlar <- tibble(
  degisken = c("bilgi", "randevu", "kayit", "toplam", "gelir_q1", "gelir_q4",
               "egitim_dusuk", "egitim_yuksek", "yas_16_24", "yas_65_74"),
  kod = c(saglik$code_name[str_detect(saglik$full_name, regex("seeking health information", ignore_case = TRUE))][1],
          saglik$code_name[str_detect(saglik$full_name, regex("appointment", ignore_case = TRUE))][1],
          saglik$code_name[str_detect(saglik$full_name, regex("health records", ignore_case = TRUE))][1],
          "IND_TOTAL", bul_tip("first quartile"), bul_tip("fourth quartile"),
          bul_tip("^individuals with (no or )?low formal education$"),
          bul_tip("^individuals with high formal education$"),
          bul_tip("^individuals, 16 to 24 years old$"), bul_tip("^individuals, 65 to 74 years old$"))) %>%
  mutate(resmi_ad = coalesce(sz_ind$full_name[match(kod, sz_ind$code_name)],
                             sz_type$full_name[match(kod, sz_type$code_name)]),
         birim = "PC_IND (percentage of individuals)", veri_seti = "isoc_ci_ac_i",
         cekim_tarihi = as.character(Sys.Date()))
write_csv(kodlar, "cikti/B0_kullanilan_kodlar.csv")
print(kodlar, width = Inf)

# ---- 2. Veri ve log odds oranlari --------------------------------------
d <- read_csv("cikti/03_esitsizlik_olculeri.csv", show_col_types = FALSE)
lo <- function(p) { p <- pmin(pmax(p, 0.5), 99.5) / 100; log(p / (1 - p)) }
d <- d %>% mutate(lor_egitim = lo(egitim_yuksek) - lo(egitim_dusuk),
                  lor_gelir  = lo(gelir_q4) - lo(gelir_q1),
                  lor_yas    = lo(yas_16_24) - lo(yas_65_74))
kirpma <- d %>% summarise(across(c(egitim_dusuk, egitim_yuksek, gelir_q1, gelir_q4, yas_16_24, yas_65_74),
                                 ~ sum(!is.na(.x) & (.x < 0.5 | .x > 99.5))))
cat("\nKirpmadan (0.5-99.5) etkilenen gozlem sayilari:\n"); print(kirpma)

# ---- 3. Goreli modeller: GA, Wald, marjinal etki -----------------------
sonuc <- list(); marj <- list()
for (g in c("randevu", "bilgi", "kayit")) for (o in c("lor_egitim", "lor_gelir", "lor_yas")) {
  dd <- d %>% filter(gosterge == g, !is.na(.data[[o]]), !is.na(toplam)) %>%
    group_by(iso3c) %>% filter(n() >= 3) %>% ungroup()
  if (n_distinct(dd$iso3c) < 10) next
  m <- tryCatch(feols(as.formula(paste(o, "~ toplam + I(toplam^2) | iso3c + yil")),
                      data = dd, cluster = ~iso3c), error = function(e) NULL)
  if (is.null(m)) next
  b <- coef(m); V <- vcov(m); ci <- confint(m)
  w <- wald(m, keep = "toplam", print = FALSE)
  sonuc[[paste(g, o)]] <- tibble(gosterge = g, olcu = o, n = nobs(m), ulke = n_distinct(dd$iso3c),
    b1 = b[1], b1_alt = ci[1, 1], b1_ust = ci[1, 2], b2 = b[2], b2_alt = ci[2, 1], b2_ust = ci[2, 2],
    wald_F = w$stat, wald_p = w$p, kullanim_min = min(dd$toplam), kullanim_max = max(dd$toplam))
  # Marjinal etki: kullanimdaki 10 puanlik artisin log odds oranina etkisi
  for (s in c(10, 25, 50, 75)) {
    if (s < min(dd$toplam) || s > max(dd$toplam)) next
    gv <- c(1, 2 * s); est <- sum(gv * b) * 10; se <- sqrt(drop(t(gv) %*% V %*% gv)) * 10
    df <- n_distinct(dd$iso3c) - 1; tq <- qt(0.975, df)
    marj[[paste(g, o, s)]] <- tibble(gosterge = g, olcu = o, kullanim = s,
      etki_10puan = est, alt = est - tq * se, ust = est + tq * se, p = 2 * pt(-abs(est / se), df))
  }
}
write_csv(bind_rows(sonuc), "cikti/B1_goreli_modeller_GA.csv")
write_csv(bind_rows(marj),  "cikti/B2_marjinal_etkiler.csv")
print(bind_rows(sonuc) %>% select(gosterge, olcu, n, ulke, wald_p))

# ---- 4. Yas farki: Turkiye haric ve LOO ---------------------------------
loo_tab <- list()
for (g in c("randevu", "bilgi", "kayit")) {
  dg <- d %>% filter(gosterge == g, !is.na(yas_fark), !is.na(toplam))
  son <- max(dg$yil); hedef <- dg %>% filter(yil == son)
  for (u in hedef$iso3c) {
    egit <- dg %>% filter(iso3c != u)
    m <- lm(yas_fark ~ toplam + I(toplam^2) + factor(yil), data = egit)
    yeni <- hedef %>% filter(iso3c == u)
    p <- predict(m, newdata = yeni, interval = "prediction", level = 0.95)
    loo_tab[[paste(g, u)]] <- tibble(gosterge = g, yil = son, iso3c = u, kullanim = yeni$toplam,
      yas_16_24 = yeni$yas_16_24, yas_65_74 = yeni$yas_65_74, gozlenen = yeni$yas_fark,
      beklenen = p[1, "fit"], ongoru_alt = p[1, "lwr"], ongoru_ust = p[1, "upr"],
      artik = yeni$yas_fark - p[1, "fit"], aralik_disi = yeni$yas_fark > p[1, "upr"])
  }
}
loo <- bind_rows(loo_tab) %>% group_by(gosterge) %>%
  mutate(sira_artik = rank(-artik), sira_gozlenen = rank(-gozlenen), ulke_sayisi = n(),
         medyan_gozlenen = median(gozlenen), medyan_kullanim = median(kullanim)) %>% ungroup()
write_csv(loo, "cikti/B3_yas_LOO_tum_ulkeler.csv")
tr <- loo %>% filter(iso3c == "TUR") %>%
  select(gosterge, yil, kullanim, medyan_kullanim, gozlenen, medyan_gozlenen, beklenen,
         ongoru_alt, ongoru_ust, artik, aralik_disi, sira_artik, sira_gozlenen, ulke_sayisi)
write_csv(tr, "cikti/B4_turkiye_ozet.csv")
cat("\nTurkiye (kendi hesaplamasinda Turkiye modele dahil degil):\n"); print(tr, width = Inf)
cat("\nBitti. cikti/ klasorunden B0, B1, B2, B3, B4 dosyalarini gonder.\n")
