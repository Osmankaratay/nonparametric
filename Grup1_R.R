# ==============================================================================
# İST377 PARAMETRİK OLMAYAN İSTATİSTİKSEL YÖNTEMLER ÖDEVİ
# GRUP 1 - BAĞIMSIZ GRUPLAR VERİ KÜMESİ (survival::colon)
# Kapsam: Soru 1, Soru 3, Soru 4 ve Soru 6
# ==============================================================================

library(haven)
library(dplyr)
library(fBasics)
library(DescTools)
library(BSDA)
library(ggplot2)

# ------------------------------------------------------------------------------
# VERİ OKUMA VE HAZIRLAMA
# ------------------------------------------------------------------------------
veri_yolu <- if (file.exists("1_colon_bagimsiz.sav")) {
  "1_colon_bagimsiz.sav"
} else if (file.exists("Grup1/1_colon_bagimsiz.sav")) {
  "Grup1/1_colon_bagimsiz.sav"
} else {
  file.choose()
}

grup1_data    <- read_sav(veri_yolu)
grup1_data$Tedavi_Grubu <- as_factor(grup1_data$Tedavi_Grubu)
grup1_data$Lenf_Nodu    <- as.numeric(grup1_data$Lenf_Nodu)


str(grup1_data)
head(grup1_data)


# ==============================================================================
# SORU 1: ÖZETLEYİCİ İSTATİSTİKLER, GRAFİKLER VE NORMALLİK TESTLERİ
# (En az 3 bağımsız grup: Obs, Lev, Lev+5FU | Değişken: Lenf_Nodu)
# ==============================================================================

cat("\n==================== SORU 1: ÖZETLEYİCİ İSTATİSTİKLER ====================\n")

# Genel özetleyici istatistikler
genel_ozet <- grup1_data %>%
  summarise(
    n         = n(),
    Ortalama  = mean(Lenf_Nodu),
    Std_Sapma = sd(Lenf_Nodu),
    Min       = min(Lenf_Nodu),
    Q1        = quantile(Lenf_Nodu, 0.25),
    Medyan    = median(Lenf_Nodu),
    Q3        = quantile(Lenf_Nodu, 0.75),
    IQR       = IQR(Lenf_Nodu),
    Max       = max(Lenf_Nodu),
    Carpiklik = skewness(Lenf_Nodu, type = 2),
    Basiklik  = kurtosis(Lenf_Nodu, type = 2)
  )
cat("\n--- Genel Özetleyici İstatistikler ---\n")
print(as.data.frame(genel_ozet))

# Grup bazlı özetleyici istatistikler
grup_ozet <- grup1_data %>%
  group_by(Tedavi_Grubu) %>%
  summarise(
    n         = n(),
    Ortalama  = mean(Lenf_Nodu),
    Std_Sapma = sd(Lenf_Nodu),
    Min       = min(Lenf_Nodu),
    Q1        = quantile(Lenf_Nodu, 0.25),
    Medyan    = median(Lenf_Nodu),
    Q3        = quantile(Lenf_Nodu, 0.75),
    IQR       = IQR(Lenf_Nodu),
    Max       = max(Lenf_Nodu),
    Carpiklik = skewness(Lenf_Nodu, type = 2),
    Basiklik  = kurtosis(Lenf_Nodu, type = 2),
    .groups   = "drop"
  )
cat("\n--- Tedavi Grubuna Göre Özetleyici İstatistikler ---\n")
print(as.data.frame(grup_ozet))

# Grafik 1: Kutu Grafiği (Box-Plot)
boxplot <- ggplot(grup1_data, aes(x = Tedavi_Grubu, y = Lenf_Nodu, fill = Tedavi_Grubu)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", width = 0.5) +
  facet_wrap(~ Tedavi_Grubu, scales = "free_x") +
  labs(
    title = "Tedavi Gruplarına Göre Lenf Nodu Dağılımı",
    x = NULL,
    y = "Lenf Nodu Sayısı"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
# Grafik 2: Her Grup İçin Normal Q-Q Grafiği
ggplot(grup1_data, aes(sample = Lenf_Nodu)) +
  stat_qq(color = "steelblue", alpha = 0.7) +
  stat_qq_line(color = "red", linetype = "dashed") +
  facet_wrap(~ Tedavi_Grubu, scales = "free") +
  labs(
    title = "Tedavi Gruplarına Göre Normal Q-Q Grafikleri",
    x = "Teorik Kantiller",
    y = "Örneklem Kantilleri"
  ) +
  theme_minimal()


# Normallik Testleri (Shapiro-Wilk ve Kolmogorov-Smirnov)
# H0: İlgili tedavi grubundaki Lenf_Nodu verileri normal dağılıma uymaktadır.
# H1: İlgili tedavi grubundaki Lenf_Nodu verileri normal dağılıma uymamaktadır.
cat("\n--- Grup Bazlı Normallik Testleri (Shapiro-Wilk & Kolmogorov-Smirnov) ---\n")
normallik_g1 <- grup1_data %>%
  group_by(Tedavi_Grubu) %>%
  summarise(
    n                  = n(),
    Shapiro_W          = shapiro.test(Lenf_Nodu)$statistic,
    Shapiro_p          = shapiro.test(Lenf_Nodu)$p.value,
    Kolmogorov_Smirnov = suppressWarnings(ks.test(Lenf_Nodu, "pnorm", mean(Lenf_Nodu), sd(Lenf_Nodu))$p.value),
    .groups            = "drop"
  )
print(as.data.frame(normallik_g1))
# Tüm gruplarda p < 0.05 olduğundan H0 reddedilir; veriler normal dağılmamaktadır.
# Dolayısıyla parametrik olmayan testler uygulanmalıdır.


# ==============================================================================
# SORU 3: TEK ÖRNEKLEM KONUM TESTLERİ (İŞARET TESTİ & WILCOXON İŞARET SIRA)
# Seçilen Grup: Obs (Gözlem Grubu, n = 312)
# Test Edilen Medyan (M0): 2 (Kolon kanserinde klinik risk eşiği: 2 lenf nodu)
# H0: M = 2   (Obs grubunun pozitif lenf nodu medyanı 2'ye eşittir.)
# H1: M != 2  (Obs grubunun pozitif lenf nodu medyanı 2'den farklıdır.)
# ==============================================================================

cat("\n==================== SORU 3: TEK ÖRNEKLEM KONUM TESTLERİ ====================\n")

obs_lenf <- grup1_data$Lenf_Nodu[grup1_data$Tedavi_Grubu == "Obs"]
m0 <- 2

cat("Seçilen Grup: Obs | n =", length(obs_lenf), "| Medyan =", median(obs_lenf), "| M0 =", m0, "\n")

# 3.1. Tek Örneklem İşaret Testi (Sign Test)
cat("\n--- 3.1. İşaret Testi (BSDA::SIGN.test) ---\n")
isaret_testi <- SIGN.test(obs_lenf, md = m0, alternative = "two.sided", conf.level = 0.95)
print(isaret_testi)

# 3.2. Tek Örneklem Wilcoxon İşaret Sıra Sayıları Testi
cat("\n--- 3.2. Tek Örneklem Wilcoxon İşaret Sıra Sayıları Testi ---\n")
wilcox_tek <- wilcox.test(obs_lenf, mu = m0, alternative = "two.sided", conf.level=0.95)
print(wilcox_tek)


# ==============================================================================
# SORU 4: BAĞIMSIZ İKİ ÖRNEKLEM KONUM TESTİ (MANN-WHITNEY U TESTİ)
# Seçilen İki Grup Çiftleri: (1) Obs ve Lev+5FU, (2) Obs ve Lev
# H0: Seçilen iki grubun konumları arasında fark yoktur.
# H1: Seçilen iki grubun konumları arasında fark vardır.
# ==============================================================================

cat("\n==================== SORU 4: MANN-WHITNEY U TESTİ ====================\n")

# Karşılaştırma 1: Obs vs Lev+5FU
grup1_obs_lev5fu <- grup1_data %>%
  filter(Tedavi_Grubu %in% c("Obs", "Lev+5FU")) %>%
  droplevels()

mw_sira <- grup1_obs_lev5fu %>%
  mutate(Sira = rank(Lenf_Nodu)) %>%
  group_by(Tedavi_Grubu) %>%
  summarise(
    n             = n(),
    Medyan        = median(Lenf_Nodu),
    Sira_Ort      = mean(Sira),
    Sira_Toplami  = sum(Sira),
    .groups       = "drop"
  )
cat("\n--- Mann-Whitney Sıra İstatistikleri (Obs vs Lev+5FU) ---\n")
print(as.data.frame(mw_sira))

obs_lenf     <- grup1_data$Lenf_Nodu[grup1_data$Tedavi_Grubu == "Obs"]
lev5fu_lenf  <- grup1_data$Lenf_Nodu[grup1_data$Tedavi_Grubu == "Lev+5FU"]
mw_test_obs_lev5fu <- wilcox.test(obs_lenf, lev5fu_lenf, alternative = "two.sided", conf.level = 0.95, paired = FALSE)
cat("\n--- Mann-Whitney U Testi (Obs vs Lev+5FU) ---\n")
print(mw_test_obs_lev5fu)

# Karşılaştırma 2: Obs vs Lev
grup1_obs_lev <- grup1_data %>%
  filter(Tedavi_Grubu %in% c("Obs", "Lev")) %>%
  droplevels()

mw_sira_obs_lev <- grup1_obs_lev %>%
  mutate(Sira = rank(Lenf_Nodu)) %>%
  group_by(Tedavi_Grubu) %>%
  summarise(
    n             = n(),
    Medyan        = median(Lenf_Nodu),
    Sira_Ort      = mean(Sira),
    Sira_Toplami  = sum(Sira),
    .groups       = "drop"
  )
cat("\n--- Mann-Whitney Sıra İstatistikleri (Obs vs Lev) ---\n")
print(as.data.frame(mw_sira_obs_lev))

Lev_Lenf <- grup1_data$Lenf_Nodu[grup1_data$Tedavi_Grubu == "Lev"]
mw_test  <- wilcox.test(obs_lenf, Lev_Lenf, alternative = "two.sided", conf.level = 0.95, paired = FALSE)
cat("\n--- Mann-Whitney U Testi (Obs vs Lev) ---\n")
print(mw_test)


# ==============================================================================
# SORU 6: BAĞIMSIZ k ÖRNEKLEM KONUM TESTİ (KRUSKAL-WALLIS TESTİ & POST-HOC)
# Gruplar: Obs, Lev, Lev+5FU
# H0: M_Obs = M_Lev = M_Lev+5FU (Tüm grupların konumları eşittir.)
# H1: En az bir grubun konumu diğerlerinden farklıdır.
# ==============================================================================

cat("\n==================== SORU 6: KRUSKAL-WALLIS TESTİ ====================\n")

# Sıra ortalamaları (Mean Rank)
kw_sira <- grup1_data %>%
  mutate(Sira = rank(Lenf_Nodu)) %>%
  group_by(Tedavi_Grubu) %>%
  summarise(
    n        = n(),
    Medyan   = median(Lenf_Nodu),
    Sira_Ort = mean(Sira),
    .groups  = "drop"
  )
cat("\n--- Kruskal-Wallis Sıra Ortalamaları ---\n")
print(as.data.frame(kw_sira))

# Kruskal-Wallis Testi
kw_test <- kruskal.test(Lenf_Nodu ~ Tedavi_Grubu, data = grup1_data)
print(kw_test)

