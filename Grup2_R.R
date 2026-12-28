# ==============================================================================
# İST377 PARAMETRİK OLMAYAN İSTATİSTİKSEL YÖNTEMLER ÖDEVİ
# GRUP 2 - BAĞIMLI GRUPLAR VERİ KÜMESİ (MASS::epil - Progabide, 3 Dönem)
# Kapsam: Soru 2, Soru 5 ve Soru 7
# ==============================================================================

library(haven)
library(ggplot2)
library(dplyr)
library(tidyr)
library(e1071)

# ------------------------------------------------------------------------------
# VERİ OKUMA VE HAZIRLAMA
# ------------------------------------------------------------------------------
veri_yolu <- if (file.exists("2_epil_bagimli.sav")) {
  "2_epil_bagimli.sav"
} else if (file.exists("Grup2/2_epil_bagimli.sav")) {
  "Grup2/2_epil_bagimli.sav"
} else {
  file.choose()
}

Raw_grup2_data <- read_sav(veri_yolu)
Pre_drug      <- Raw_grup2_data$Ilac_Oncesi
After_drug_1  <- Raw_grup2_data$Periyot_2
After_drug_2  <- Raw_grup2_data$Periyot_4
clean_grup2_data <- data.frame(
  Pre_drug,
  After_drug_1,
  After_drug_2
)

grup2_uzun <- clean_grup2_data %>%
  mutate(Hasta_ID = factor(row_number())) %>%
  pivot_longer(
    cols      = c(Pre_drug, After_drug_1, After_drug_2),
    names_to  = "Donem",
    values_to = "Nobet_Sayisi"
  ) %>%
  mutate(Donem = factor(Donem, levels = c("Pre_drug", "After_drug_1", "After_drug_2"))) %>%
  arrange(Donem, Hasta_ID)

str(grup2_uzun)
head(grup2_uzun)

# Grafik ve testler için uzun (long) format


# ==============================================================================
# SORU 2: ÖZETLEYİCİ İSTATİSTİKLER, GRAFİKLER VE NORMALLİK TESTLERİ
# (En az 3 bağımlı grup: Ilac_Oncesi, Periyot_2, Periyot_4 | n = 31)
# ==============================================================================

cat("\n==================== SORU 2: ÖZETLEYİCİ İSTATİSTİKLER ====================\n")

# Dönem bazlı özetleyici istatistikler
donem_ozet <- grup2_uzun %>%
  group_by(Donem) %>%
  summarise(
    n         = n(),
    Ortalama  = mean(Nobet_Sayisi, na.rm = TRUE),
    Std_Sapma = sd(Nobet_Sayisi, na.rm = TRUE),
    Min       = min(Nobet_Sayisi, na.rm = TRUE),
    Q1        = quantile(Nobet_Sayisi, 0.25, na.rm = TRUE),
    Medyan    = median(Nobet_Sayisi, na.rm = TRUE),
    Q3        = quantile(Nobet_Sayisi, 0.75, na.rm = TRUE),
    IQR       = IQR(Nobet_Sayisi, na.rm = TRUE),
    Max       = max(Nobet_Sayisi, na.rm = TRUE),
    Carpiklik = skewness(Nobet_Sayisi, na.rm = TRUE, type = 2),
    Basiklik  = kurtosis(Nobet_Sayisi, na.rm = TRUE, type = 2),
    .groups   = "drop"
  )

cat("\n--- Dönemlere Göre Özetleyici İstatistikler ---\n")
print(as.data.frame(donem_ozet))

# Grafik 1: Kutu Grafiği (Box-Plot)
ggplot(grup2_uzun, aes(x = "", y = Nobet_Sayisi, fill = Donem)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", width = 0.4) +
  facet_wrap(~ Donem) +
  labs(
    title = "Dönemlere Göre Nöbet Sayısı Dağılımı",
    x     = NULL,
    y     = "Nöbet Sayısı"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5),
    legend.position = "none",
    axis.text.x     = element_blank(),
    axis.ticks.x    = element_blank()
  )

# Grafik 2: Her Dönem İçin Histogram ve Yoğunluk Eğrisi
ggplot(grup2_uzun, aes(x = Nobet_Sayisi, fill = Donem)) +
  geom_histogram(aes(y = after_stat(density)), bins = 12, alpha = 0.5, color = "white") +
  geom_density(aes(color = Donem), linewidth = 1, fill = NA) +
  facet_wrap(~ Donem, scales = "free") +
  labs(
    title = "Dönemlere Göre Histogram ve Yoğunluk Eğrisi",
    x     = "Nöbet Sayısı",
    y     = "Yoğunluk"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5),
    legend.position = "none"
  )

# Grafik 3: Her Dönem İçin Normal Q-Q Grafiği
ggplot(grup2_uzun, aes(sample = Nobet_Sayisi)) +
  stat_qq(color = "steelblue", alpha = 0.7) +
  stat_qq_line(color = "red", linetype = "dashed") +
  facet_wrap(~ Donem, scales = "free") +
  labs(
    title = "Dönemlere Göre Normal Q-Q Grafikleri",
    x     = "Teorik Kantiller",
    y     = "Örneklem Kantilleri"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))


# Normallik Testleri (Shapiro-Wilk)
# H0: İlgili dönemdeki nöbet sayısı verileri normal dağılıma uymaktadır.
# H1: İlgili dönemdeki nöbet sayısı verileri normal dağılıma uymamaktadır.
cat("\n--- Dönem Bazlı Normallik Testleri (Shapiro-Wilk) ---\n")
normallik_g2 <- grup2_uzun %>%
  group_by(Donem) %>%
  summarise(
    n            = n(),
    Shapiro_W    = shapiro.test(Nobet_Sayisi)$statistic,
    Shapiro_p    = shapiro.test(Nobet_Sayisi)$p.value,
    .groups      = "drop"
  )
print(as.data.frame(normallik_g2))
# Tüm dönemlerde p < 0.05 olduğundan H0 reddedilir; veriler normal dağılmamaktadır.
# Dolayısıyla parametrik olmayan bağımlı örneklem testleri uygulanmalıdır.


# ==============================================================================
# SORU 5: BAĞIMLI İKİ ÖRNEKLEM TESTİ (WILCOXON İŞARET SIRA SAYILARI TESTİ)
# Seçilen İki Dönem: Ilac_Oncesi ve Periyot_4
# H0: Ilac_Oncesi ve Periyot_4 ölçümleri arasında konum yönünden fark yoktur (Md = 0).
# H1: Ilac_Oncesi ve Periyot_4 ölçümleri arasında konum yönünden fark vardır (Md != 0).
# ==============================================================================

cat("\n==================== SORU 5: BAĞIMLI WILCOXON TESTİ ====================\n")

fark <- Raw_grup2_data$Periyot_4 - Raw_grup2_data$Ilac_Oncesi
cat("Fark Özeti (Periyot_4 - Ilac_Oncesi):\n")
cat("  Negatif fark (Azalış):", sum(fark < 0),
    "| Pozitif fark (Artış):", sum(fark > 0),
    "| Eşit (Bağ):", sum(fark == 0), "\n\n")

wilcox_bagimli <- wilcox.test(Raw_grup2_data$Periyot_4, Raw_grup2_data$Ilac_Oncesi,
                              paired = TRUE, conf.int = TRUE, conf.level = 0.95)
print(wilcox_bagimli)


# ==============================================================================
# SORU 7: BAĞIMLI k ÖRNEKLEM KONUM TESTİ (FRIEDMAN TESTİ VE POST-HOC)
# Dönemler: Ilac_Oncesi, Periyot_2, Periyot_4
# H0: M_Ilac_Oncesi = M_Periyot_2 = M_Periyot_4 (Dönemler arasında fark yoktur.)
# H1: En az bir dönemin konumu diğerlerinden farklıdır.
# ==============================================================================

cat("\n==================== SORU 7: FRIEDMAN TESTİ VE POST-HOC ====================\n")

print(friedman.test(Nobet_Sayisi ~ Donem | Hasta_ID, data = grup2_uzun))

print(pairwise.wilcox.test(
  grup2_uzun$Nobet_Sayisi,
  grup2_uzun$Donem,
  paired          = TRUE,
  p.adjust.method = "bonferroni",
  exact           = FALSE
))

