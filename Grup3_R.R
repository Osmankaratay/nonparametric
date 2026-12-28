# ==============================================================================
# İST377 PARAMETRİK OLMAYAN İSTATİSTİKSEL YÖNTEMLER ÖDEVİ
# GRUP 3 - EĞİLİM TESTİ VERİ KÜMESİ (MASS::deaths - Aylık Solunum Yolu Ölümleri)
# Kapsam: Soru 8 (Mann-Kendall Eğilim Testi)
# ==============================================================================


library(haven)
library(dplyr)
library(ggplot2)
library(e1071)
library(trend)

# ------------------------------------------------------------------------------
# VERİ OKUMA VE HAZIRLAMA
# ------------------------------------------------------------------------------
veri_yolu <- if (file.exists("3_deaths_egilim.sav")) {
  "3_deaths_egilim.sav"
} else if (file.exists("Grup3/3_deaths_egilim.sav")) {
  "Grup3/3_deaths_egilim.sav"
} else {
  file.choose()
}

grup3_data <- read_sav(veri_yolu)
grup3_data <- grup3_data %>%
  mutate(
    Ay_Sirasi   = as.numeric(Ay_Sirasi),
    Olum_Sayisi = as.numeric(Olum_Sayisi)
  )

str(grup3_data)
head(grup3_data)


# ==============================================================================
# ÖZETLEYİCİ İSTATİSTİKLER VE ZAMAN SERİSİ GRAFİĞİ
# ==============================================================================

cat("\n==================== GRUP 3: ÖZETLEYİCİ İSTATİSTİKLER ====================\n")

# Genel özetleyici istatistikler
ozet_g3 <- grup3_data %>%
  summarise(
    n         = n(),
    Ortalama  = mean(Olum_Sayisi),
    Std_Sapma = sd(Olum_Sayisi),
    Min       = min(Olum_Sayisi),
    Q1        = quantile(Olum_Sayisi, 0.25),
    Medyan    = median(Olum_Sayisi),
    Q3        = quantile(Olum_Sayisi, 0.75),
    IQR       = IQR(Olum_Sayisi),
    Max       = max(Olum_Sayisi),
    Carpiklik = skewness(Olum_Sayisi, type = 2),
    Basiklik  = kurtosis(Olum_Sayisi, type = 2)
  )
cat("\n--- Aylık Ölüm Sayısı Genel Özetleyici İstatistikler ---\n")
print(as.data.frame(ozet_g3))

# Normallik testinin yapılması (Shapiro-Wilk)
grup3_normallik <- shapiro.test(grup3_data$Olum_Sayisi)
print(grup3_normallik)

# Grafik: Zaman Serisi ve Eğilim Çizgisi
ggplot(grup3_data, aes(x = Ay_Sirasi, y = Olum_Sayisi)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "darkblue", size = 2) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(
    title = "Aylara Göre Ölüm Sayısı Zaman Serisi Grafiği",
    x     = "Ay Sırası",
    y     = "Ölüm Sayısı"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# ==============================================================================
# SORU 8: EĞİLİM TESTİ (MANN-KENDALL TESTİ)
# H0: Zaman serisinde monoton bir eğilim (trend) yoktur (tau = 0).
# H1: Zaman serisinde monoton bir eğilim (trend) vardır (tau != 0).
# ==============================================================================

cat("\n==================== SORU 8: MANN-KENDALL EĞİLİM TESTİ ====================\n")

# Zaman sırasını garantiye alma
veri <- grup3_data[order(grup3_data$Ay_Sirasi), ]

# Mann-Kendall Eğilim Testi
mk_sonuc <- mk.test(veri$Olum_Sayisi)
print(mk_sonuc)

# Sen'in Eğim Tahmini (eğilimin şiddeti için)
print(sens.slope(veri$Olum_Sayisi))
