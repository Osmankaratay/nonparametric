# Kurulu değilse: install.packages("haven")
library(survival)
library(MASS)
library(haven)

# 1. Bağımsız Gruplar Veri Kümesi (survival::colon - 3 Tedavi Grubu, n = 911)
veri_bagimsiz <- na.omit(subset(colon, etype == 1, select = c("id", "rx", "nodes")))
names(veri_bagimsiz) <- c("Hasta_ID", "Tedavi_Grubu", "Lenf_Nodu")
write_sav(veri_bagimsiz, "1_colon_bagimsiz.sav")

# 2. Bağımlı Gruplar Veri Kümesi (MASS::epil - Progabide 3 Dönem Yatay Format, n = 31)
epil_ilac <- subset(epil, trt == "progabide")
epil_wide <- reshape(epil_ilac[, c("subject", "base", "period", "y")],
                     idvar = c("subject", "base"),
                     timevar = "period",
                     direction = "wide")
epil_wide$Ilac_Oncesi <- epil_wide$base / 4

veri_bagimli <- epil_wide[, c("subject", "Ilac_Oncesi", "y.2", "y.4")]
names(veri_bagimli) <- c("Hasta_ID", "Ilac_Oncesi", "Periyot_2", "Periyot_4")
write_sav(veri_bagimli, "2_epil_bagimli.sav")

# 3. Eğilim Testi Veri Kümesi (MASS::deaths - Aylık Solunum Yolu Ölümleri, n = 72)
veri_egilim <- data.frame(
  Ay_Sirasi = seq_along(deaths),
  Yil = as.numeric(floor(time(deaths))),
  Ay = as.numeric(cycle(deaths)),
  Olum_Sayisi = as.numeric(deaths)
)
write_sav(veri_egilim, "3_deaths_egilim.sav")
# Dosyaların kaydedildiği klasörü görüntüleme
getwd()
