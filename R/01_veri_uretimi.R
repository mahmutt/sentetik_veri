# 01 - Sentetik veri uretimi (n = 3 senaryosu)
# Cikti: data/synthetic_data_n_3.csv
# Calisma dizini: deponun ana klasoru (korunga_sentetik_veri/)
dir.create("data", showWarnings = FALSE)

# Gerekli kütüphaneler
if (!require("dplyr")) install.packages("dplyr")
library(dplyr)

# Tekrarlanabilirlik için seed
set.seed(123)

# ---------------------------------------------------------------------
# Kaynak: Bal ve ark. (2006), Tablo 1 (birim: % KM)
# Deneme: tesadüf blokları, 3 tekrar; SEM = sqrt(MSE / 3)
# Sınıf içi SD = SEM * sqrt(3)
# Değişkenler evre içinde BAĞIMSIZ üretilir (korelasyon matrisi kullanılmaz),
# çünkü referans çalışmada evre içi kovaryans bildirilmemiştir.
# ---------------------------------------------------------------------

# Evre adları: erken = vejetatif, olgun = çiçeklenme, gec = geç olgunluk
maturity_stages <- c("erken", "olgun", "gec")

means <- list(
  erken = c(NDF = 46.14, ADF = 33.40, CP = 19.50, CT = 10.51),
  olgun = c(NDF = 49.27, ADF = 37.21, CP = 14.50, CT =  6.96),
  gec   = c(NDF = 55.71, ADF = 40.15, CP = 13.05, CT =  4.26)
)

sem_values <- c(NDF = 0.448, ADF = 0.626, CP = 0.193, CT = 0.138)  # ortak (pooled) SEM
n_original <- 3
sd_values  <- sem_values * sqrt(n_original)

n_per_stage <- 100

# ---------------------------------------------------------------------
# Veri üretimi: her değişken için ayrı rnorm (bağımsız normal dağılım)
# ---------------------------------------------------------------------
synthetic_data <- data.frame()

for (stage in maturity_stages) {
  sim_df <- data.frame(
    NDF = rnorm(n_per_stage, means[[stage]]["NDF"], sd_values["NDF"]),
    ADF = rnorm(n_per_stage, means[[stage]]["ADF"], sd_values["ADF"]),
    CP  = rnorm(n_per_stage, means[[stage]]["CP"],  sd_values["CP"]),
    CT  = rnorm(n_per_stage, means[[stage]]["CT"],  sd_values["CT"])
  )
  sim_df$Harvest_time <- stage
  synthetic_data <- bind_rows(synthetic_data, sim_df)
}

synthetic_data <- synthetic_data %>%
  dplyr::select(Harvest_time, dplyr::everything()) %>%
  mutate(Harvest_time = factor(Harvest_time, levels = maturity_stages))

head(synthetic_data)

# ---------------------------------------------------------------------
# Kontrol 1: Fiziksel sınırlar (negatif değer yok, ADF <= NDF)
# ---------------------------------------------------------------------
ihlal <- with(synthetic_data, NDF < 0 | ADF < 0 | CP < 0 | CT < 0 | ADF > NDF)
cat("Fiziksel sınır ihlali sayısı:", sum(ihlal), "\n")

# ---------------------------------------------------------------------
# Kontrol 2: Üretilen ve referans değerlerin karşılaştırılması
# (Hakem 2: referans ve sentetik özet istatistikler tabloda verilmeli)
# ---------------------------------------------------------------------
ozet <- synthetic_data %>%
  group_by(Harvest_time) %>%
  summarise(across(c(NDF, ADF, CP, CT),
                   list(ort = mean, sd = sd, min = min, max = max)))
print(as.data.frame(ozet))

cat("\nReferans SD (SEM * sqrt(3)):\n"); print(round(sd_values, 3))

# ---------------------------------------------------------------------
# Kontrol 3: Korelasyonlar
#  - Evre içi korelasyonlar ~0 olmalı (bağımsız üretim)
#  - Tüm veri için korelasyonlar evre ortalamalarındaki farklardan doğar
# ---------------------------------------------------------------------
correlation_check <- synthetic_data %>%
  group_by(Harvest_time) %>%
  summarise(
    Corr_NDF_ADF = cor(NDF, ADF),
    Corr_NDF_CP  = cor(NDF, CP),
    Corr_NDF_CT  = cor(NDF, CT),
    Corr_ADF_CP  = cor(ADF, CP),
    Corr_ADF_CT  = cor(ADF, CT),
    Corr_CP_CT   = cor(CP, CT)
  )
cat("\nEvre içi korelasyonlar:\n"); print(as.data.frame(correlation_check))

correlation_matrix <- synthetic_data %>%
  dplyr::select(NDF, ADF, CP, CT) %>%
  cor()
cat("\nTüm veri için korelasyon matrisi:\n"); print(round(correlation_matrix, 3))

if (require(corrplot)) {
  corrplot(correlation_matrix, method = "color", type = "upper",
           order = "hclust", tl.col = "black", tl.srt = 45)
}

# ---------------------------------------------------------------------
# Kaydet
# ---------------------------------------------------------------------
write.csv(synthetic_data, file = "data/synthetic_data_n_3.csv", row.names = FALSE)
sessionInfo()
