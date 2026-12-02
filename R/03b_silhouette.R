# 03b - Silhouette yontemi (Sekil 2b)
# Girdi: data/synthetic_data_n_3.csv  |  Cikti: figures/silhouette_n_3.png
# Calisma dizini: deponun ana klasoru (korunga_sentetik_veri/)
dir.create("figures", showWarnings = FALSE)

# Kütüphane yükleme
library(factoextra)
library(cluster)

# Verinin okunması
df <- read.csv("data/synthetic_data_n_3.csv", sep = ",", header = TRUE)

# Kullanılacak sütunları seç
selected_columns <- c("ADF", "NDF", "CP", "CT")
df <- df[, selected_columns]

# Standartlaştırma (z-skor)
df_scaled <- as.data.frame(scale(df, center = TRUE, scale = TRUE))

# [YENI] Her k için ortalama silhouette genişliği (Öklid uzaklığı, nstart = 25)
set.seed(123)
d <- dist(df_scaled)
sil_values <- sapply(2:10, function(k) {
  km <- kmeans(df_scaled, centers = k, nstart = 25)
  mean(silhouette(km$cluster, d)[, "sil_width"])
})
# Metinde kullanılacak sayısal çıktı
print(data.frame(k = 2:10, Ortalama_Silhouette = round(sil_values, 3)))

# Silhouette yöntemi
# [DEGISTI] nstart = 25 ve tohum eklendi; eskiden fviz_nbclust varsayılan nstart = 1 kullanıyordu
set.seed(123)
sm <- fviz_nbclust(df_scaled, kmeans, method = "silhouette", k.max = 10, nstart = 25) +
  labs(subtitle = "", x = "K\u00FCme say\u0131s\u0131 (k)",
       y = "Ortalama Silhouette Geni\u015Fli\u011Fi",
       title = NULL) +
  theme_grey()

print(sm)

# Grafiği 300 dpi olarak kaydet
ggsave(file.path("figures", "silhouette_n_3.png"), plot = sm, width = 5, height = 5, dpi = 300)
