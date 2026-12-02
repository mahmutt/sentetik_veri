# 03a - Elbow (dirsek) yontemi (Sekil 2a)
# Girdi: data/synthetic_data_n_3.csv  |  Cikti: figures/elbow_n_3.png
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

# [YENI] Tekrarlanabilirlik için tohum
set.seed(123)

# Farklı küme sayıları için WCSS değerleri (k = 1-10, nstart = 25)
k_values <- 1:10
wcss_values <- sapply(k_values, function(k)
  kmeans(df_scaled, centers = k, nstart = 25)$tot.withinss)

# [YENI] Metinde kullanılacak sayısal çıktı
print(data.frame(k = k_values, WCSS = round(wcss_values, 2)))

# Elbow yöntemi
# [DEGISTI] nstart = 25 eklendi; eskiden fviz_nbclust varsayılan nstart = 1 kullanıyordu
set.seed(123)
em <- fviz_nbclust(df_scaled, kmeans, method = "wss", k.max = 10, nstart = 25) +
  geom_vline(xintercept = 3, linetype = 2, color = "#4682b4") +
  labs(subtitle = "", x = "K\u00FCme say\u0131s\u0131 (k)",
       y = "Toplam K\u00FCme \u0130\u00E7i Kareler Toplam\u0131 (WCSS)",
       title = NULL) +
  theme_grey()

print(em)

# Grafiği 300 dpi olarak kaydet
ggsave(file.path("figures", "elbow_n_3.png"), plot = em, width = 5, height = 5, dpi = 300)
