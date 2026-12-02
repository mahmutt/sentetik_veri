# 04 - K-means kumeleme, ARI/NMI, silhouette ve PCA ciktilari (Sekil 3)
# Girdi: data/synthetic_data_n_3.csv  |  Cikti: figures/kmeans_n_3.png
# Calisma dizini: deponun ana klasoru (korunga_sentetik_veri/)
dir.create("figures", showWarnings = FALSE)
# Gerekli kütüphaneler
library(factoextra)
library(ggplot2)
library(cluster)                                                      # [YENI] silhouette
if (!requireNamespace("mclust", quietly = TRUE)) install.packages("mclust")  # [YENI] ARI

# Veri okuma
veri <- read.csv("data/synthetic_data_n_3.csv", sep = ",", header = TRUE)

# [YENI] Gercek evre etiketleri (yalnizca kumeleme SONRASI karsilastirma icin;
# kumelemeye girdi olarak verilmez)
evre <- factor(veri$Harvest_time, levels = c("erken", "olgun", "gec"),
               labels = c("Vejetatif", "\u00c7i\u00e7eklenme", "Ge\u00e7 olgunluk"))

# Kullanılacak sütunlar
selected_columns <- c("ADF", "NDF", "CP", "CT")
df <- veri[, selected_columns]

# Standartlaştırma (z-skor)
df_scaled <- scale(df)

# K-Means kümeleme (3 küme, Öklid uzaklığı, 25 rastgele başlangıç)
set.seed(123)  # Tekrarlanabilirlik için
km_model <- kmeans(df_scaled, centers = 3, nstart = 25)
kumeler <- km_model$cluster

# Küme merkezlerini al
km_centers <- km_model$centers

# CP değerine göre kümeleri sırala (yüksek CP = vejetatif, orta = çiçeklenme, düşük = geç olgunluk)
order_idx <- order(km_centers[, "CP"], decreasing = TRUE)

# Küme etiketlerini 1, 2, 3 olarak yeniden adlandır
kumeler_reordered <- factor(kumeler,
                            levels = order_idx,
                            labels = c("1", "2", "3"))

# [YENI] PCA: grafik eksenlerinin açıklanan varyans oranları
pca <- prcomp(df_scaled)
var_oran <- summary(pca)$importance["Proportion of Variance", ] * 100
eksen <- function(i) paste0("Temel Bile\u015fen ", i, " (%",
                            format(round(var_oran[i], 1), decimal.mark = "."), ")")

# fviz_cluster çıktısı
# [DEGISTI] Renkler pair plot ile uyumlu: 1 yeşil, 2 pembe, 3 kahverengi
cluster_plot <- fviz_cluster(list(data = df_scaled, cluster = kumeler_reordered),
                             palette = c("#c5feae", "#feaecf", "#ac853a"),
                             geom = "point",
                             show.clust.cent = TRUE) +
  guides(fill = "none")

# ggplot nesnesine dönüştür + semboller
final_plot <- cluster_plot +
  geom_point(aes(shape = kumeler_reordered, color = kumeler_reordered),
             size = 3) +
  scale_shape_manual(
    values = c(16, 17, 15),   # 1 = daire, 2 = üçgen, 3 = kare
    labels = c("1", "2", "3")
  ) +
  scale_color_manual(
    values = c("1" = "#42af85", "2" = "#ef5c79", "3" = "#9d6236"),   # [DEGISTI]
    labels = c("1", "2", "3")
  ) +
  labs(shape = "K\u00FCme", color = "K\u00FCme", title = NULL,
       x = eksen(1), y = eksen(2)) +                                   # [DEGISTI]
  theme(
    axis.title.x = element_text(size = 13),
    axis.title.y = element_text(size = 13),
    axis.text.x  = element_text(size = 13),
    axis.text.y  = element_text(size = 13),
    legend.title = element_text(size = 13),
    legend.text  = element_text(size = 13)
  )

print(final_plot)

# 300 dpi olarak PNG kaydetme
ggsave(file.path("figures", "kmeans_n_3.png"), plot = final_plot, dpi = 300,
       width = 8, height = 6, units = "in")

# =====================================================================
# [YENI] Hakem 2 (C4, C11): küme doğrulama ve PCA çıktıları
# =====================================================================
cat("\n===== Evre x Küme çapraz tablosu =====\n")
print(table(Evre = evre, Kume = kumeler_reordered))

cat("\nARI:", round(mclust::adjustedRandIndex(evre, kumeler_reordered), 3), "\n")

nmi <- function(a, b) {
  p <- table(a, b) / length(a); pa <- rowSums(p); pb <- colSums(p)
  H <- function(x) -sum(x[x > 0] * log(x[x > 0]))
  I <- sum(p[p > 0] * log(p[p > 0] / outer(pa, pb)[p > 0]))
  I / sqrt(H(pa) * H(pb))
}
cat("NMI:", round(nmi(evre, kumeler_reordered), 3), "\n")

cat("Ortalama silhouette (k=3):",
    round(mean(silhouette(km_model$cluster, dist(df_scaled))[, "sil_width"]), 3), "\n")
cat("Küme arası KT / toplam KT:", round(km_model$betweenss / km_model$totss, 3), "\n")

cat("\n===== Küme merkezleri (orijinal birimler, % KM) =====\n")
merkez <- aggregate(df, by = list(Kume = kumeler_reordered), FUN = mean)
merkez[, -1] <- round(merkez[, -1], 2)   # ilk sütun (Kume) hariç yuvarla
print(merkez)

cat("\n===== PCA (standardize veri) =====\n")
print(round(summary(pca)$importance, 3))
cat("\nPCA yükleri (PC1, PC2):\n")
print(round(pca$rotation[, 1:2], 3))
