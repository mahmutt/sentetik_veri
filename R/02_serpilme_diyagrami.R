# 02 - Serpilme diyagrami matrisi (Sekil 1)
# Girdi: data/synthetic_data_n_3.csv  |  Cikti: figures/serpilme_diyagrami_n_3.png
# Calisma dizini: deponun ana klasoru (korunga_sentetik_veri/)
dir.create("figures", showWarnings = FALSE)
if (.Platform$OS.type == "windows") Sys.setlocale("LC_ALL", "Turkish") else Sys.setlocale("LC_ALL", "tr_TR.UTF-8")   # [YENI] Türkçe karakterler grafikte doğru görünsün

# Gerekli paketler
library(ggplot2)
suppressPackageStartupMessages(installed <- require(GGally))
if (!installed) {
  install.packages("GGally", repos = "https://cloud.r-project.org")
  suppressPackageStartupMessages(require(GGally))
}

# Verinin okunması
modelData <- read.csv("data/synthetic_data_n_3.csv", sep = ",", header = TRUE)
str(modelData)

# [YENI] Evre etiketleri metinle aynı ve gelişim sırasına göre (Hakem 3, madde 3)
# erken = vejetatif, olgun = çiçeklenme, gec = geç olgunluk
evre_etiket <- c("Vejetatif", "\u00c7i\u00e7eklenme", "Ge\u00e7 olgunluk")
modelData$Harvest_time <- factor(modelData$Harvest_time,
                                 levels = c("erken", "olgun", "gec"),
                                 labels = evre_etiket)

# [DEGISTI] Renk isimleri yeni etiketlerle aynı olmalı (renkler değişmedi)
my_colors <- setNames(c("#c5feae",   # vejetatif: açık yeşil
                        "#feaecf",   # çiçeklenme: pembe
                        "#ac853a"),  # geç olgunluk: kahverengi
                      evre_etiket)

# Serpilme diyagramı matrisi
p <- ggpairs(
  modelData,
  columns = 5:1,                                         # CT, CP, ADF, NDF, Evre
  columnLabels = c("CT", "CP", "ADF", "NDF", "Evre"),    # [YENI] "Harvest_time" yerine "Evre"
  aes(color = Harvest_time)
) +
  scale_color_manual(values = my_colors) +
  scale_fill_manual(values = my_colors) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

print(p)

# 300 dpi kayıt
ggsave(file.path("figures", "serpilme_diyagrami_n_3.png"), plot = p, dpi = 300,
       width = 10, height = 8, units = "in")
