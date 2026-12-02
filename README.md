# korunga_sentetik_veri

**TR** · Korunga (*Onobrychis viciifolia*) gelişim evrelerinin makine öğrenmesiyle sınıflandırılması için referans tabanlı sentetik veri seti ve R kodları.

**EN** · A reference-based synthetic dataset and R code for machine-learning classification of sainfoin (*Onobrychis viciifolia*) developmental stages.

---

## Türkçe

### Veri kaynağı ve üretim yöntemi
Sentetik veri, Bal ve ark. (2006) çalışmasının Tablo 1'inde bildirilen evre ortalamaları ve ortak (pooled) standart hata (SEM) değerleri kullanılarak üretilmiştir (birim: % kuru madde).

| Evre (kaynak) | Evre (bu çalışma) | NDF | ADF | CP | CT |
|---|---|---|---|---|---|
| erken | Vejetatif | 46.14 | 33.40 | 19.50 | 10.51 |
| olgun | Çiçeklenme | 49.27 | 37.21 | 14.50 | 6.96 |
| gec | Geç olgunluk | 55.71 | 40.15 | 13.05 | 4.26 |
| SEM | | 0.448 | 0.626 | 0.193 | 0.138 |

- Evre içi standart sapma: **SD = SEM × √n**, n = 3 (kaynak denemedeki tekrar sayısı); bu değer √MSE'ye eşittir.
- Her değişken evre içinde bağımsız normal dağılımdan (`rnorm`) üretilir; kaynakta evre içi kovaryans bildirilmediği için korelasyon yapısı eklenmemiştir.
- Her evre için 100, toplam 300 gözlem; `set.seed(123)`.
- Fiziksel sınır kontrolü: negatif değer yok ve ADF ≤ NDF.
- CSV dosyalarındaki `Harvest_time` sütunu kaynak evre kodlarını (`erken`, `olgun`, `gec`) içerir; betikler bunları Vejetatif / Çiçeklenme / Geç olgunluk olarak etiketler.

### Klasör yapısı
```
korunga_sentetik_veri/
├── R/          analiz betikleri
├── data/       sentetik veri setleri (CSV)
├── figures/    makaledeki şekiller
└── results/    tablo çıktıları (CSV)
```

### Çalıştırma sırası
Betikler **deponun ana klasörü** çalışma dizini olacak şekilde çalıştırılmalıdır (RStudio'da *Session → Set Working Directory* veya `setwd("…/korunga_sentetik_veri")`).

| Betik | Üretilen çıktı | Makaledeki karşılığı |
|---|---|---|
| `R/01_veri_uretimi.R` | `data/synthetic_data_n_3.csv` | Veri seti, özet istatistikler (konsol) |
| `R/02_serpilme_diyagrami.R` | `figures/serpilme_diyagrami_n_3.png` | Şekil 1 |
| `R/03a_elbow.R` | `figures/elbow_n_3.png` | Şekil 2a |
| `R/03b_silhouette.R` | `figures/silhouette_n_3.png` | Şekil 2b |
| `R/04_kmeans.R` | `figures/kmeans_n_3.png`; ARI, NMI, silhouette, PCA (konsol) | Şekil 3 |
| `R/05_siniflandirma.R` | `figures/karisiklik_matrisi_*.png`, `results/siniflandirma_test_metrikleri.csv` | Tablo 3 |
| `R/06_duyarlilik_analizi.R` | `data/synthetic_data_n_{3,72,182}.csv`, `results/duyarlilik_analizi_n.csv` | Tablo 4 |

`figures/` klasöründeki `sekil1_…`, `sekil2_…` ve `sekil3_…` dosyaları makalede kullanılan son şekillerdir (Şekil 2, 03a ve 03b çıktılarının yan yana birleştirilmiş hâlidir).

### Yöntem özeti
- **Kümeleme:** z-skor standartlaştırma, Öklid uzaklığı, k-means (Hartigan–Wong, `nstart = 25`, `set.seed(123)`), k = 1–10 için elbow ve silhouette.
- **Sınıflandırma:** ortak tabakalı %80 eğitim / %20 test ayrımı (`set.seed(42)`); ölçekleme yalnızca eğitim verisinden öğrenilir.
  - SVM: RBF çekirdek, `cost = 1` (3 sınıf için bire-bir)
  - Random Forest: `ntree = 100`
  - XGBoost: `multi:softprob`, `nrounds = 100`, `max_depth = 6`, `eta = 0.3`
- **Duyarlılık analizi:** n = 3, 72 ve 182 için aynı üretim ve değerlendirme adımları tekrarlanır.

### Yazılım
R 4.5.1; caret 7.0-1, e1071 1.7-16, randomForest 4.7-1.2, xgboost 1.7.11.1, ggplot2 4.0.3, factoextra 1.0.7, cluster 2.1.8.1, dplyr 1.2.0, GGally 2.4.0, mclust 6.1.1, corrplot 0.95.

---

## English

### Data source and generation
The synthetic data were generated from the stage means and pooled standard errors (SEM) reported in Table 1 of Bal et al. (2006) (unit: % dry matter; see the table above).

- Within-stage SD: **SD = SEM × √n**, with n = 3 (replicates in the source trial); this equals √MSE.
- Each variable is drawn independently from a normal distribution (`rnorm`) within each stage; no correlation structure is imposed because within-stage covariances were not reported in the source.
- 100 observations per stage, 300 in total; `set.seed(123)`.
- Physical bounds check: no negative values and ADF ≤ NDF.
- Stage mapping: `erken` = Vegetative, `olgun` = Flowering, `gec` = Late maturity (the CSV `Harvest_time` column keeps the source codes).

### How to run
Set the working directory to the **repository root**, then run the scripts in numerical order (see the table in the Turkish section for the outputs and corresponding tables/figures).

- `01` generates the dataset.
- `02`–`04` produce Figures 1–3 and the clustering statistics.
- `05` produces Table 3 (classification).
- `06` produces Table 4 (sensitivity analysis for n = 3, 72, 182).

### Methods in brief
- **Clustering:** z-score scaling, Euclidean distance, k-means (Hartigan–Wong, `nstart = 25`, `set.seed(123)`), elbow and silhouette for k = 1–10.
- **Classification:** common stratified 80/20 train/test split (`set.seed(42)`), with scaling learned from the training data only. Models: SVM (RBF, `cost = 1`), Random Forest (`ntree = 100`), XGBoost (`multi:softprob`, `nrounds = 100`, `max_depth = 6`, `eta = 0.3`).

### Software
R 4.5.1 with the package versions listed in the Turkish section.

## Lisans / License
- Kod / Code: MIT (see `LICENSE`)
- Veri / Data (`data/`): CC BY 4.0
