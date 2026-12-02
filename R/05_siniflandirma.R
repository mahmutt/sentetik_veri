## =====================================================================
## SVM, RF ve XGBoost ile gelisim evresi siniflandirmasi
## Ortak tabakali %80 egitim / %20 test ayrimi (Tablo 3)
## Calisma dizini: deponun ana klasoru (data/ ve figures/ klasorlerinin bulundugu yer)
## =====================================================================
if (.Platform$OS.type == "windows") Sys.setlocale("LC_ALL", "Turkish") else Sys.setlocale("LC_ALL", "tr_TR.UTF-8")
dir.create("figures", showWarnings = FALSE)

pkgs <- c("caret", "e1071", "randomForest", "xgboost", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
library(caret); library(e1071); library(randomForest); library(xgboost); library(ggplot2)

## ---- Dil ve evre etiketleri (Hakem 3, madde 3: metinle ayni etiketler) ----
dil <- "tr"   # Ingilizce sekiller icin "en"
if (dil == "tr") {
  etiket <- c("Vejetatif", "\u00c7i\u00e7eklenme", "Ge\u00e7 olgunluk")
  eks <- c(x = "Tahmin", y = "Ger\u00e7ek", leg = "Oran")
} else {
  etiket <- c("Vegetative", "Flowering", "Late maturity")
  eks <- c(x = "Predicted", y = "Actual", leg = "Proportion")
}

## ---- Veri ----
df <- read.csv("data/synthetic_data_n_3.csv", header = TRUE, encoding = "UTF-8")
# CSV'deki etiket hangi bicimde olursa olsun gelisim sirasina gore eslenir:
# erken = vejetatif, olgun = ciceklenme, gec = gec olgunluk
kod <- c(erken = 1, olgun = 2, gec = 3, "ge\u00e7" = 3,
         Vegetative = 1, Flowering = 2, "Late maturity" = 3,
         Vejetatif = 1, "\u00c7i\u00e7eklenme" = 2, "Ge\u00e7 olgunluk" = 3)
idx <- kod[as.character(df$Harvest_time)]
stopifnot(!anyNA(idx), nrow(df) == 300)
df$Evre <- factor(etiket[idx], levels = etiket)
print(table(df$Harvest_time, df$Evre))   # eslemeyi kontrol edin

X_cols   <- c("NDF", "ADF", "CP", "CT")
modeller <- c("SVM", "RF", "XGBoost")

## ---- Model egitimi + tahmin (olceklendirme yalnizca egitim katindan) ----
fit_predict <- function(model, train, test) {
  pp  <- preProcess(train[, X_cols], method = c("center", "scale"))
  xtr <- predict(pp, train[, X_cols])
  xte <- predict(pp, test[, X_cols])
  lv  <- levels(train$Evre)
  if (model == "SVM") {
    m    <- svm(x = xtr, y = train$Evre, kernel = "radial", cost = 1)
    pred <- predict(m, xte)
  } else if (model == "RF") {
    m    <- randomForest(x = train[, X_cols], y = train$Evre, ntree = 100)
    pred <- predict(m, test[, X_cols])
  } else {
    k   <- length(lv)
    dtr <- xgb.DMatrix(as.matrix(xtr), label = as.integer(train$Evre) - 1)
    m   <- xgb.train(params = list(objective = "multi:softprob", num_class = k,
                                   max_depth = 6, eta = 0.3, gamma = 0,
                                   subsample = 1, colsample_bytree = 1),
                     data = dtr, nrounds = 100, verbose = 0)
    pr <- predict(m, xgb.DMatrix(as.matrix(xte)))
    if (is.null(dim(pr))) pr <- matrix(pr, ncol = k, byrow = TRUE)  # eski xgboost surumleri
    pred <- lv[max.col(pr, ties.method = "first")]
  }
  factor(as.character(pred), levels = lv)
}

## ---- Metrikler (makro ortalama + sinif bazinda duyarlilik) ----
metrik <- function(pred, ref) {
  cm <- confusionMatrix(pred, ref)
  bc <- cm$byClass
  c(Dogruluk   = unname(cm$overall["Accuracy"]),
    Kappa      = unname(cm$overall["Kappa"]),
    Kesinlik   = mean(bc[, "Precision"], na.rm = TRUE),
    Duyarlilik = mean(bc[, "Recall"],    na.rm = TRUE),
    F1         = mean(bc[, "F1"],        na.rm = TRUE),
    setNames(bc[, "Recall"], paste0("Duyarlilik_", levels(ref))))
}

## ---- Karisiklik matrisi grafigi (onceki stil korunmustur) ----
cm_ciz <- function(gercek, tahmin, baslik, dosya) {
  tab   <- table(Gercek = gercek, Tahmin = tahmin)
  cm_df <- as.data.frame(tab)
  cm_df$Oran <- cm_df$Freq / ave(cm_df$Freq, cm_df$Gercek, FUN = sum)
  p <- ggplot(cm_df, aes(x = Tahmin, y = Gercek, fill = Oran)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f\n(%d)", Oran, Freq)), size = 10.5) +
    scale_x_discrete(limits = etiket) +
    scale_y_discrete(limits = rev(etiket)) +
    scale_fill_gradient(low = "#efedf5", high = "#746ab0", limits = c(0, 1),
                        name = eks[["leg"]]) +
    labs(title = baslik, x = eks[["x"]], y = eks[["y"]]) +
    theme_minimal(base_size = 18) +
    theme(plot.title   = element_text(hjust = 0.5),
          axis.title   = element_text(size = 36),
          axis.text    = element_text(size = 24),
          legend.title = element_text(size = 27),
          legend.text  = element_text(size = 27)) +
    guides(fill = guide_colourbar(title.vjust = 2))
  print(p)
  ggsave(dosya, p, width = 12.01, height = 8.6, dpi = 300)
  tab
}

## =====================================================================
## Ortak %80 / %20 ayrik test
## =====================================================================
set.seed(42)
tr_idx <- createDataPartition(df$Evre, p = 0.8, list = FALSE)
train  <- df[tr_idx, ]; test <- df[-tr_idx, ]
cat("\nTest seti sinif dagilimi:\n"); print(table(test$Evre))

ho <- list()
for (mdl in modeller) {
  set.seed(42)
  pred <- fit_predict(mdl, train, test)
  cat("\n=====", mdl, "- ayrik test =====\n")
  print(confusionMatrix(pred, test$Evre))
  cm_ciz(test$Evre, pred, mdl, file.path("figures", paste0("karisiklik_matrisi_", mdl, ".png")))
  ho[[mdl]] <- round(metrik(pred, test$Evre), 3)
}
ho <- do.call(cbind, ho)
cat("\n===== Ayrik test metrikleri (Tablo 3) =====\n"); print(ho)

## ---- Kaydet ----
dir.create("results", showWarnings = FALSE)
write.csv(ho, "results/siniflandirma_test_metrikleri.csv")
sessionInfo()
