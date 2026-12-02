## =====================================================================
## Duyarlilik analizi (Tablo 4): SD = SEM * sqrt(n) icin n = 3, 72, 182
## Her n icin veri ayni yontem ve ayni tohumla uretilir,
## ardindan ortak %80/%20 ayrik test ile SVM, RF, XGBoost degerlendirilir.
## n = 3 icin uretilen veri, 01_veri_uretimi.R ciktisiyla aynidir.
## =====================================================================
## Calisma dizini: deponun ana klasoru
dir.create("data", showWarnings = FALSE)
if (.Platform$OS.type == "windows") Sys.setlocale("LC_ALL", "Turkish") else Sys.setlocale("LC_ALL", "tr_TR.UTF-8")

pkgs <- c("caret", "e1071", "randomForest", "xgboost")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
library(caret); library(e1071); library(randomForest); library(xgboost)

n_degerleri <- c(3, 72, 182)

## ---- Kaynak degerler: Bal ve ark. (2006), Tablo 1 (% KM) ----
maturity_stages <- c("erken", "olgun", "gec")
means <- list(
  erken = c(NDF = 46.14, ADF = 33.40, CP = 19.50, CT = 10.51),
  olgun = c(NDF = 49.27, ADF = 37.21, CP = 14.50, CT =  6.96),
  gec   = c(NDF = 55.71, ADF = 40.15, CP = 13.05, CT =  4.26)
)
sem_values  <- c(NDF = 0.448, ADF = 0.626, CP = 0.193, CT = 0.138)
n_per_stage <- 100
etiket <- c("Vejetatif", "\u00c7i\u00e7eklenme", "Ge\u00e7 olgunluk")
X_cols <- c("NDF", "ADF", "CP", "CT")

## ---- Veri uretimi (01_veri_uretimi.R ile ayni sira ve tohum) ----
veri_uret <- function(n_original) {
  set.seed(123)
  sd_values <- sem_values * sqrt(n_original)
  out <- do.call(rbind, lapply(maturity_stages, function(stage) {
    data.frame(
      NDF = rnorm(n_per_stage, means[[stage]]["NDF"], sd_values["NDF"]),
      ADF = rnorm(n_per_stage, means[[stage]]["ADF"], sd_values["ADF"]),
      CP  = rnorm(n_per_stage, means[[stage]]["CP"],  sd_values["CP"]),
      CT  = rnorm(n_per_stage, means[[stage]]["CT"],  sd_values["CT"]),
      Harvest_time = stage
    )
  }))
  out <- out[, c("Harvest_time", X_cols)]
  out$Evre <- factor(etiket[match(out$Harvest_time, maturity_stages)], levels = etiket)
  out
}

## ---- Model egitimi + tahmin (onceki betiklerle ayni hiperparametreler) ----
fit_predict <- function(model, train, test) {
  pp  <- preProcess(train[, X_cols], method = c("center", "scale"))
  xtr <- predict(pp, train[, X_cols]); xte <- predict(pp, test[, X_cols])
  lv  <- levels(train$Evre)
  if (model == "SVM") {
    pred <- predict(svm(x = xtr, y = train$Evre, kernel = "radial", cost = 1), xte)
  } else if (model == "RF") {
    pred <- predict(randomForest(x = train[, X_cols], y = train$Evre, ntree = 100), test[, X_cols])
  } else {
    k   <- length(lv)
    dtr <- xgb.DMatrix(as.matrix(xtr), label = as.integer(train$Evre) - 1)
    m   <- xgb.train(params = list(objective = "multi:softprob", num_class = k,
                                   max_depth = 6, eta = 0.3, gamma = 0,
                                   subsample = 1, colsample_bytree = 1),
                     data = dtr, nrounds = 100, verbose = 0)
    pr <- predict(m, xgb.DMatrix(as.matrix(xte)))
    if (is.null(dim(pr))) pr <- matrix(pr, ncol = k, byrow = TRUE)
    pred <- lv[max.col(pr, ties.method = "first")]
  }
  factor(as.character(pred), levels = lv)
}

## ---- Her n icin calistir ----
sonuc <- list()
for (n0 in n_degerleri) {
  df <- veri_uret(n0)
  write.csv(df[, c("Harvest_time", X_cols)], file.path("data", paste0("synthetic_data_n_", n0, ".csv")), row.names = FALSE)

  ihlal <- with(df, sum(NDF < 0 | ADF < 0 | CP < 0 | CT < 0 | ADF > NDF))

  set.seed(42)
  tr_idx <- createDataPartition(df$Evre, p = 0.8, list = FALSE)
  train <- df[tr_idx, ]; test <- df[-tr_idx, ]

  satir <- data.frame(n = n0,
                      SD_NDF = round(sem_values["NDF"] * sqrt(n0), 2),
                      SD_ADF = round(sem_values["ADF"] * sqrt(n0), 2),
                      SD_CP  = round(sem_values["CP"]  * sqrt(n0), 2),
                      SD_CT  = round(sem_values["CT"]  * sqrt(n0), 2),
                      Sinir_ihlali = ihlal, row.names = NULL)
  for (mdl in c("SVM", "RF", "XGBoost")) {
    set.seed(42)
    pred <- fit_predict(mdl, train, test)
    cm   <- confusionMatrix(pred, test$Evre)
    cat("\n===== n =", n0, "-", mdl, "=====\n"); print(cm$table)
    satir[[paste0(mdl, "_Dogruluk")]] <- round(unname(cm$overall["Accuracy"]), 3)
    satir[[paste0(mdl, "_Kappa")]]    <- round(unname(cm$overall["Kappa"]), 3)
  }
  sonuc[[as.character(n0)]] <- satir
}

sonuc <- do.call(rbind, sonuc)
cat("\n===== Duyarlilik analizi ozet tablosu =====\n")
print(sonuc, row.names = FALSE)
dir.create("results", showWarnings = FALSE)
write.csv(sonuc, "results/duyarlilik_analizi_n.csv", row.names = FALSE)
