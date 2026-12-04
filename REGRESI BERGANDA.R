library(readxl)
library(lmtest)
library(car)

# Baca data jika belum dibaca
data <- read_excel(
  file.choose(),
  sheet = "Data_Regresi"
)

# Model regresi dengan transformasi log pada HIV
model_log <- lm(
  log(Y_HIV_Terlapor) ~
    X_Tes_HIV_per100rb +
    X_Sifilis_Bumil_Positif_Persen +
    X_Kemiskinan_Persen,
  data = data
)

# Hasil regresi
summary(model_log)

# Uji normalitas residual
shapiro.test(residuals(model_log))

# Uji heteroskedastisitas
bptest(model_log)

# Uji spesifikasi model
resettest(model_log)

# Uji multikolinearitas
vif(model_log)

library(lmtest)

dwtest(model_log)

# Grafik diagnostik
par(mfrow = c(2, 2))
plot(model_log)
par(mfrow = c(1, 1))




```r
# ==========================================
# 9. BOXPLOT UNTUK MELIHAT OUTLIER
# ==========================================

# Boxplot variabel HIV dalam skala asli
boxplot(
  data$Y_HIV_Terlapor,
  main = "Boxplot Jumlah Kasus HIV Terlapor",
  ylab = "Jumlah Kasus HIV",
  col = "lightblue"
)

# Boxplot variabel HIV setelah transformasi log
boxplot(
  log(data$Y_HIV_Terlapor),
  main = "Boxplot Log Jumlah Kasus HIV",
  ylab = "Log(Jumlah Kasus HIV)",
  col = "lightgreen"
)

# Boxplot jumlah tes HIV
boxplot(
  data$X_Tes_HIV_per100rb,
  main = "Boxplot Jumlah Tes HIV",
  ylab = "Tes HIV per 100.000 Penduduk",
  col = "lightpink"
)

# Boxplot persentase ibu hamil positif sifilis
boxplot(
  data$X_Sifilis_Bumil_Positif_Persen,
  main = "Boxplot Persentase Sifilis pada Ibu Hamil",
  ylab = "Persentase (%)",
  col = "lightyellow"
)

# Boxplot persentase kemiskinan
boxplot(
  data$X_Kemiskinan_Persen,
  main = "Boxplot Persentase Kemiskinan",
  ylab = "Persentase (%)",
  col = "lightgray"
)


# ==========================================
# 10. MENAMPILKAN NILAI OUTLIER
# ==========================================

cat("Outlier jumlah kasus HIV:\n")
print(boxplot.stats(data$Y_HIV_Terlapor)$out)

cat("Outlier log jumlah kasus HIV:\n")
print(boxplot.stats(log(data$Y_HIV_Terlapor))$out)

cat("Outlier jumlah tes HIV:\n")
print(boxplot.stats(data$X_Tes_HIV_per100rb)$out)

cat("Outlier persentase sifilis:\n")
print(boxplot.stats(data$X_Sifilis_Bumil_Positif_Persen)$out)

cat("Outlier persentase kemiskinan:\n")
print(boxplot.stats(data$X_Kemiskinan_Persen)$out)
```