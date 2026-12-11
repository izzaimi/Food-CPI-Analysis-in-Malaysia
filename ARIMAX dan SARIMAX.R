# Skrip 04: Objektif 3 (Bahagian 1) - Model ARIMAX dan SARIMAX
#
# Langkah:
#   1. Sediakan data model (pemboleh ubah eksogen bersela dari CCF)
#   2. Tetapkan pembahagian data 80:20, 75:25, 70:30
#   3. Bina ARIMAX dan SARIMAX bagi setiap pembahagian
#   4. Ujian diagnostik Ljung-Box ke atas residual
#   5. Ramalan bergulir 6 bulan ke depan pada set ujian
#   6. Kira RMSE, MAE, MAPE
#   7. Ramalan Januari - Jun 2026

library(tidyverse)
library(forecast)    # auto.arima(), Arima(), forecast()

dir.create("output", showWarnings = FALSE)

data <- read_csv("data_clean/all_data_bulanan_1998_2025.csv") %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

h <- 6   # jarak ramalan: 6 bulan ke depan

# 1. SEDIAKAN DATA MODEL: PEMBOLEH UBAH EKSOGEN BERSELA (DARI CCF)
# Sela dipilih berdasarkan CCF (sela signifikan terkuat >= 6 bulan):
sela_usd   <- 6
sela_brent <- 8
sela_fao   <- 11

data_model <- data %>%
  mutate(
    usdmyr_lag = lag(usdmyr_yoy, sela_usd),
    brent_lag  = lag(brent_yoy,  sela_brent),
    fao_lag    = lag(fao_yoy,    sela_fao)
  ) %>%
  filter(!is.na(fao_lag))   # 11 bulan pertama tiada nilai FAO bersela -> dibuang

# Data model bermula Disember 1998 (325 cerapan)
cat("Data model:", format(min(data_model$date)), "hingga", format(max(data_model$date)),
    "(", nrow(data_model), "cerapan )\n")

y <- ts(data_model$food_inflation,
        start = c(year(min(data_model$date)), month(min(data_model$date))),
        frequency = 12)
X <- as.matrix(data_model[, c("usdmyr_lag", "brent_lag", "fao_lag")])

# 2. PEMBAHAGIAN DATA
# Tarikh akhir set latihan dikira daripada 336 bulan asal (1998-2025)
pembahagian <- tibble(
  nisbah        = c("80:20", "75:25", "70:30"),
  akhir_latihan = as.Date(c("2020-05-01", "2018-12-01", "2017-07-01"))
) %>%
  mutate(
    n_latihan = map_int(akhir_latihan, ~ sum(data_model$date <= .x)),
    n_ujian   = nrow(data_model) - n_latihan,
    pusingan  = n_ujian - h + 1
  )

print(pembahagian)


# FUNGSI BANTUAN

# (a) Bina ARIMAX dan SARIMAX menggunakan set latihan
bina_model <- function(n_latihan) {
  y_latih <- window(y, end = time(y)[n_latihan])
  X_latih <- X[1:n_latihan, , drop = FALSE]
  
  # ARIMAX: auto.arima pilih p dan q (d = 0 kerana semua siri pegun)
  arimax <- auto.arima(y_latih, xreg = X_latih, d = 0, seasonal = FALSE,
                       stepwise = FALSE, approximation = FALSE)
  
  # SARIMAX: ARIMAX terbaik + komponen bermusim (s = 12).
  # Tiga calon komponen bermusim diuji, yang AIC paling rendah dipilih.
  ord      <- arimaorder(arimax)
  ada_min  <- "intercept" %in% names(coef(arimax))
  calon    <- list(c(1, 0, 0), c(0, 0, 1), c(1, 0, 1))
  calon_fit <- map(calon, function(s) {
    tryCatch(
      Arima(y_latih, order = ord[1:3],
            seasonal = list(order = s, period = 12),
            xreg = X_latih, include.mean = ada_min),
      error = function(e) NULL
    )
  })
  calon_fit <- compact(calon_fit)
  sarimax   <- calon_fit[[which.min(map_dbl(calon_fit, AIC))]]
  
  list(ARIMAX = arimax, SARIMAX = sarimax)
}

# (b) Ujian Ljung-Box: H0 = residual rawak (tiada autokorelasi)
#     p > 0.05 -> residual rawak -> model memadai
ljung_box <- function(model) {
  bil_param <- sum(arimaorder(model)[c(1, 3)])
  if (length(arimaorder(model)) > 3) bil_param <- bil_param + sum(arimaorder(model)[c(4, 6)])
  Box.test(residuals(model), lag = 24, type = "Ljung-Box", fitdf = bil_param)
}

# (c) Ramalan bergulir 6 bulan ke depan
#     Parameter model TIDAK dianggar semula; model hanya dikemas kini
#     dengan data sebenar terbaru pada setiap pusingan.
ramalan_bergulir <- function(model, n_latihan) {
  n <- length(y)
  map_dfr(0:(n - n_latihan - h), function(i) {
    akhir   <- n_latihan + i
    y_i     <- window(y, end = time(y)[akhir])
    X_i     <- X[1:akhir, , drop = FALSE]
    X_depan <- X[(akhir + 1):(akhir + h), , drop = FALSE]
    
    model_i <- Arima(y_i, xreg = X_i, model = model)
    fc      <- forecast(model_i, h = h, xreg = X_depan)
    
    tibble(
      asal    = data_model$date[akhir],
      jarak   = 1:h,
      date    = data_model$date[(akhir + 1):(akhir + h)],
      sebenar = as.numeric(y[(akhir + 1):(akhir + h)]),
      ramalan = as.numeric(fc$mean)
    )
  })
}

# (d) Metrik penilaian
kira_metrik <- function(df) {
  df %>% summarise(
    RMSE = sqrt(mean((sebenar - ramalan)^2)),
    MAE  = mean(abs(sebenar - ramalan)),
    MAPE = mean(abs((sebenar - ramalan) / sebenar)) * 100,
    bil_ramalan = n(),
    .groups = "drop"
  )
}

# 3 & 4. BINA MODEL + UJIAN LJUNG-BOX BAGI SETIAP PEMBAHAGIAN

semua_model <- map(pembahagian$n_latihan, bina_model)
names(semua_model) <- pembahagian$nisbah

jadual_model <- imap_dfr(semua_model, function(senarai, nisbah) {
  imap_dfr(senarai, function(m, nama) {
    lb <- ljung_box(m)
    tibble(
      nisbah     = nisbah,
      model      = nama,
      spesifikasi = as.character(m),
      AIC        = round(AIC(m), 2),
      ljung_box_p = round(lb$p.value, 4),
      residual    = if_else(lb$p.value > 0.05, "Rawak (memadai)", "Ada autokorelasi")
    )
  })
})

print(jadual_model, width = Inf)
write_csv(jadual_model, "output/jadual_8_spesifikasi_model.csv")

# Pekali model bagi pembahagian 80:20 (untuk dilaporkan)
cat("\n===== Pekali ARIMAX (80:20) =====\n");  print(semua_model[["80:20"]]$ARIMAX)
cat("\n===== Pekali SARIMAX (80:20) =====\n"); print(semua_model[["80:20"]]$SARIMAX)


# 5. RAMALAN BERGULIR PADA SET UJIAN
hasil_bergulir <- pmap_dfr(pembahagian, function(nisbah, n_latihan, ...) {
  imap_dfr(semua_model[[nisbah]], function(m, nama) {
    ramalan_bergulir(m, n_latihan) %>%
      mutate(nisbah = nisbah, model = nama)
  })
})

write_csv(hasil_bergulir, "output/ramalan_bergulir_arimax_sarimax.csv")


# 6. METRIK PENILAIAN
# 6a. Keseluruhan (semua jarak 1-6 bulan)
metrik_keseluruhan <- hasil_bergulir %>%
  group_by(nisbah, model) %>%
  kira_metrik() %>%
  mutate(across(c(RMSE, MAE, MAPE), ~ round(.x, 3)))

print(metrik_keseluruhan)
write_csv(metrik_keseluruhan, "output/jadual_9_metrik_arimax_sarimax.csv")

# 6a(ii). CARA 1: Pilih nisbah terbaik bagi setiap model (RMSE paling rendah),
#         kemudian bandingkan prestasi terbaik setiap model
nisbah_terbaik <- metrik_keseluruhan %>%
  group_by(model) %>%
  slice_min(RMSE, n = 1) %>%
  ungroup() %>%
  arrange(RMSE)

print(nisbah_terbaik)
write_csv(nisbah_terbaik, "output/jadual_9b_nisbah_terbaik.csv")

# 6a(iii). CARA 2: Model terbaik merentas ketiga-tiga nisbah
#   - kedudukan       : 1 = terbaik dalam nisbah tersebut (RMSE paling rendah)
#   - purata_kedudukan: purata kedudukan merentas 3 nisbah (lebih kecil = lebih baik)
#   - bil_menang      : berapa kali model menjadi terbaik
model_merentas <- metrik_keseluruhan %>%
  group_by(nisbah) %>%
  mutate(kedudukan = rank(RMSE)) %>%
  group_by(model) %>%
  summarise(
    purata_kedudukan = mean(kedudukan),
    purata_RMSE      = round(mean(RMSE), 3),
    purata_MAE       = round(mean(MAE), 3),
    purata_MAPE      = round(mean(MAPE), 3),
    bil_menang       = sum(kedudukan == 1),
    .groups = "drop"
  ) %>%
  arrange(purata_kedudukan, purata_RMSE)

print(model_merentas)
write_csv(model_merentas, "output/jadual_9c_model_merentas_nisbah.csv")

# Nota: Buat masa ini hanya ARIMAX & SARIMAX. Perbandingan akhir dengan
#       LSTM multivariat akan dibuat selepas skrip LSTM siap.

# 6b. Mengikut jarak ramalan (1, 2, ..., 6 bulan ke depan)
metrik_ikut_jarak <- hasil_bergulir %>%
  group_by(nisbah, model, jarak) %>%
  kira_metrik() %>%
  mutate(across(c(RMSE, MAE, MAPE), ~ round(.x, 3)))

print(metrik_ikut_jarak, n = 36)
write_csv(metrik_ikut_jarak, "output/jadual_10_metrik_ikut_jarak.csv")

# 6c. Rajah: nilai sebenar vs ramalan 1 bulan & 6 bulan ke depan (80:20)
data_rajah <- hasil_bergulir %>%
  filter(nisbah == "80:20", jarak %in% c(1, 6)) %>%
  mutate(jarak = paste(jarak, "bulan ke depan"))

rajah_ramalan <- ggplot(data_rajah, aes(date)) +
  geom_line(aes(y = sebenar, colour = "Sebenar"), linewidth = 0.7) +
  geom_line(aes(y = ramalan, colour = "Ramalan"), linewidth = 0.6, linetype = "dashed") +
  facet_grid(model ~ jarak, axes = "all") +
  scale_colour_manual(values = c(Sebenar = "grey20", Ramalan = "#2a6fdb"), name = NULL) +
  labs(
    title = "Ramalan bergulir ARIMAX dan SARIMAX pada set ujian (80:20)",
    x = "Tahun", y = "Inflasi makanan YoY (%)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    axis.line        = element_line(colour = "grey30", linewidth = 0.4),
    plot.title       = element_text(face = "bold"),
    strip.text       = element_text(face = "bold"),
    legend.position  = "top"
  )

rajah_ramalan
ggsave("output/rajah_9_ramalan_arimax_sarimax.png", rajah_ramalan,
       width = 10, height = 6, dpi = 300, bg = "white")


# ---------------------------------------------------------------------
# 7. RAMALAN JANUARI - JUN 2026
# ---------------------------------------------------------------------
# Model dianggar semula menggunakan SEMUA data (Dis 1998 - Dis 2025),
# dengan spesifikasi model dari pembahagian 80:20.
# Nilai eksogen bersela untuk 2026 sudah tersedia (sela >= 6 bulan).
nilai_sela <- function(lajur, tarikh, sela) {
  data[[lajur]][match(tarikh %m-% months(sela), data$date)]
}

tarikh_2026 <- seq(as.Date("2026-01-01"), by = "month", length.out = h)
X_2026 <- cbind(
  usdmyr_lag = nilai_sela("usdmyr_yoy", tarikh_2026, sela_usd),
  brent_lag  = nilai_sela("brent_yoy",  tarikh_2026, sela_brent),
  fao_lag    = nilai_sela("fao_yoy",    tarikh_2026, sela_fao)
)

ramalan_2026 <- imap_dfr(semua_model[["80:20"]], function(m, nama) {
  m_penuh <- Arima(y, order = arimaorder(m)[1:3],         # spesifikasi sama, data penuh
                   seasonal = list(order = if (length(arimaorder(m)) > 3) arimaorder(m)[4:6] else c(0, 0, 0),
                                   period = 12),
                   xreg = X, include.mean = "intercept" %in% names(coef(m)))
  fc <- forecast(m_penuh, h = h, xreg = X_2026)
  tibble(
    model   = nama,
    date    = tarikh_2026,
    ramalan = round(as.numeric(fc$mean), 2),
    bawah95 = round(as.numeric(fc$lower[, "95%"]), 2),
    atas95  = round(as.numeric(fc$upper[, "95%"]), 2)
  )
})

print(ramalan_2026)
write_csv(ramalan_2026, "output/jadual_11_ramalan_2026_arimax_sarimax.csv")

cat("\nSiap! Semua hasil ARIMAX dan SARIMAX disimpan dalam folder output/\n")