# Skrip 05: Objektif 3 (Bahagian 2) - LSTM multivariat + perbandingan akhir

# Langkah:
#   1. Sediakan data (4 pemboleh ubah YoY, look-back window 12 bulan)
#   2. Pembahagian data 80:20, 75:25, 70:30 (sama seperti skrip 04)
#   3. Latih LSTM multivariat bagi setiap pembahagian
#   4. Ramalan bergulir 6 bulan ke depan pada set ujian (titik asal sama
#      seperti ARIMAX & SARIMAX)
#   5. Ramalan Januari - Jun 2026
#   6. PERBANDINGAN AKHIR: ARIMAX vs SARIMAX vs LSTM multivariat
#
library(tidyverse)
library(keras3)

dir.create("output", showWarnings = FALSE)

data <- read_csv("data_clean/all_data_bulanan_1998_2025.csv") %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# Input LSTM: 4 pemboleh ubah (semua YoY). Lajur pertama = sasaran.
pemboleh_ubah <- c("food_inflation", "usdmyr_yoy", "brent_yoy", "fao_yoy")
mat     <- as.matrix(data[, pemboleh_ubah])
tarikh  <- data$date
n       <- nrow(mat)

h          <- 6    # ramal 6 bulan ke depan
look_back  <- 12   # LSTM lihat 12 bulan ke belakang (berdasarkan CCF: kesan FAO ~11 bulan)
n_ulangan  <- 5    # LSTM dilatih 5 kali (seed berbeza) dan ramalan dipuratakan

# Hiperparameter LSTM
unit_lstm  <- 32
kadar_drop <- 0.2
max_epoch  <- 300
saiz_batch <- 16
sabar      <- 20   # early stopping: berhenti jika val_loss tidak baik selama 20 epoch

# Pembahagian (tarikh akhir latihan sama seperti skrip 04)
pembahagian <- tibble(
  nisbah        = c("80:20", "75:25", "70:30"),
  akhir_latihan = as.Date(c("2020-05-01", "2018-12-01", "2017-07-01"))
) %>%
  mutate(n_latihan = map_int(akhir_latihan, ~ sum(tarikh <= .x)))

print(pembahagian)

# FUNGSI BANTUAN

# (a) Penskalaan Min-Max. Parameter (min, max) dikira daripada data
#     LATIHAN sahaja untuk mengelakkan kebocoran data.
skala_minmax <- function(mat, baris_latihan) {
  mn <- apply(mat[baris_latihan, , drop = FALSE], 2, min)
  mx <- apply(mat[baris_latihan, , drop = FALSE], 2, max)
  list(
    data = sweep(sweep(mat, 2, mn, "-"), 2, mx - mn, "/"),
    min  = mn,
    max  = mx
  )
}
songsang_y <- function(y_skala, skala) {
  y_skala * (skala$max[1] - skala$min[1]) + skala$min[1]
}

# (b) Bina sampel: setiap sampel = 12 bulan input (4 pemboleh ubah)
#     -> 6 bulan sasaran seterusnya (inflasi makanan)
#     'asal' = indeks bulan terakhir dalam tetingkap input
bina_sampel <- function(mat_skala, asal) {
  x <- array(NA_real_, dim = c(length(asal), look_back, ncol(mat_skala)))
  y <- matrix(NA_real_, nrow = length(asal), ncol = h)
  for (k in seq_along(asal)) {
    t <- asal[k]
    x[k, , ] <- mat_skala[(t - look_back + 1):t, ]
    if (t + h <= nrow(mat_skala)) y[k, ] <- mat_skala[(t + 1):(t + h), 1]
  }
  list(x = x, y = y)
}

# (c) Bina dan latih satu model LSTM multivariat
latih_lstm <- function(x, y, seed) {
  set_random_seed(seed)
  model <- keras_model_sequential(input_shape = c(look_back, dim(x)[3])) |>
    layer_lstm(units = unit_lstm) |>
    layer_dropout(rate = kadar_drop) |>
    layer_dense(units = h)
  
  model |> compile(optimizer = optimizer_adam(learning_rate = 0.001), loss = "mse")
  
  sejarah <- model |> fit(
    x, y,
    epochs = max_epoch,
    batch_size = saiz_batch,
    validation_split = 0.2,    # 20% terakhir sampel latihan = set validasi
    callbacks = list(callback_early_stopping(monitor = "val_loss", patience = sabar,
                                             restore_best_weights = TRUE)),
    verbose = 0
  )
  list(model = model, sejarah = sejarah)
}

# (d) Metrik penilaian (sama seperti skrip 04)
kira_metrik <- function(df) {
  df %>% summarise(
    RMSE = sqrt(mean((sebenar - ramalan)^2)),
    MAE  = mean(abs(sebenar - ramalan)),
    MAPE = mean(abs((sebenar - ramalan) / sebenar)) * 100,
    bil_ramalan = n(),
    .groups = "drop"
  )
}

# 3 & 4. LATIH LSTM + RAMALAN BERGULIR BAGI SETIAP PEMBAHAGIAN
sejarah_latihan <- list()

hasil_lstm <- pmap_dfr(pembahagian, function(nisbah, akhir_latihan, n_latihan) {
  cat("\n=== LSTM multivariat:", nisbah, "===\n")
  
  skala <- skala_minmax(mat, 1:n_latihan)
  
  # Sampel latihan: sasaran (6 bulan) mesti berada dalam tempoh latihan
  asal_latihan <- look_back:(n_latihan - h)
  latih        <- bina_sampel(skala$data, asal_latihan)
  
  # Titik asal ramalan bergulir (sama seperti ARIMAX & SARIMAX)
  asal_ujian <- n_latihan:(n - h)
  uji        <- bina_sampel(skala$data, asal_ujian)
  
  # Latih n_ulangan kali, puratakan ramalan
  ramalan_semua <- map(1:n_ulangan, function(s) {
    hasil <- latih_lstm(latih$x, latih$y, seed = s)
    if (s == 1) sejarah_latihan[[nisbah]] <<- hasil$sejarah
    cat("  Ulangan", s, "- epoch:", length(hasil$sejarah$metrics$loss), "\n")
    predict(hasil$model, uji$x, verbose = 0)
  })
  ramalan_purata <- Reduce(`+`, ramalan_semua) / n_ulangan
  ramalan_asal   <- songsang_y(ramalan_purata, skala)
  
  # Susun dalam format yang sama seperti skrip 04
  map_dfr(seq_along(asal_ujian), function(k) {
    t <- asal_ujian[k]
    tibble(
      asal    = tarikh[t],
      jarak   = 1:h,
      date    = tarikh[(t + 1):(t + h)],
      sebenar = mat[(t + 1):(t + h), 1],
      ramalan = ramalan_asal[k, ]
    )
  }) %>%
    mutate(nisbah = nisbah, model = "LSTM multivariat")
})

write_csv(hasil_lstm, "output/ramalan_bergulir_lstm.csv")

# Lengkung kehilangan (loss) latihan vs validasi - semak overfitting (80:20)
data_loss <- tibble(
  epoch     = seq_along(sejarah_latihan[["80:20"]]$metrics$loss),
  Latihan   = sejarah_latihan[["80:20"]]$metrics$loss,
  Validasi  = sejarah_latihan[["80:20"]]$metrics$val_loss
) %>%
  pivot_longer(-epoch, names_to = "set", values_to = "loss")

rajah_loss <- ggplot(data_loss, aes(epoch, loss, colour = set)) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = c(Latihan = "#2a6fdb", Validasi = "#c0392b"), name = NULL) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.02))) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Lengkung kehilangan LSTM multivariat (80:20)",
       x = "Epoch", y = "Kehilangan (MSE, data berskala)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        axis.line  = element_line(colour = "grey30", linewidth = 0.4),
        axis.ticks = element_line(colour = "grey30", linewidth = 0.4),
        plot.title = element_text(face = "bold"),
        legend.position = "top")

rajah_loss
ggsave("output/rajah_10_loss_lstm.png", rajah_loss, width = 8, height = 4.5, dpi = 300, bg = "white")

# 5. RAMALAN JANUARI - JUN 2026
# LSTM dilatih semula menggunakan SEMUA data (1998 - 2025), kemudian
# meramal 6 bulan selepas Disember 2025 menggunakan 12 bulan terakhir.
skala_penuh <- skala_minmax(mat, 1:n)
latih_penuh <- bina_sampel(skala_penuh$data, look_back:(n - h))
input_akhir <- bina_sampel(skala_penuh$data, n)$x

ramalan_2026_semua <- map(1:n_ulangan, function(s) {
  hasil <- latih_lstm(latih_penuh$x, latih_penuh$y, seed = s)
  predict(hasil$model, input_akhir, verbose = 0)
})
ramalan_2026_lstm <- tibble(
  model   = "LSTM multivariat",
  date    = seq(as.Date("2026-01-01"), by = "month", length.out = h),
  ramalan = round(as.numeric(songsang_y(Reduce(`+`, ramalan_2026_semua) / n_ulangan, skala_penuh)), 2)
)

print(ramalan_2026_lstm)
write_csv(ramalan_2026_lstm, "output/jadual_12_ramalan_2026_lstm.csv")


# 6. PERBANDINGAN AKHIR: ARIMAX vs SARIMAX vs LSTM MULTIVARIAT
hasil_arima <- read_csv("output/ramalan_bergulir_arimax_sarimax.csv",
                        col_types = cols(nisbah = col_character())) %>%
  mutate(across(c(asal, date), as.Date))

hasil_semua <- bind_rows(hasil_arima, hasil_lstm) %>%
  mutate(model = factor(model, levels = c("ARIMAX", "SARIMAX", "LSTM multivariat")))

# Semakan: ketiga-tiga model mesti ada bilangan ramalan yang sama
hasil_semua %>% count(nisbah, model) %>% print()

# 6a. Metrik keseluruhan
metrik_akhir <- hasil_semua %>%
  group_by(nisbah, model) %>%
  kira_metrik() %>%
  mutate(across(c(RMSE, MAE, MAPE), ~ round(.x, 3)))

print(metrik_akhir)
write_csv(metrik_akhir, "output/jadual_13_metrik_akhir.csv")

# 6b. CARA 1: Nisbah terbaik bagi setiap model, kemudian bandingkan
nisbah_terbaik_akhir <- metrik_akhir %>%
  group_by(model) %>%
  slice_min(RMSE, n = 1) %>%
  ungroup() %>%
  arrange(RMSE)

print(nisbah_terbaik_akhir)
write_csv(nisbah_terbaik_akhir, "output/jadual_14_cara1_nisbah_terbaik.csv")

# 6c. CARA 2: Model terbaik merentas ketiga-tiga nisbah
model_merentas_akhir <- metrik_akhir %>%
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

print(model_merentas_akhir)
write_csv(model_merentas_akhir, "output/jadual_15_cara2_merentas_nisbah.csv")

# 6d. Metrik mengikut jarak ramalan
metrik_jarak_akhir <- hasil_semua %>%
  group_by(nisbah, model, jarak) %>%
  kira_metrik() %>%
  mutate(across(c(RMSE, MAE, MAPE), ~ round(.x, 3)))

write_csv(metrik_jarak_akhir, "output/jadual_16_metrik_jarak_akhir.csv")

tema_rajah <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        axis.line  = element_line(colour = "grey30", linewidth = 0.4),
        axis.ticks = element_line(colour = "grey30", linewidth = 0.4),
        plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"),
        legend.position = "top")

warna_model <- c("ARIMAX" = "#2a6fdb", "SARIMAX" = "#e67e22", "LSTM multivariat" = "#27ae60")

rajah_jarak <- ggplot(metrik_jarak_akhir, aes(jarak, RMSE, colour = model)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~ nisbah, nrow = 1, axes = "all") +
  scale_x_continuous(breaks = 1:h) +
  scale_colour_manual(values = warna_model, name = NULL) +
  labs(title = "RMSE mengikut jarak ramalan",
       x = "Jarak ramalan (bulan ke depan)", y = "RMSE") +
  tema_rajah

rajah_jarak
ggsave("output/rajah_11_rmse_ikut_jarak.png", rajah_jarak, width = 10, height = 4, dpi = 300, bg = "white")

# 6e. Rajah: sebenar vs ramalan 6 bulan ke depan, ketiga-tiga model (80:20)
data_rajah <- hasil_semua %>% filter(nisbah == "80:20", jarak == 6)

rajah_banding <- ggplot(data_rajah, aes(date)) +
  geom_line(aes(y = sebenar, colour = "Sebenar"), linewidth = 0.7) +
  geom_line(aes(y = ramalan, colour = "Ramalan"), linewidth = 0.6, linetype = "dashed") +
  facet_wrap(~ model, ncol = 1, axes = "all") +
  scale_colour_manual(values = c(Sebenar = "grey20", Ramalan = "#2a6fdb"), name = NULL) +
  labs(title = "Ramalan 6 bulan ke depan pada set ujian (80:20)",
       x = "Tahun", y = "Inflasi makanan YoY (%)") +
  tema_rajah

rajah_banding
ggsave("output/rajah_12_banding_ramalan.png", rajah_banding, width = 9, height = 8, dpi = 300, bg = "white")

# 6f. Ramalan 2026 ketiga-tiga model dalam satu jadual
ramalan_2026_semua_model <- read_csv("output/jadual_11_ramalan_2026_arimax_sarimax.csv") %>%
  select(model, date, ramalan) %>%
  mutate(date = as.Date(date)) %>%
  bind_rows(ramalan_2026_lstm) %>%
  pivot_wider(names_from = model, values_from = ramalan)

print(ramalan_2026_semua_model)
write_csv(ramalan_2026_semua_model, "output/jadual_17_ramalan_2026_semua.csv")

cat("\nSiap! Hasil LSTM multivariat dan perbandingan akhir disimpan dalam folder output/\n")