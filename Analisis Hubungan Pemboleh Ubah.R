# Skrip 03: Objektif 2 - Hubungan linear dan kesan sela masa
# Objektif 2: Mengenal pasti hubungan linear dan kesan sela masa antara
#             USD/MYR, harga minyak Brent dan Indeks Harga Makanan FAO
#             dengan inflasi harga makanan di Malaysia.
#
# Susunan:
#   1. Ujian kepegunan (ADF)
#   2. Semakan andaian korelasi Pearson (linear, normal, nilai ekstrem)
#   3. Korelasi Pearson (+ Spearman sebagai semakan)
#   4. Cross-Correlation Function (CCF)

library(tidyverse)
library(tseries)     # adf.test()
library(scales)

dir.create("output", showWarnings = FALSE)

data <- read_csv("data_clean/all_data_bulanan_1998_2025.csv") %>%
  mutate(date = as.Date(date))

pemboleh_ubah <- c(
  "Inflasi makanan" = "food_inflation",
  "USD/MYR"         = "usdmyr_yoy",
  "Brent"           = "brent_yoy",
  "FAO"             = "fao_yoy"
)
luaran <- pemboleh_ubah[-1]   # tiga pemboleh ubah luaran sahaja

# Gaya rajah (sama seperti skrip 02)
warna_utama <- "#2a6fdb"
tema_fyp <- theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
    axis.line        = element_line(colour = "grey30", linewidth = 0.4),
    axis.ticks       = element_line(colour = "grey30", linewidth = 0.4),
    plot.title       = element_text(face = "bold"),
    plot.caption     = element_text(colour = "grey40", hjust = 0),
    strip.text       = element_text(face = "bold")
  )

simpan <- function(plot, nama, w = 8, h = 4.5) {
  ggsave(file.path("output", nama), plot, width = w, height = h, dpi = 300, bg = "white")
}

# 1. UJIAN KEPEGUNAN (ADF)
#   H0: siri mempunyai punca unit (TIDAK pegun)
#   p < 0.05 -> tolak H0 -> siri pegun
jadual_adf <- imap_dfr(pemboleh_ubah, function(lajur, nama) {
  ujian <- adf.test(data[[lajur]])
  tibble(
    siri      = paste(nama, "(YoY)"),
    statistik = round(unname(ujian$statistic), 3),
    sela      = unname(ujian$parameter),
    nilai_p   = round(ujian$p.value, 4),
    keputusan = if_else(ujian$p.value < 0.05, "Pegun", "Tidak pegun")
  )
})

print(jadual_adf)
write_csv(jadual_adf, "output/jadual_3_ujian_adf.csv")
# Nota: amaran "p-value smaller than printed p-value" bermaksud p < 0.01. Itu normal.

# 2. SEMAKAN ANDAIAN KORELASI PEARSON
# 2a. Kelinearan & nilai ekstrem: scatter plot setiap pemboleh ubah luaran
#     lawan inflasi makanan (garis merah putus-putus = garis lurus terbaik)

data_scatter <- data %>%
  select(food_inflation, all_of(unname(luaran))) %>%
  pivot_longer(-food_inflation, names_to = "lajur", values_to = "nilai_x") %>%
  mutate(pemboleh_ubah = factor(names(luaran)[match(lajur, luaran)], levels = names(luaran)))

rajah_scatter <- ggplot(data_scatter, aes(nilai_x, food_inflation)) +
  geom_point(colour = warna_utama, alpha = 0.5, size = 1.3) +
  geom_smooth(method = "lm", se = FALSE, colour = "#c0392b",
              linetype = "dashed", linewidth = 0.7) +
  facet_wrap(~ pemboleh_ubah, scales = "free_x", nrow = 1, axes = "all") +  
  labs(
    title   = "Hubungan antara pemboleh ubah luaran dengan inflasi harga makanan",
    x       = "Perubahan tahunan pemboleh ubah luaran, YoY (%)",
    y       = "Inflasi makanan YoY (%)",
    caption = "Garis putus-putus: garis lurus terbaik (regresi linear)."
  ) +
  tema_fyp

rajah_scatter
simpan(rajah_scatter, "rajah_5_scatter.png", w = 10, h = 4)

# 2b. Taburan normal: histogram + plot Q-Q + ujian Shapiro-Wilk
data_panjang <- data %>%
  select(all_of(unname(pemboleh_ubah))) %>%
  pivot_longer(everything(), names_to = "lajur", values_to = "nilai") %>%
  mutate(pemboleh_ubah = factor(names(pemboleh_ubah)[match(lajur, pemboleh_ubah)],
                                levels = names(pemboleh_ubah)))

rajah_hist <- ggplot(data_panjang, aes(nilai)) +
  geom_histogram(bins = 30, fill = "#dbe7fb", colour = warna_utama, linewidth = 0.3) +
  facet_wrap(~ pemboleh_ubah, scales = "free", nrow = 1) +
  labs(title = "Histogram setiap pemboleh ubah (YoY)", x = "Nilai YoY (%)", y = "Kekerapan") +
  tema_fyp

rajah_hist
simpan(rajah_hist, "rajah_6_histogram.png", w = 10, h = 3.5)

rajah_qq <- ggplot(data_panjang, aes(sample = nilai)) +
  stat_qq(colour = warna_utama, size = 0.9, alpha = 0.6) +
  stat_qq_line(colour = "#c0392b", linetype = "dashed") +
  facet_wrap(~ pemboleh_ubah, scales = "free", nrow = 1) +
  labs(
    title   = "Plot Q-Q setiap pemboleh ubah (YoY)",
    x       = "Kuantil teori (taburan normal)",
    y       = "Kuantil data",
    caption = "Jika titik mengikut garis putus-putus, data menghampiri taburan normal."
  ) +
  tema_fyp

rajah_qq
simpan(rajah_qq, "rajah_7_qq.png", w = 10, h = 3.5)

#   Shapiro-Wilk  H0: data bertaburan normal
#   p < 0.05 -> tolak H0 -> data TIDAK normal
jadual_normal <- imap_dfr(pemboleh_ubah, function(lajur, nama) {
  ujian <- shapiro.test(data[[lajur]])
  tibble(
    siri      = paste(nama, "(YoY)"),
    W         = round(unname(ujian$statistic), 3),
    nilai_p   = signif(ujian$p.value, 3),
    keputusan = if_else(ujian$p.value < 0.05, "Tidak normal", "Normal")
  )
})

print(jadual_normal)
write_csv(jadual_normal, "output/jadual_4_shapiro_wilk.csv")

# 3. KORELASI PEARSON (+ SPEARMAN SEBAGAI SEMAKAN)
#   Pearson  : mengukur hubungan linear (andaikan taburan normal)
#   Spearman : berasaskan pangkat, tidak perlukan andaian normal
#   Jika kedua-duanya memberi arah & kekuatan yang serupa -> dapatan lebih kukuh
tahap_kekuatan <- function(r) {
  case_when(
    abs(r) >= 0.7 ~ "Kuat",
    abs(r) >= 0.4 ~ "Sederhana",
    abs(r) >= 0.1 ~ "Lemah",
    TRUE          ~ "Sangat lemah / tiada"
  )
}

jadual_korelasi <- imap_dfr(luaran, function(lajur, nama) {
  p <- cor.test(data[[lajur]], data$food_inflation, method = "pearson")
  s <- cor.test(data[[lajur]], data$food_inflation, method = "spearman", exact = FALSE)
  tibble(
    pemboleh_ubah = paste(nama, "(YoY)"),
    pearson_r     = round(unname(p$estimate), 3),
    pearson_p     = signif(p$p.value, 3),
    arah          = if_else(p$estimate > 0, "Positif", "Negatif"),
    kekuatan      = tahap_kekuatan(p$estimate),
    spearman_rho  = round(unname(s$estimate), 3),
    spearman_p    = signif(s$p.value, 3)
  )
})

print(jadual_korelasi)
write_csv(jadual_korelasi, "output/jadual_5_korelasi.csv")

# 4. CROSS-CORRELATION FUNCTION (CCF)
# Untuk setiap sela k = 0, 1, ..., 12 bulan, kira korelasi antara
#   inflasi makanan pada bulan t  dan  pemboleh ubah luaran pada bulan t - k
# (iaitu pemboleh ubah luaran k bulan SEBELUMNYA).
# Had signifikan 95% = +/- 1.96 / sqrt(n)
sela_maks <- 12
n         <- nrow(data)
had       <- 1.96 / sqrt(n)

jadual_ccf <- imap_dfr(luaran, function(lajur, nama) {
  map_dfr(0:sela_maks, function(k) {
    x_sela <- dplyr::lag(data[[lajur]], k)   # nilai k bulan sebelumnya
    tibble(
      pemboleh_ubah = nama,
      sela          = k,
      r             = cor(x_sela, data$food_inflation, use = "complete.obs")
    )
  })
}) %>%
  mutate(
    pemboleh_ubah = factor(pemboleh_ubah, levels = names(luaran)),
    signifikan    = abs(r) > had
  )

rajah_ccf <- ggplot(jadual_ccf, aes(sela, r)) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
  geom_hline(yintercept = c(-had, had), colour = "#c0392b",
             linetype = "dashed", linewidth = 0.5) +
  geom_col(aes(fill = signifikan), width = 0.6) +
  scale_fill_manual(values = c(`TRUE` = warna_utama, `FALSE` = "grey75"),
                    labels = c(`TRUE` = "Signifikan", `FALSE` = "Tidak signifikan"),
                    name = NULL) +
  scale_x_continuous(breaks = 0:sela_maks) +
  facet_wrap(~ pemboleh_ubah, nrow = 1, axes = "all") +   # paksi-y pada setiap panel
  labs(
    title   = "Cross-Correlation Function (CCF) dengan inflasi harga makanan",
    x       = "Sela (bulan sebelumnya)",
    y       = "Korelasi (r)",
    caption = sprintf("Garis merah putus-putus: had signifikan 95%% (±%.3f).", had)
  ) +
  tema_fyp +
  theme(axis.line.x = element_blank(), axis.ticks.x = element_blank(),
        legend.position = "top")

rajah_ccf
simpan(rajah_ccf, "rajah_8_ccf.png", w = 10, h = 4)

# Jadual penuh CCF (untuk lampiran)
jadual_ccf_lebar <- jadual_ccf %>%
  mutate(r = round(r, 3)) %>%
  select(pemboleh_ubah, sela, r) %>%
  pivot_wider(names_from = pemboleh_ubah, values_from = r)
print(jadual_ccf_lebar, n = 13)
write_csv(jadual_ccf_lebar, "output/jadual_6_ccf_penuh.csv")

# Ringkasan: sela dengan korelasi paling kuat bagi setiap pemboleh ubah,
# dan sela paling kuat dalam julat >= 6 bulan (penting untuk ramalan 6 bulan)
ringkasan_ccf <- jadual_ccf %>%
  group_by(pemboleh_ubah) %>%
  summarise(
    sela_terkuat        = sela[which.max(abs(r))],
    r_terkuat           = round(r[which.max(abs(r))], 3),
    sela_terkuat_ge6    = sela[sela >= 6][which.max(abs(r[sela >= 6]))],
    r_terkuat_ge6       = round(r[sela >= 6][which.max(abs(r[sela >= 6]))], 3),
    signifikan_pada_ge6 = abs(r_terkuat_ge6) > had,
    .groups = "drop"
  )

print(ringkasan_ccf)
write_csv(ringkasan_ccf, "output/jadual_7_ringkasan_ccf.csv")

cat("\nSiap! Semua rajah dan jadual Objektif 2 disimpan dalam folder output/\n")