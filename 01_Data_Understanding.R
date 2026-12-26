
# =====================================================
# PROYEK ANALISIS DATA OLIST
# TAHAP B: DATA UNDERSTANDING
# =====================================================
library(readr)
library(dplyr)

cat("PILIH FILE ORDERS\n")
orders <- read_csv(file.choose())

cat("PILIH FILE ORDER REVIEWS\n")
reviews <- read_csv(file.choose())

cat("PILIH FILE ORDER ITEMS\n")
items <- read_csv(file.choose())

cat("PILIH FILE SELLERS\n")
sellers <- read_csv(file.choose())


# 3. Menginventarisasi dataset
daftar_data <- list(
  Orders = orders,
  Reviews = reviews,
  Order_Items = items,
  Sellers = sellers
)

cat("\n===== DIMENSI DATASET =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  cat("Jumlah baris:", nrow(daftar_data[[nama]]), "\n")
  cat("Jumlah kolom:", ncol(daftar_data[[nama]]), "\n")
}
cat("\n===== STRUKTUR DATA =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  str(daftar_data[[nama]])
}

cat("\n===== CONTOH OBSERVASI =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  print(head(daftar_data[[nama]], 5))
}
cat("\n===== RINGKASAN STATISTIK =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  print(summary(daftar_data[[nama]]))
}
cat("\n===== MISSING VALUE =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  print(colSums(is.na(daftar_data[[nama]])))
}
cat("\n===== DUPLIKASI DATA =====\n")

for (nama in names(daftar_data)) {
  cat("\n", nama, "\n")
  cat("Jumlah baris duplikat:",
      sum(duplicated(daftar_data[[nama]])), "\n")
}

# =====================================================
# AKHIR DATA UNDERSTANDING AWAL
# =====================================================


# =====================================================
# PEMERIKSAAN PRIMARY KEY DAN RELASI ANTAR TABEL
# =====================================================

cat("===== PEMERIKSAAN PRIMARY KEY =====\n")

cat("Orders - order_id unik:",
    n_distinct(orders$order_id), "\n")

cat("Reviews - review_id unik:",
    n_distinct(reviews$review_id), "\n")

cat("Sellers - seller_id unik:",
    n_distinct(sellers$seller_id), "\n")

cat("\n===== DUPLIKASI ORDER_ID =====\n")

cat("Jumlah order_id unik pada Reviews:",
    n_distinct(reviews$order_id), "\n")

cat("Jumlah baris Reviews:",
    nrow(reviews), "\n")

cat("\n===== ITEM PER PESANAN =====\n")

jumlah_item <- items %>%
  count(order_id, name = "jumlah_item")

print(summary(jumlah_item$jumlah_item))


cat("\n===== PEMERIKSAAN RELASI =====\n")

cat("Order Items yang tidak ditemukan di Orders:",
    sum(!items$order_id %in% orders$order_id), "\n")

cat("Reviews yang tidak ditemukan di Orders:",
    sum(!reviews$order_id %in% orders$order_id), "\n")

cat("Seller pada Order Items yang tidak ditemukan di Sellers:",
    sum(!items$seller_id %in% sellers$seller_id), "\n")

cat("\n===== STATUS PESANAN =====\n")

print(table(orders$order_status))


cat("\n===== STATUS DAN TANGGAL PENGIRIMAN =====\n")

print(
  orders %>%
    group_by(order_status) %>%
    summarise(
      jumlah_pesanan = n(),
      tanggal_diterima_kosong =
        sum(is.na(order_delivered_customer_date)),
      .groups = "drop"
    )
)



# ==========================================
# PEMERIKSAAN DUPLIKASI PADA TABEL REVIEWS
# ==========================================

reviews %>%
  count(review_id) %>%
  filter(n > 1) %>%
  arrange(desc(n)) %>%
  print()

cat("Jumlah review_id berulang:",
    sum(duplicated(reviews$review_id)), "\n")

reviews %>%
  count(order_id) %>%
  filter(n > 1) %>%
  arrange(desc(n)) %>%
  print()

cat("Jumlah order_id dengan lebih dari satu ulasan:",
    sum(table(reviews$order_id) > 1), "\n")

# ==========================================
# MEMERIKSA DETAIL DUPLIKASI REVIEW_ID
# ==========================================

reviews %>%
  group_by(review_id) %>%
  filter(n() > 1) %>%
  arrange(review_id) %>%
  print(n = 20, width = Inf)
# Memeriksa duplikasi baris secara keseluruhan

sum(duplicated(reviews))


# ==========================================
# MEMERIKSA REVIEW_ID DAN ORDER_ID BERULANG
# ==========================================

reviews %>%
  group_by(review_id) %>%
  summarise(
    jumlah_baris = n(),
    jumlah_order = n_distinct(order_id),
    .groups = "drop"
  ) %>%
  filter(jumlah_baris > 1) %>%
  count(jumlah_order)

# ==========================================
# PEMERIKSAAN COMPOSITE KEY REVIEWS
# ==========================================

reviews %>%
  count(review_id, order_id) %>%
  filter(n > 1) %>%
  arrange(desc(n)) %>%
  print()

# Menghitung jumlah kombinasi yang berulang
cat("Jumlah kombinasi review_id dan order_id berulang:",
    sum(duplicated(reviews[c("review_id", "order_id")])),
    "\n")

# Menghitung jumlah kombinasi unik
cat("Jumlah kombinasi unik:",
    nrow(distinct(reviews, review_id, order_id)),
    "\n")



# ==========================================
# 4. DATA PREPARATION
# 4.1 PERSIAPAN DATA
# ==========================================

orders_clean <- orders
reviews_clean <- reviews
items_clean <- items
sellers_clean <- sellers

# Memeriksa jumlah baris sebelum cleaning

cat("Jumlah baris sebelum cleaning:\n")

cat("Orders      :", nrow(orders_clean), "\n")
cat("Reviews     :", nrow(reviews_clean), "\n")
cat("Order Items :", nrow(items_clean), "\n")
cat("Sellers     :", nrow(sellers_clean), "\n")

# ==========================================
# 4.2 PEMERIKSAAN MISSING VALUES
# ==========================================

# Fungsi untuk menghitung missing values

cek_missing <- function(data, nama_tabel) {
  
  hasil <- data.frame(
    Variabel = names(data),
    Jumlah_Missing = colSums(is.na(data)),
    Persentase_Missing = round(
      colMeans(is.na(data)) * 100, 2
    )
  )
  
  hasil <- hasil %>%
    filter(Jumlah_Missing > 0) %>%
    arrange(desc(Jumlah_Missing))
  
  cat("\n===== TABEL", nama_tabel, "=====\n")
  
  print(hasil)
  
  cat("Total missing values:",
      sum(is.na(data)), "\n")
}

# Pemeriksaan setiap tabel

cek_missing(orders_clean, "ORDERS")
cek_missing(reviews_clean, "REVIEWS")
cek_missing(items_clean, "ORDER ITEMS")
cek_missing(sellers_clean, "SELLERS")


# ==========================================
# PEMERIKSAAN MISSING DATE BERDASARKAN STATUS
# ==========================================

orders_clean %>%
  group_by(order_status) %>%
  summarise(
    jumlah_pesanan = n(),
    
    missing_approved = sum(
      is.na(order_approved_at)
    ),
    
    missing_carrier = sum(
      is.na(order_delivered_carrier_date)
    ),
    
    missing_customer = sum(
      is.na(order_delivered_customer_date)
    ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(jumlah_pesanan)) %>%
  print(n = Inf)


# ==========================================
# IDENTIFIKASI DELIVERED TANPA TANGGAL PENERIMAAN
# ==========================================

orders_clean %>%
  filter(
    order_status == "delivered",
    is.na(order_delivered_customer_date)
  ) %>%
  select(
    order_id,
    order_status,
    order_approved_at,
    order_delivered_carrier_date,
    order_delivered_customer_date
  ) %>%
  print(n = Inf)


# ==========================================
# 4.3. PEMERIKSAAN DATA DUPLIKAT
# ==========================================

# Fungsi pemeriksaan duplikat
cek_duplikat <- function(data, nama_tabel) {
  
  jumlah_duplikat <- sum(duplicated(data))
  
  cat("\n===== TABEL", nama_tabel, "=====\n")
  cat("Jumlah baris:", nrow(data), "\n")
  cat("Jumlah baris duplikat:", jumlah_duplikat, "\n")
}

# Pemeriksaan seluruh tabel
cek_duplikat(orders_clean, "ORDERS")
cek_duplikat(reviews_clean, "REVIEWS")
cek_duplikat(items_clean, "ORDER ITEMS")
cek_duplikat(sellers_clean, "SELLERS")


# ==========================================
# 4.4. PEMERIKSAAN TIPE DATA
# ==========================================

cat("===== TIPE DATA ORDERS =====\n")
str(orders_clean)

cat("\n===== TIPE DATA REVIEWS =====\n")
str(reviews_clean)

cat("\n===== TIPE DATA ORDER ITEMS =====\n")
str(items_clean)

cat("\n===== TIPE DATA SELLERS =====\n")
str(sellers_clean)


# ==========================================
# 4.5. PEMERIKSAAN NILAI NUMERIK
# ==========================================

# 1. Statistik deskriptif variabel numerik
cat("===== REVIEW SCORE =====\n")
summary(reviews_clean$review_score)

cat("\n===== ORDER ITEM ID =====\n")
summary(items_clean$order_item_id)

cat("\n===== PRICE =====\n")
summary(items_clean$price)

cat("\n===== FREIGHT VALUE =====\n")
summary(items_clean$freight_value)

# 2. Memeriksa nilai negatif dan nol
cat("\n===== PEMERIKSAAN NILAI NEGATIF DAN NOL =====\n")

cat("Review score <= 0:",
    sum(reviews_clean$review_score <= 0, na.rm = TRUE), "\n")

cat("Price <= 0:",
    sum(items_clean$price <= 0, na.rm = TRUE), "\n")

cat("Freight value < 0:",
    sum(items_clean$freight_value < 0, na.rm = TRUE), "\n")


# ==========================================
# PEMERIKSAAN OUTLIER METODE IQR
# ==========================================

cek_outlier_iqr <- function(data, variabel, nama_variabel) {
  
  Q1 <- quantile(data[[variabel]], 0.25, na.rm = TRUE)
  Q3 <- quantile(data[[variabel]], 0.75, na.rm = TRUE)
  
  IQR_value <- IQR(data[[variabel]], na.rm = TRUE)
  
  batas_bawah <- Q1 - 1.5 * IQR_value
  batas_atas <- Q3 + 1.5 * IQR_value
  
  jumlah_outlier <- sum(
    data[[variabel]] < batas_bawah |
      data[[variabel]] > batas_atas,
    na.rm = TRUE
  )
  
  cat("\n===== ", nama_variabel, " =====\n")
  cat("Q1:", Q1, "\n")
  cat("Q3:", Q3, "\n")
  cat("IQR:", IQR_value, "\n")
  cat("Batas bawah:", batas_bawah, "\n")
  cat("Batas atas:", batas_atas, "\n")
  cat("Jumlah outlier:", jumlah_outlier, "\n")
}

# Pemeriksaan variabel numerik
cek_outlier_iqr(
  items_clean, "price", "PRICE"
)

cek_outlier_iqr(
  items_clean, "freight_value", "FREIGHT VALUE"
)

# ==========================================
# 4.6. PEMERIKSAAN KONSISTENSI KATEGORI
# ==========================================

# 1. Distribusi status pesanan
cat("===== ORDER STATUS =====\n")
print(table(orders_clean$order_status, useNA = "ifany"))

# 2. Distribusi negara bagian penjual
cat("\n===== SELLER STATE =====\n")
print(table(sellers_clean$seller_state, useNA = "ifany"))

# 3. Jumlah kota penjual
cat("\n===== SELLER CITY =====\n")
cat("Jumlah kategori kota:",
    n_distinct(sellers_clean$seller_city), "\n")

# 4. Memeriksa kategori kosong
cat("\n===== KATEGORI KOSONG =====\n")

cat("Order status kosong:",
    sum(is.na(orders_clean$order_status) |
          trimws(orders_clean$order_status) == ""), "\n")

cat("Seller city kosong:",
    sum(is.na(sellers_clean$seller_city) |
          trimws(sellers_clean$seller_city) == ""), "\n")

cat("Seller state kosong:",
    sum(is.na(sellers_clean$seller_state) |
          trimws(sellers_clean$seller_state) == ""), "\n")

# ==========================================
# 4.7. PEMERIKSAAN KESIAPAN RELASI ANTAR TABEL
# ==========================================

# 1. Orders dengan Reviews
cat("===== ORDERS - REVIEWS =====\n")

cat("Order tanpa review:",
    sum(!orders_clean$order_id %in% reviews_clean$order_id), "\n")

cat("Review tanpa order:",
    sum(!reviews_clean$order_id %in% orders_clean$order_id), "\n")


# 2. Orders dengan Order Items
cat("\n===== ORDERS - ORDER ITEMS =====\n")

cat("Order tanpa item:",
    sum(!orders_clean$order_id %in% items_clean$order_id), "\n")

cat("Item tanpa order:",
    sum(!items_clean$order_id %in% orders_clean$order_id), "\n")


# 3. Order Items dengan Sellers
cat("\n===== ORDER ITEMS - SELLERS =====\n")

cat("Item tanpa seller:",
    sum(!items_clean$seller_id %in% sellers_clean$seller_id), "\n")

cat("Seller tanpa transaksi:",
    sum(!sellers_clean$seller_id %in% items_clean$seller_id), "\n")


# ==========================================
# 4.8. REKAPITULASI JUMLAH DATA
# ==========================================

rekap_data <- data.frame(
  Tabel = c(
    "Orders",
    "Reviews",
    "Order Items",
    "Sellers"
  ),
  Sebelum = c(
    nrow(orders),
    nrow(reviews),
    nrow(items),
    nrow(sellers)
  ),
  Sesudah = c(
    nrow(orders_clean),
    nrow(reviews_clean),
    nrow(items_clean),
    nrow(sellers_clean)
  )
)

rekap_data$Selisih <- rekap_data$Sebelum - rekap_data$Sesudah

print(rekap_data)

cat("\nTotal baris sebelum:",
    sum(rekap_data$Sebelum), "\n")

cat("Total baris sesudah:",
    sum(rekap_data$Sesudah), "\n")


# ==========================================
# 4.9. PENYUSUNAN DATA DICTIONARY
# ==========================================

library(dplyr)

data_dictionary <- bind_rows(
  data.frame(
    Tabel = "Orders",
    Variabel = names(orders_clean)
  ),
  data.frame(
    Tabel = "Reviews",
    Variabel = names(reviews_clean)
  ),
  data.frame(
    Tabel = "Order Items",
    Variabel = names(items_clean)
  ),
  data.frame(
    Tabel = "Sellers",
    Variabel = names(sellers_clean)
  )
)

# Menampilkan seluruh data dictionary
base::print(data_dictionary, row.names = FALSE)


# ==========================================
# 5.1. ANALISIS PERFORMA PESANAN
# ==========================================

library(dplyr)
library(ggplot2)
library(scales)

# Menghitung jumlah dan persentase setiap status pesanan
analisis_status <- orders_clean %>%
  count(order_status, name = "Jumlah_Pesanan") %>%
  mutate(
    Persentase = round(
      Jumlah_Pesanan / sum(Jumlah_Pesanan) * 100, 2
    )
  ) %>%
  arrange(desc(Jumlah_Pesanan))

# Menampilkan hasil analisis
cat("===== DISTRIBUSI STATUS PESANAN =====\n")
print(analisis_status)

# Membuat visualisasi
ggplot(
  analisis_status,
  aes(
    x = reorder(order_status, Jumlah_Pesanan),
    y = Jumlah_Pesanan
  )
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = comma(Jumlah_Pesanan)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  labs(
    title = "Distribusi Status Pesanan Olist",
    subtitle = "Berdasarkan seluruh data pesanan",
    x = "Status Pesanan",
    y = "Jumlah Pesanan"
  ) +
  theme_minimal()


# ==========================================
# 5.2. ANALISIS KINERJA PENGIRIMAN
# ==========================================

library(dplyr)
library(ggplot2)

# Mengambil pesanan delivered dengan tanggal aktual
# dan estimasi pengiriman yang tersedia
data_pengiriman <- orders_clean %>%
  filter(
    order_status == "delivered",
    !is.na(order_purchase_timestamp),
    !is.na(order_delivered_customer_date),
    !is.na(order_estimated_delivery_date)
  ) %>%
  mutate(
    Durasi_Pengiriman = as.numeric(
      difftime(
        order_delivered_customer_date,
        order_purchase_timestamp,
        units = "days"
      )
    ),
    Keterlambatan = as.numeric(
      difftime(
        order_delivered_customer_date,
        order_estimated_delivery_date,
        units = "days"
      )
    ),
    Ketepatan_Waktu = ifelse(
      Keterlambatan <= 0,
      "Tepat Waktu",
      "Terlambat"
    )
  )

# Ringkasan durasi pengiriman
ringkasan_durasi <- data_pengiriman %>%
  summarise(
    Jumlah_Pesanan = n(),
    Rata_Rata_Hari = round(mean(Durasi_Pengiriman), 2),
    Median_Hari = round(median(Durasi_Pengiriman), 2),
    Minimum_Hari = round(min(Durasi_Pengiriman), 2),
    Maksimum_Hari = round(max(Durasi_Pengiriman), 2)
  )

cat("===== RINGKASAN DURASI PENGIRIMAN =====\n")
print(ringkasan_durasi)

# Menghitung ketepatan waktu pengiriman
analisis_ketepatan <- data_pengiriman %>%
  count(Ketepatan_Waktu, name = "Jumlah_Pesanan") %>%
  mutate(
    Persentase = round(
      Jumlah_Pesanan / sum(Jumlah_Pesanan) * 100,
      2
    )
  )

cat("\n===== KETEPATAN WAKTU PENGIRIMAN =====\n")
print(analisis_ketepatan)

# Visualisasi ketepatan waktu
ggplot(
  analisis_ketepatan,
  aes(x = Ketepatan_Waktu, y = Jumlah_Pesanan,
      fill = Ketepatan_Waktu)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Jumlah_Pesanan),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Ketepatan Waktu Pengiriman Pesanan Olist",
    x = "Kategori Pengiriman",
    y = "Jumlah Pesanan"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


# ==========================================
# 5.3. ANALISIS KEPUASAN PELANGGAN
# ==========================================

library(dplyr)
library(ggplot2)

# Menghitung distribusi skor ulasan
analisis_review <- reviews_clean %>%
  filter(!is.na(review_score)) %>%
  count(review_score, name = "Jumlah_Ulasan") %>%
  mutate(
    Persentase = round(
      Jumlah_Ulasan / sum(Jumlah_Ulasan) * 100,
      2
    )
  ) %>%
  arrange(review_score)

cat("===== DISTRIBUSI SKOR ULASAN =====\n")
print(analisis_review)

# Menghitung ringkasan skor ulasan
ringkasan_review <- reviews_clean %>%
  summarise(
    Jumlah_Ulasan = sum(!is.na(review_score)),
    Rata_Rata_Skor = round(mean(review_score, na.rm = TRUE), 2),
    Median_Skor = median(review_score, na.rm = TRUE),
    Skor_Terendah = min(review_score, na.rm = TRUE),
    Skor_Tertinggi = max(review_score, na.rm = TRUE)
  )

cat("\n===== RINGKASAN KEPUASAN PELANGGAN =====\n")
print(ringkasan_review)

# Visualisasi distribusi skor ulasan
ggplot(
  analisis_review,
  aes(
    x = factor(review_score),
    y = Jumlah_Ulasan
  )
) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_text(
    aes(label = Jumlah_Ulasan),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Distribusi Skor Ulasan Pelanggan Olist",
    x = "Skor Ulasan",
    y = "Jumlah Ulasan"
  ) +
  theme_minimal()


# ==========================================
# 5.4. HUBUNGAN PENGIRIMAN DAN KEPUASAN
# ==========================================

library(dplyr)
library(ggplot2)

# Mengambil informasi pengiriman yang diperlukan
data_pengiriman_review <- data_pengiriman %>%
  select(
    order_id,
    Ketepatan_Waktu
  ) %>%
  inner_join(
    reviews_clean %>%
      select(order_id, review_score),
    by = "order_id"
  ) %>%
  filter(!is.na(review_score))

# Menghitung rata-rata skor berdasarkan ketepatan waktu
analisis_pengiriman_review <- data_pengiriman_review %>%
  group_by(Ketepatan_Waktu) %>%
  summarise(
    Jumlah_Ulasan = n(),
    Rata_Rata_Skor = round(mean(review_score), 2),
    Median_Skor = median(review_score),
    .groups = "drop"
  )

cat("===== RATA-RATA SKOR BERDASARKAN KETEPATAN PENGIRIMAN =====\n")
print(analisis_pengiriman_review)

# Menghitung distribusi skor pada setiap kategori pengiriman
distribusi_pengiriman_review <- data_pengiriman_review %>%
  count(Ketepatan_Waktu, review_score) %>%
  group_by(Ketepatan_Waktu) %>%
  mutate(
    Persentase = round(
      n / sum(n) * 100,
      2
    )
  ) %>%
  ungroup()

cat("\n===== DISTRIBUSI SKOR BERDASARKAN PENGIRIMAN =====\n")
print(distribusi_pengiriman_review)

# Visualisasi rata-rata skor
ggplot(
  analisis_pengiriman_review,
  aes(
    x = Ketepatan_Waktu,
    y = Rata_Rata_Skor,
    fill = Ketepatan_Waktu
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Rata_Rata_Skor),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Rata-rata Skor Ulasan Berdasarkan Ketepatan Pengiriman",
    x = "Ketepatan Pengiriman",
    y = "Rata-rata Skor Ulasan"
  ) +
  coord_cartesian(ylim = c(0, 5)) +
  theme_minimal() +
  theme(legend.position = "none")

# ==========================================
# 5.5. ANALISIS KINERJA PENJUAL
# ==========================================

library(dplyr)
library(ggplot2)
library(scales)

# Menggabungkan data item, pesanan, dan penjual
data_kinerja_seller <- items_clean %>%
  inner_join(
    orders_clean %>%
      select(order_id, order_status),
    by = "order_id"
  ) %>%
  inner_join(
    sellers_clean,
    by = "seller_id"
  ) %>%
  filter(order_status == "delivered")

# Menghitung kinerja setiap penjual
analisis_seller <- data_kinerja_seller %>%
  group_by(seller_id, seller_city, seller_state) %>%
  summarise(
    Jumlah_Pesanan = n_distinct(order_id),
    Jumlah_Produk_Terjual = n(),
    Total_Nilai_Penjualan = sum(price, na.rm = TRUE),
    Rata_Rata_Biaya_Pengiriman = round(
      mean(freight_value, na.rm = TRUE), 2
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Nilai_Penjualan))

# Menampilkan 10 penjual dengan nilai penjualan terbesar
top_10_seller <- analisis_seller %>%
  slice_head(n = 10)

cat("===== 10 PENJUAL DENGAN NILAI PENJUALAN TERBESAR =====\n")
print(top_10_seller)

# Ringkasan keseluruhan kinerja penjual
ringkasan_seller <- analisis_seller %>%
  summarise(
    Jumlah_Penjual = n(),
    Total_Pesanan = sum(Jumlah_Pesanan),
    Total_Produk_Terjual = sum(Jumlah_Produk_Terjual),
    Total_Nilai_Penjualan = sum(Total_Nilai_Penjualan)
  )

cat("\n===== RINGKASAN KINERJA PENJUAL =====\n")
print(ringkasan_seller)

# Visualisasi 10 penjual dengan nilai penjualan terbesar
ggplot(
  top_10_seller,
  aes(
    x = reorder(seller_id, Total_Nilai_Penjualan),
    y = Total_Nilai_Penjualan
  )
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = comma(round(Total_Nilai_Penjualan, 0))),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  labs(
    title = "10 Penjual dengan Nilai Penjualan Terbesar",
    x = "ID Penjual",
    y = "Total Nilai Penjualan"
  ) +
  theme_minimal()

# ==========================================
# 5.6. ANALISIS PENJUALAN BERDASARKAN WILAYAH
# ==========================================

library(dplyr)
library(ggplot2)
library(scales)

# Menghitung kinerja penjualan berdasarkan negara bagian
analisis_wilayah <- data_kinerja_seller %>%
  group_by(seller_state) %>%
  summarise(
    Jumlah_Penjual = n_distinct(seller_id),
    Jumlah_Pesanan = n_distinct(order_id),
    Jumlah_Produk_Terjual = n(),
    Total_Nilai_Penjualan = sum(price, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Persentase_Penjualan = round(
      Total_Nilai_Penjualan /
        sum(Total_Nilai_Penjualan) * 100,
      2
    )
  ) %>%
  arrange(desc(Total_Nilai_Penjualan))

cat("===== PENJUALAN BERDASARKAN NEGARA BAGIAN =====\n")
print(analisis_wilayah, n = Inf)

# Mengambil 10 wilayah dengan nilai penjualan terbesar
top_10_wilayah <- analisis_wilayah %>%
  slice_head(n = 10)

# Visualisasi 10 wilayah teratas
ggplot(
  top_10_wilayah,
  aes(
    x = reorder(seller_state, Total_Nilai_Penjualan),
    y = Total_Nilai_Penjualan
  )
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = comma(round(Total_Nilai_Penjualan, 0))),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  labs(
    title = "10 Negara Bagian dengan Nilai Penjualan Terbesar",
    x = "Negara Bagian",
    y = "Total Nilai Penjualan"
  ) +
  theme_minimal()
# Menampilkan seluruh hasil analisis wilayah
print(analisis_wilayah, n = Inf)

# ==========================================
# MENAMPILKAN NILAI PENJUALAN SETIAP WILAYAH
# ==========================================

hasil_nilai_wilayah <- analisis_wilayah %>%
  select(
    seller_state,
    Total_Nilai_Penjualan,
    Persentase_Penjualan
  )

print(as.data.frame(hasil_nilai_wilayah), row.names = FALSE)


# ==========================================
# 5.7. ANALISIS BIAYA PENGIRIMAN
# ==========================================

library(dplyr)
library(ggplot2)

# Menghitung biaya pengiriman berdasarkan wilayah penjual
analisis_freight <- data_kinerja_seller %>%
  group_by(seller_state) %>%
  summarise(
    Jumlah_Item = n(),
    Total_Biaya_Pengiriman = sum(freight_value, na.rm = TRUE),
    Rata_Rata_Biaya_Pengiriman = mean(
      freight_value, na.rm = TRUE
    ),
    Median_Biaya_Pengiriman = median(
      freight_value, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    Total_Biaya_Pengiriman = round(
      Total_Biaya_Pengiriman, 2
    ),
    Rata_Rata_Biaya_Pengiriman = round(
      Rata_Rata_Biaya_Pengiriman, 2
    ),
    Median_Biaya_Pengiriman = round(
      Median_Biaya_Pengiriman, 2
    )
  ) %>%
  arrange(desc(Rata_Rata_Biaya_Pengiriman))

# Menampilkan hasil analisis
cat("===== ANALISIS BIAYA PENGIRIMAN PER WILAYAH =====\n")
print(as.data.frame(analisis_freight), row.names = FALSE)

# Mengambil 10 wilayah dengan rata-rata biaya tertinggi
top_10_freight <- analisis_freight %>%
  slice_head(n = 10)

# Visualisasi rata-rata biaya pengiriman
ggplot(
  top_10_freight,
  aes(
    x = reorder(seller_state, Rata_Rata_Biaya_Pengiriman),
    y = Rata_Rata_Biaya_Pengiriman
  )
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = Rata_Rata_Biaya_Pengiriman),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  labs(
    title = "10 Wilayah dengan Rata-rata Biaya Pengiriman Tertinggi",
    x = "Negara Bagian Penjual",
    y = "Rata-rata Biaya Pengiriman"
  ) +
  theme_minimal()