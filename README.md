# Panel Diagnostik Adenokarsinoma Paru: Perokok vs Nonperokok

UAS Bioinformatika, Kelompok 3, S1 Sains Data, Universitas Negeri Surabaya.

**Aplikasi daring:** https://kelompok3-bioinformatika.shinyapps.io/panel-adenokarsinoma-paru/

## Isi repositori
- `Laporan_UAS_Kelompok3.Rmd` : skrip analisis lengkap (DESeq2, PCA, volcano, heatmap, LASSO, SVM)
- `hasil_analisis.rds` : hasil analisis terproses yang dibaca aplikasi
- `app.R` : aplikasi R Shiny

## Data
TCGA-LUAD (Genomic Data Commons), diambil lewat paket recount3. Data mentah tidak disertakan karena ukurannya besar; skrip mengunduhnya otomatis.

## Cara menjalankan
1. Jalankan skrip analisis untuk menghasilkan `hasil_analisis.rds`.
2. Letakkan `app.R` dan `hasil_analisis.rds` di folder yang sama, lalu jalankan `shiny::runApp()`.

## Anggota
- Shafira Nabila Noer Poerwanto (23031554011)
- Chiara Dewi Chatlina (23031554170)
- Novia Djoend Lestari (23031554220)
