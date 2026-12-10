# =============================================================================
# app.R  -  Aplikasi R Shiny (versi tampilan dirapikan)
# UAS Bioinformatika - Kelompok 3: Panel Diagnostik Adenokarsinoma Paru
#
# Aplikasi ini TIDAK menghitung ulang analisis. Ia hanya membuka hasil dari
# hasil_analisis.rds, supaya cepat dan aman di shinyapps.io.
# Taruh file ini satu folder dengan hasil_analisis.rds, lalu klik "Run App".
# =============================================================================

library(shiny)
library(ggplot2)
library(pheatmap)
library(DT)

hasil <- readRDS("hasil_analisis.rds")
inf   <- hasil$info

warna_arah <- c("Naik di perokok" = "#e4572e",
                "Turun di perokok" = "#2e86ab",
                "Tidak signifikan" = "grey75")

# Kartu angka kecil di halaman Beranda
kartu <- function(angka, label, kelas = "") {
  div(class = paste("kartu", kelas),
      div(class = "angka", angka),
      div(class = "label", label))
}

css <- "
body { background: #f4f6f9; }
.hero { background: linear-gradient(120deg, #1d3557, #2e86ab); color: white;
        padding: 28px 32px; border-radius: 12px; margin: 18px 0 20px 0; }
.hero h1 { font-size: 28px; margin: 0 0 6px 0; font-weight: 700; }
.hero p  { margin: 0; opacity: 0.9; font-size: 15px; }
.kartu { background: white; border-radius: 12px; padding: 18px; text-align: center;
         box-shadow: 0 1px 4px rgba(0,0,0,0.08); margin-bottom: 16px;
         border-top: 4px solid #2e86ab; }
.kartu .angka { font-size: 34px; font-weight: 700; color: #1d3557; line-height: 1.1; }
.kartu .label { font-size: 13px; color: #6c757d; margin-top: 4px; }
.kartu.merah { border-top-color: #e4572e; }
.kartu.biru  { border-top-color: #2e86ab; }
.kartu.hijau { border-top-color: #3a9d5d; }
.panel-info { background: white; border-radius: 12px; padding: 20px 24px;
              box-shadow: 0 1px 4px rgba(0,0,0,0.08); margin-bottom: 16px; }
.panel-info h4 { color: #1d3557; font-weight: 700; margin-top: 4px; }
.catatan { background: #eef4f8; border-left: 4px solid #2e86ab; padding: 10px 14px;
           border-radius: 6px; margin-top: 14px; font-size: 14px; }
.sisi { background: white; border-radius: 12px; padding: 18px;
        box-shadow: 0 1px 4px rgba(0,0,0,0.08); }
.footer { text-align: center; color: #8a949e; font-size: 12px; margin: 24px 0 12px 0; }
.nav-tabs .nav-link { font-weight: 600; }
"

# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------
ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$style(HTML(css))),
  
  div(class = "hero",
      h1("Gen Pembeda Tumor Paru Perokok vs Nonperokok"),
      p("Eksplorasi ekspresi gen adenokarsinoma paru (TCGA-LUAD) dan panel gen minimal untuk menebak status merokok")),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Atur ambang"),
      sliderInput("padj", "Batas padj (FDR)", min = 0.001, max = 0.1,
                  value = inf$batas_padj, step = 0.001),
      sliderInput("lfc", "Batas |log2 Fold Change|", min = 0, max = 3,
                  value = inf$batas_lfc, step = 0.1),
      sliderInput("n_gen", "Jumlah gen di heatmap", min = 10, max = 100,
                  value = 40, step = 5),
      hr(),
      strong("Ringkasan"),
      textOutput("ringkas")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Beranda",
                 br(),
                 fluidRow(
                   column(3, kartu(inf$n_nonperokok + inf$n_perokok, "Pasien (tumor primer)")),
                   column(3, kartu(inf$n_nonperokok, "Nonperokok", "biru")),
                   column(3, kartu(inf$n_perokok, "Perokok", "merah")),
                   column(3, uiOutput("kartu_sig"))
                 ),
                 fluidRow(
                   column(6,
                          div(class = "panel-info",
                              h4("Tentang aplikasi"),
                              p("Aplikasi ini membandingkan ekspresi gen pada tumor adenokarsinoma paru",
                                "pasien perokok dan nonperokok, lalu menunjukkan panel gen kecil yang",
                                "dapat menebak status merokok. Geser slider di kiri untuk mengubah",
                                "ambang, dan volcano plot, heatmap, serta tabel gen akan ikut berubah."),
                              h4("Keterkaitan SDGs dan nilai guna"),
                              p("SDG 3 (Kehidupan Sehat dan Sejahtera). Aplikasi ini ditujukan bagi mahasiswa dan peneliti pemula yang ingin menjelajahi hasil ekspresi gen adenokarsinoma paru tanpa menulis kode. Pengguna dapat mengubah ambang padj dan log2 fold change, lalu melihat dampaknya pada volcano plot, heatmap, dan tabel gen, sehingga konsep signifikansi statistik dan ukuran efek lebih mudah dipahami. Komputasi berat dipisahkan dari antarmuka agar aplikasi tetap ringan di peramban.")
                          )
                   ),
                   column(6,
                          div(class = "panel-info",
                              h4("Sumber data dan akses"),
                              tags$ul(
                                tags$li(strong("Dataset: "), inf$dataset),
                                tags$li(strong("Nomor aksesi / proyek: "),
                                        "TCGA-LUAD (Genomic Data Commons). Data diambil lewat paket recount3 pada 4 Desember 2026, dengan anotasi gen bawaan recount3."),
                                tags$li(strong("Lisensi / ketentuan data: "),
                                        "Data TCGA-LUAD berstatus open access. Pemakaian dalam publikasi dan presentasi diperbolehkan dengan atribusi yang semestinya, dan kami tidak berupaya mengidentifikasi ulang partisipan. Rujukan: gdc.cancer.gov (Data Analysis Policies)."),
                                tags$li(strong("Sampel yang dipakai: "),
                                        inf$n_nonperokok, " nonperokok dan ", inf$n_perokok,
                                        " perokok (tumor primer, satu sampel per pasien).")
                              ),
                              h4("Sitasi"),
                              tags$ul(
                                tags$li("Cancer Genome Atlas Research Network. Comprehensive molecular profiling of lung adenocarcinoma. Nature 511, 543-550 (2014)."),
                                tags$li("Wilks C, dkk. recount3: summaries and queries for large-scale RNA-seq expression and splicing. Genome Biology 22, 323 (2021)."),
                                tags$li("Love MI, Huber W, Anders S. Moderated estimation of fold change and dispersion for RNA-seq data with DESeq2. Genome Biology 15, 550 (2014).")
                              )
                          )
                   )
                 )
        ),
        
        tabPanel("PCA",
                 br(),
                 div(class = "panel-info",
                     plotOutput("plot_pca", height = "500px"),
                     div(class = "catatan",
                         "Setiap titik adalah satu pasien. Kalau perokok dan nonperokok terpisah,",
                         "ekspresi gennya berbeda jelas. Kalau bercampur, bedanya halus.")
                 )
        ),
        
        tabPanel("Volcano plot",
                 br(),
                 div(class = "panel-info",
                     plotOutput("plot_volcano", height = "520px"),
                     div(class = "catatan",
                         "Setiap titik adalah satu gen. Gen di pojok kiri atas dan kanan atas",
                         "paling menarik: bedanya besar dan meyakinkan secara statistik.")
                 )
        ),
        
        tabPanel("Heatmap",
                 br(),
                 div(class = "panel-info",
                     plotOutput("plot_heatmap", height = "680px"),
                     div(class = "catatan",
                         "Baris = gen, kolom = pasien. Gen dan pasien yang mirip dikelompokkan.",
                         "Yang ditampilkan adalah gen paling signifikan di antara 500 gen teratas hasil DESeq2.")
                 )
        ),
        
        tabPanel("Tabel gen",
                 br(),
                 div(class = "panel-info",
                     p("Gen yang lolos ambang di slider. Gunakan kolom pencarian untuk mencari gen tertentu."),
                     DTOutput("tabel_gen")
                 )
        ),
        
        tabPanel("Model panel",
                 br(),
                 fluidRow(
                   column(4, uiOutput("kartu_auc_lasso")),
                   column(4, uiOutput("kartu_auc_svm")),
                   column(4, kartu(nrow(hasil$model$panel), "Gen dalam panel", "hijau"))
                 ),
                 div(class = "panel-info",
                     p("Model dilatih pada ", inf$n_latih, " pasien dan diuji pada ", inf$n_uji,
                       " pasien yang tidak dipakai untuk memilih gen."),
                     h4("Gen penyusun panel"),
                     DTOutput("tabel_panel"),
                     h4("Kinerja pada data uji"),
                     tableOutput("tabel_metrik")
                 ),
                 div(class = "panel-info",
                     plotOutput("plot_roc", height = "420px")
                 ),
                 div(class = "panel-info",
                     h4("Seberapa kecil panel bisa dibuat?"),
                     plotOutput("plot_auc_k", height = "360px"),
                     div(class = "catatan",
                         "Catatan: ini analisis eksploratif; AUC dihitung di data uji yang kecil, jadi kurvanya naik turun.")
                 )
        ),
        
        tabPanel("Metode dan batasan",
                 br(),
                 div(class = "panel-info",
                     h4("Metode singkat"),
                     tags$ol(
                       tags$li("Tumor primer TCGA-LUAD dikelompokkan menjadi nonperokok dan perokok; mantan perokok dikeluarkan."),
                       tags$li("DESeq2 (model Binomial Negatif, uji Wald, koreksi FDR) membandingkan kedua kelompok."),
                       tags$li("PCA, volcano plot, dan clustered heatmap dibuat dari hasilnya."),
                       tags$li("Data dibagi 70% latih dan 30% uji. Gen dipilih HANYA dari data latih, lalu model Regresi Logistik (LASSO) dan SVM dilatih.")
                     ),
                     h4("Batasan"),
                     tags$ul(
                       tags$li("Semua sampel adalah pasien kanker paru, jadi model menebak STATUS MEROKOK, bukan mendiagnosis kanker."),
                       tags$li("Jumlah nonperokok jauh lebih sedikit daripada perokok, sehingga hasil perlu divalidasi di kohort lain."),
                       tags$li("Perbedaan ekspresi tidak membuktikan sebab-akibat.")
                     ),
                     h4("Anggota kelompok"),
                     tags$ul(
                       tags$li("Shafira Nabila Noer Poerwanto (23031554011)"),
                       tags$li("Chiara Dewi Chatlina (23031554170)"),
                       tags$li("Novia Djoend Lestari (23031554220)")
                     )
                 )
        )
      )
    )
  ),
  
  div(class = "footer",
      "Kelompok 3 | Bioinformatika | S1 Sains Data, FMIPA, Universitas Negeri Surabaya")
)

# -----------------------------------------------------------------------------
# SERVER
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # tabel DESeq2 + penanda arah, mengikuti slider
  d <- reactive({
    x <- hasil$deseq
    x$arah <- "Tidak signifikan"
    ok <- !is.na(x$padj) & x$padj < input$padj
    x$arah[ok & x$log2FoldChange >=  input$lfc] <- "Naik di perokok"
    x$arah[ok & x$log2FoldChange <= -input$lfc] <- "Turun di perokok"
    x
  })
  
  output$ringkas <- renderText({
    x <- d()
    paste0(sum(x$arah != "Tidak signifikan"), " gen signifikan (naik: ",
           sum(x$arah == "Naik di perokok"), ", turun: ",
           sum(x$arah == "Turun di perokok"), ")")
  })
  
  output$kartu_sig <- renderUI({
    kartu(sum(d()$arah != "Tidak signifikan"), "Gen signifikan (ikut slider)", "hijau")
  })
  
  output$kartu_auc_lasso <- renderUI({
    kartu(hasil$model$metrik$AUC[1], "AUC LASSO-Logistik (data uji)", "biru")
  })
  output$kartu_auc_svm <- renderUI({
    kartu(hasil$model$metrik$AUC[2], "AUC SVM linear (data uji)", "merah")
  })
  
  output$plot_pca <- renderPlot({
    p <- hasil$pca
    ggplot(p$df, aes(PC1, PC2, color = kelompok)) +
      geom_point(size = 2.6, alpha = 0.8) +
      scale_color_manual(values = c(nonperokok = "#2e86ab", perokok = "#e4572e")) +
      labs(x = paste0("PC1 (", p$varians[1], "%)"),
           y = paste0("PC2 (", p$varians[2], "%)"), color = "Kelompok") +
      theme_minimal(base_size = 14)
  })
  
  output$plot_volcano <- renderPlot({
    x <- d()
    x <- x[!is.na(x$padj), ]
    x$mlogp <- -log10(pmax(x$padj, 1e-300))
    lab <- head(x[x$arah != "Tidak signifikan", ][order(x$padj[x$arah != "Tidak signifikan"]), ], 10)
    ggplot(x, aes(log2FoldChange, mlogp, color = arah)) +
      geom_point(alpha = 0.6, size = 1.4) +
      scale_color_manual(values = warna_arah) +
      geom_vline(xintercept = c(-input$lfc, input$lfc), linetype = "dashed") +
      geom_hline(yintercept = -log10(input$padj), linetype = "dashed") +
      geom_text(data = lab, aes(label = gene), color = "black", size = 3.2,
                vjust = -0.6, check_overlap = TRUE) +
      labs(x = "log2 Fold Change", y = "-log10(padj)", color = NULL) +
      theme_minimal(base_size = 14)
  })
  
  output$plot_heatmap <- renderPlot({
    x <- d()
    x <- x[x$arah != "Tidak signifikan" & x$gene_id %in% rownames(hasil$heatmap$mat), ]
    x <- x[order(x$padj), ]
    gen <- head(x$gene_id, input$n_gen)
    validate(need(length(gen) >= 2,
                  "Terlalu sedikit gen yang lolos ambang. Longgarkan slider padj atau log2FC."))
    m <- hasil$heatmap$mat[gen, , drop = FALSE]
    rownames(m) <- make.unique(unname(hasil$heatmap$nama[gen]))
    pheatmap(m, scale = "row", annotation_col = hasil$heatmap$anotasi,
             show_colnames = FALSE, fontsize_row = 8, clustering_method = "ward.D2")
  })
  
  output$tabel_gen <- renderDT({
    x <- d()
    x <- x[x$arah != "Tidak signifikan", c("gene", "gene_id", "log2FoldChange", "padj", "arah")]
    x$log2FoldChange <- round(x$log2FoldChange, 3)
    x$padj <- signif(x$padj, 3)
    datatable(x, filter = "top", rownames = FALSE, options = list(pageLength = 15))
  })
  
  output$tabel_panel <- renderDT({
    datatable(hasil$model$panel, rownames = FALSE, options = list(pageLength = 10))
  })
  
  output$tabel_metrik <- renderTable({ hasil$model$metrik }, digits = 3)
  
  output$plot_roc <- renderPlot({
    ggplot(hasil$model$roc, aes(1 - spesifisitas, sensitivitas, color = model)) +
      geom_line(linewidth = 1.1) +
      geom_abline(linetype = "dashed") +
      labs(x = "1 - Specificity", y = "Sensitivity", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })
  
  output$plot_auc_k <- renderPlot({
    ggplot(hasil$model$auc_vs_k, aes(jumlah_gen, AUC)) +
      geom_line(color = "#2e86ab") + geom_point(size = 2.8, color = "#1d3557") +
      labs(x = "Jumlah gen dalam panel", y = "AUC (data uji)") +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)