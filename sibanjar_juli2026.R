source("fungsi_bantu_sibanjar.R")
Sys.setenv(TZ = "Asia/Jakarta")
fhitung_banjar <- function(link_sheets) {
  data_lengkap <- fbaca_sheets(link_sheets)
  dosen_bobot <<- data_lengkap
  data_lengkap$plot_ajar[, 1:9] <- dapply(data_lengkap$plot_ajar[, 1:9],
                                          MARGIN = 2,
                                          FUN = function(teks) {
                                            gsub("\u00A0\u00A0", "", x = teks)
                                          }
  )
  data_lengkap$daftar_dosen$nama_saja <- data_lengkap$daftar_dosen$nama_saja |>
    gsub("\u00A0\u00A0", "", x = _)
  bobot_sks <- data_lengkap$plot_ajar[, c("prodi", "kode", "nama_mata_kuliah",
                                          paste0("dosen", 1:6), "sks_total")]
  bobot_sks[, paste0("dosen", 1:6)] <- bobot_sks[, paste0("dosen", 1:6)] |>
    dapply(MARGIN = 2, FUN = fbobot_jabatan)|> 
    dapply(MARGIN = 1, FUN = function(x) {
      if (any(!is.na(x) & x > 0)) {
        proportions(x) 
      } else {
        x
      }
    })
  for(k in 1:nrow(bobot_sks)){
    if (!is.na(bobot_sks[k, "sks_total"])){
      bobot_sks[k, paste0("dosen", 1:6)] <- 
        (bobot_sks[k, paste0("dosen", 1:6)] * 
           bobot_sks[k, "sks_total", drop = TRUE]) |> round(digits = 2)
    }
  }
  isi_bobot_sks <- function(vektor_nama_dosen) {
    vektor_nama_dosen <- na.omit(trimws(vektor_nama_dosen))
    tabel_dosen_saja <- data_lengkap$plot_ajar[, c(
      "kode", "nama_mata_kuliah",
      paste0("dosen", 1:6)
    )]
    tabel_bobot_sks <- as.data.frame(bobot_sks[, c(
      "kode", "nama_mata_kuliah",
      paste0("dosen", 1:6)
    )])
    list_sks_dosen <- lokasi <- vector("list", length(vektor_nama_dosen))
    names(list_sks_dosen) <- vektor_nama_dosen
    for (k in vektor_nama_dosen) {
      lokasi[[k]] <- which(tabel_dosen_saja == k, arr.ind = TRUE)
      list_sks_dosen[[k]] <- tabel_bobot_sks[
        lokasi[[k]][, "row"],
        c("kode", "nama_mata_kuliah")
      ] |>
        cbind.data.frame(as.numeric(tabel_bobot_sks[lokasi[[k]]]))
      colnames(list_sks_dosen[[k]])[3] <- "Beban SKS"
      list_sks_dosen[[k]][nrow(list_sks_dosen[[k]]) + 1, ] <- data.frame(
        kode = "", nama_mata_kuliah = "TOTAL",
        "Beban SKS" = sum(list_sks_dosen[[k]][, "Beban SKS"], na.rm = TRUE)
      )
    }
    return(list_sks_dosen)
  }
  tabel_nama_dosen <- data_lengkap$plot_ajar[, c("prodi",
                                                 "kode", "nama_mata_kuliah",
                                                 paste0("dosen", 1:6)
  )]
  tabel_bobot_sks_dosen <- bobot_sks[, c("prodi",
                                         "kode", "nama_mata_kuliah",
                                         paste0("dosen", 1:6), "sks_total"
  )]
  bobot_sks_dosen_mk <- isi_bobot_sks(trimws(data_lengkap$daftar_dosen$nama_saja))
  nama_tiap_dosen <- names(bobot_sks_dosen_mk)
  bobot_tiap_dosen <- bobot_sks_dosen_mk |>
    lapply(function(x) {
      x[nrow(x), ncol(x)]
    }) |>
    unlist()
  rekap_bobot_sks <- data.frame(
    "Nama Dosen" = nama_tiap_dosen,
    "Beban SKS Total" = bobot_tiap_dosen,
    check.names = FALSE, row.names = NULL
  )
  rekap_bobot_sks$Prodi <- NA_character_
  for(j in 1:nrow(rekap_bobot_sks)){
    rekap_bobot_sks$Prodi[j] <- data_lengkap$daftar_dosen$prodi[
      which(data_lengkap$daftar_dosen$nama_saja == rekap_bobot_sks$`Nama Dosen`[j])
    ]
  }
  rekap_bobot_sks = rekap_bobot_sks[, 
                                    c("Prodi", "Nama Dosen", "Beban SKS Total")]
  hasil_plot <- list(
    rekap_sks_tiap_dosen = rekap_bobot_sks,
    rincian_dosen_saja = tabel_nama_dosen,
    rincian_bobot_jabatan = bobot_sks[!colnames(bobot_sks) %in% "sks_total"],
    rincian_proporsi_bobot =
      bobot_sks[!colnames(bobot_sks) %in% "sks_total"],
    rincian_bobot_sks = tabel_bobot_sks_dosen
  ) |> c(bobot_sks_dosen_mk)
  return(hasil_plot)
}

ui <- page_fillable(
  use_waiter(),
  waiter_show_on_load(
    html = spin_3()
  ),
  h5("Sibanjar : Simulasi Beban Mengajar (versi 0.3)"),
  theme = bs_theme(
    version = 5, bootswatch = "minty",
    base_font = c("Roboto", "sans-serif"),
    code_font = c("Courier", "monospace"),
    heading_font = "'Poppins', Poppins, sans-serif",
  ),
  layout_sidebar(
    sidebar = sidebar(
      width = 250,
      card(
        card_header(h4("Input")),
        textAreaInput("sheets_mk_pengampu", height = 150,
                      label = tooltip(
                        trigger = list(
                          "Link Google Sheets:",
                          icon("circle-exclamation")
                        ),
                        "Pastikan tautan yang disalin memuat https://docs.google.com/spreadsheets/.  
     Tidak menerima link yang dipendekkan (shortlink)",
                        placement = "auto"
                      )
        ),
        actionButton("ok_unggah", "OK", icon = icon("arrow-pointer"))
      )
    ),
    layout_column_wrap(
      width = NULL,
      navset_card_pill(
        nav_panel(
          full_screen = TRUE, value = "rekap_banjar",
          card_header("Rekap Beban Mengajar"),
          selectInput("nama_prodi",
                      label = "Daftar Prodi",
                      choices = NULL, selected = NULL
          ),
          reactableOutput("tabel_banjar_rekap")
          
        ),
        nav_panel(
          full_screen = TRUE, value = "banjar_tiap_dosen",
          card_header("Beban Mengajar Tiap Dosen"),
          selectInput("nama_dosen",
                      label = "Daftar Nama Dosen",
                      choices = NULL, selected = NULL
          ),
          reactableOutput("tabel_banjar_tiap_dosen")
        ),
        nav_panel(
          full_screen = TRUE, value = "data_lain",
          card_header("Data Lain"),
          selectInput("data_lain",
                      label = "Daftar Data",
                      choices = NULL, selected = NULL
          ),
          reactableOutput("tabel_lain")
        ),
        card_footer(
          height = 30,
          "Untuk mengunduh rekap dalam bentuk file Excel, klik tombol Unduh.  ",
          uiOutput("tombol_unduh_rekap")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  waiter_hide()
  onSessionEnded(function() {
    stopApp()
  })
  observe({
    req(input$ok_unggah)
    tunggu <- Waiter$new(
      html = tagList(
        spin_3(),
        HTML("<h4 style='color = blue;'>
             Sedang mengunduh dan mengolah data. <br>
             Mohon tunggu sebentar....</h4>"),
      ),
      color = rgb(0.4, 0.5, 0.4, 0.25)
    )
    tunggu$show()
    on.exit(tunggu$hide())
    data_mk <<- reactive(fhitung_banjar(input$sheets_mk_pengampu))
    req(data_mk())
    data_cetak <<- reactive({
      dat = list()
      dat[["rekap"]] = data_tampil()
      dat = c(dat, data_mk()[data_tampil()[['Nama Dosen']]])
      dat
      for (k in seq_along(names(dat))) {
        names(dat)[k] <- if(nchar(names(dat)[k]) < 32){
          names(dat)[k]
        } else{
          substr(names(dat)[k], 1, 31)
        }
      }
      return(dat)
    })
    
    updateSelectInput(session,
                      inputId = "nama_prodi",
                      label = "Daftar Prodi",
                      choices = data_mk()[["rekap_sks_tiap_dosen"]][["Prodi"]], 
                      selected = "S1 Teknik Sipil"
    )
    observe(
      updateSelectInput(session,
                        inputId = "nama_dosen",
                        label = "Daftar Nama Dosen",
                        choices = names(data_cetak())[-1]
      )) |> bindEvent(input$nama_prodi)
    updateSelectInput(session,
                      inputId = "data_lain",
                      label = "Daftar Data", choices = names(data_mk())[2:5]
    )
    
    
    output$tabel_banjar_rekap <-
      renderReactable(ftabel(data_tampil(), 
                             filterable = FALSE, searchable = FALSE))
    output$tabel_banjar_tiap_dosen <-
      renderReactable(ftabel(data_cetak()[[input$nama_dosen]], 
                             filterable = FALSE, searchable = FALSE))
    output$tabel_lain <- renderReactable(ftabel(data_mk()[[input$data_lain]]))
    output$tombol_unduh_rekap <- renderUI({
      if (is.null(data_mk())) {
        actionButton("unduh_rekap", "Unduh", icon = icon("download"), 
                     disabled = TRUE)
        showModal(modalDialog("Data yang akan diunduh belum tersedia.
                              Jalankan dulu simulasi beban mengajar Anda.
                              Setelah muncul tabel, baru Anda dapat mengunduh.",
                              title = "Belum Bisa Unduh"
        ))
      } else {
        downloadButton("unduh_rekap", "Unduh", icon = icon("download"), 
                       class = "btn-success")
      }
    })
    
    output$unduh_rekap <- downloadHandler(
      filename = function(){
        req(data_cetak())
        paste0(
          "Beban Mengajar Dosen ", input$nama_prodi, " ",
          gsub(":", "_", round(Sys.time())),
          ".xlsx")
      }, 
      content = function(isi_file){
        req(data_cetak())
        write_xlsx(data_cetak(), isi_file)
      }
    )
    observe({
      showNotification(
        p(paste(
          "Terunduh ",
          paste0(
            "Beban Mengajar Dosen ", input$nama_prodi, " ",
            gsub(":", "_", round(Sys.time())),
            ".xlsx")
        )),
        type = "message"
      )
    }) |> bindEvent(input$unduh_rekap)
  }) |> bindEvent(input$ok_unggah)
  observe({
    req(data_mk())
    data_tampil <<- reactive(
      data_mk()$rekap_sks_tiap_dosen[
        data_mk()$rekap_sks_tiap_dosen$Prodi == input$nama_prodi,]
    )
    daftar_nama_dosen <<- reactive(data_tampil()[['Nama Dosen']])
  }) |> bindEvent(input$ok_unggah)
}

shinyApp(ui = ui, server = server, options = list(
  launch.browser = TRUE,
  display.mode = "normal"
))