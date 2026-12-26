fpaket <- function(paket1, ...) {
  nama_paket <- c(paket1, ...)
  for (k in seq_along(nama_paket)) {
    if (isFALSE(suppressWarnings(require(nama_paket[k],
      character.only = TRUE
    )))) {
      install.packages(nama_paket[k],
        repos = "https://cloud.r-project.org"
      )
      library(nama_paket[k], character.only = TRUE)
    }
  }
}

fpaket("readxl", "writexl", "shiny", "bslib", "collapse", "reactable", "tools", 
       "waiter")
jam = function(){
  Sys.time() |> round() |> gsub("WIB", "", x = _) |> gsub(":", ".", x = _) |> gsub(" ", "_", x = _)
}
fbaca_sheets <- function(link_gsheets) {
  if (is.null(link_gsheets) ||
      !grepl("https://docs.google.com/spreadsheets", link_gsheets)) {
    showModal(modalDialog("Kolom input di sini tidak boleh kosong dan harus
                              diisi link Google Sheets.",
                          title = "Salah Input"
    ))
  } else {
    download.file(
      link_gsheets |> gsub("edit.*", "export?format=xlsx", x = _),
      destfile = paste0(getwd(), "/data_plotting_", Sys.Date(), ".xlsx"),
      mode = "wb"
    )
    nama_sheets <- c("plot_ajar", "daftar_dosen", "daftar_bobot_jabatan")
    basis_data_mk <- lapply(nama_sheets, function(x) {
      read_xlsx(paste0(getwd(), "/data_plotting_", Sys.Date(), ".xlsx"), 
                sheet = x)
    })
    names(basis_data_mk) <- nama_sheets
  }
  return(basis_data_mk)
}

fbobot_jabatan <- function(vektor_nama_dosen,
                           metode = c("Sesuai Jabatan", "Sama Rata")) {
  fbobot_jabatan_satu <- function(nama_dosen,
                                  metode_bobot =
                                    c("Sesuai Jabatan", "Sama Rata")) {
    nama_dosen <- trimws(nama_dosen)
    lokasi_nama <- which(trimws(
      dosen_bobot$daftar_dosen$nama_saja) == nama_dosen
      )
    metode <- match.arg(metode_bobot)
    if (metode == "Sesuai Jabatan") {
      bobot <- ifelse(length(lokasi_nama) < 1L, 0L,
        dosen_bobot$daftar_dosen$bobot_jabatan[lokasi_nama]
      )
    } else {
      bobot <- ifelse(length(lokasi_nama) < 1L, 0L, 1L)
    }
    return(bobot)
  }
  vapply(vektor_nama_dosen, fbobot_jabatan_satu, numeric(1))
}

ftabel <- function(dat, ...) {
  reactable(dat,
    pagination = FALSE, striped = TRUE, outlined = TRUE,
    bordered = TRUE, resizable = TRUE, showSortable = TRUE,
    fullWidth = FALSE, defaultColDef = colDef(
      minWidth = 200, maxWidth = 400, align = "left", 
      cell = function(value){
        if(is.numeric(value)) {
          sprintf("%.2f", value)
        } else {value}
      }
    ),
    ...
  )
}
