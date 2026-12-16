.pkgglobalenv <- new.env(parent = emptyenv())

.cof_url <- "https://researcharchive.calacademy.org/research/ichthyology/catalog/fishcatmain.asp"

#Get Internal Version
.fetch_cof_version <- function(timeout = 5) {
  op <- options(timeout = timeout)
  on.exit(options(op), add = TRUE)
  
  con <- url(.cof_url)
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  
  homeCOF <- readLines(con, warn = FALSE)
  versionLine <- grep("version of", homeCOF)[1]
  if (is.na(versionLine)) return(NA_character_)  # page layout changed
  
  txt <- rvest::html_text(xml2::read_html(homeCOF[versionLine]))
  trimws(strsplit(txt, " - |  ")[[1]][2])
}

get_cof_version <- function(refresh = FALSE) {
  if (!refresh && !is.null(.pkgglobalenv$cof_version)) {
    return(.pkgglobalenv$cof_version)
  }
  v <- tryCatch(
    .fetch_cof_version(),
    error   = function(e) NA_character_,
    warning = function(w) NA_character_
  )
  if (!is.na(v)) assign("cof_version", v, envir = .pkgglobalenv)
  v
}

.onAttach <- function(libname, pkgname) {
  # Only go online in interactive sessions, so R CMD check never hits the network
  cof_version <- if (interactive()) get_cof_version() else NA_character_
  
  version_msg <- if (is.na(cof_version)) {
    "Catalog of Fishes version could not be accessed. Check your internet connection."
  } else {
    paste0("Catalog of Fishes ", cof_version)
  }
  
  today <- Sys.Date()#get date
  packageStartupMessage(
    "Welcome to rcatfish: Access to the California Academy of Sciences ",
    "Eschmeyer's Catalog of Fishes\n",
    version_msg, "\n",
    "If you use this package please cite both:\n\n",
    "This R package: Borstein, S.R., Dominy, B.E. & O'Meara, B.C. (2026) ",
    "rcatfish: An R interface to the California Academy of Sciences ",
    "Eschmeyer's Catalog of Fishes. Available at: https://github.com/sborstein/rcatfish.\n\n",
    "Catalog of Fishes: Fricke, R., Eschmeyer, W.N. & van der Laan, R. ",
    format(today, "%Y"), ". Catalog of Fishes: Genera, Species, References. ",
    "Available at: ", .cof_url, ". Electronic version accessed ",
    format(today, "%d %m %Y"), "."
  )
}