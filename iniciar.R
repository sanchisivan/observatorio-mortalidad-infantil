# Arranca el Observatorio en esta computadora y lo abre en el navegador.
# Se ejecuta con doble clic en ABRIR_OBSERVATORIO.bat (o con: Rscript iniciar.R).

minimos <- c(shiny = "1.7.5", bslib = "0.6.0", plotly = "4.10.1", DT = "0.28",
             strucchange = "1.5.0", jsonlite = "1.7.0", writexl = "1.4.0")
al_dia <- vapply(names(minimos), function(p)
  tryCatch(utils::packageVersion(p) >= minimos[[p]], error = function(e) FALSE), TRUE)

if (any(!al_dia)) {
  faltan <- names(minimos)[!al_dia]
  repo <- "https://cloud.r-project.org"
  message("Instalando o actualizando paquetes (solo la primera vez): ", paste(faltan, collapse = ", "))
  dep <- unique(unlist(tools::package_dependencies(faltan, db = utils::available.packages(repos = repo), recursive = TRUE)))
  viejos <- rownames(utils::old.packages(repos = repo))
  utils::install.packages(unique(c(faltan, intersect(dep, viejos))), repos = repo)
}

puerto <- as.integer(Sys.getenv("OBSERVATORIO_PUERTO", "7788"))
message("\nObservatorio de Mortalidad Infantil: http://127.0.0.1:", puerto,
        "\nPara cerrarlo, cerrá esta ventana.\n")
shiny::runApp(".", port = puerto, host = "127.0.0.1",
              launch.browser = Sys.getenv("OBSERVATORIO_SIN_NAVEGADOR") == "")
