# Arranca el Observatorio en esta computadora y lo abre en el navegador.
# Se ejecuta con doble clic en ABRIR_OBSERVATORIO.bat (o con: Rscript iniciar.R).

minimos <- c(officer = "0.6.0", ragg = "1.2.0", png = "0.1-7", xml2 = "1.3.0", shiny = "1.7.5", bslib = "0.6.0", plotly = "4.10.1", DT = "0.28",
             strucchange = "1.5.0", jsonlite = "1.7.0", writexl = "1.4.0", KernSmooth = "2.23",
             forecast = "8.0", MASS = "7.3")
al_dia <- vapply(names(minimos), function(p)
  tryCatch(package_version(unname(getNamespaceVersion(loadNamespace(p)))) >= minimos[[p]],
           error = function(e) FALSE), TRUE)

if (any(!al_dia)) {
  faltan <- names(minimos)[!al_dia]
  repo <- "https://cloud.r-project.org"
  message("Instalando o actualizando paquetes (solo la primera vez): ", paste(faltan, collapse = ", "))
  dep <- unique(unlist(tools::package_dependencies(faltan, db = utils::available.packages(repos = repo), recursive = TRUE)))
  viejos <- rownames(utils::old.packages(repos = repo))
  utils::install.packages(unique(c(faltan, intersect(dep, viejos))), repos = repo)
}

puerto <- as.integer(Sys.getenv("OBSERVATORIO_PUERTO", "7788"))
puerto_libre <- function(p) {
  s <- tryCatch(httpuv::startServer("127.0.0.1", p, list()), error = function(e) NULL)
  if (is.null(s)) return(FALSE)
  httpuv::stopServer(s)
  TRUE
}
if (!puerto_libre(puerto)) {
  message("\nEl puerto ", puerto, " está ocupado: seguramente hay otra ventana del observatorio abierta",
          "\ncon una versión anterior. Esta versión se abre en otro puerto; podés cerrar la otra ventana.")
  puerto <- httpuv::randomPort()
}
message("\nObservatorio de Mortalidad Infantil: http://127.0.0.1:", puerto,
        "\nPara cerrarlo, cerrá esta ventana.\n")
shiny::runApp(".", port = puerto, host = "127.0.0.1",
              launch.browser = Sys.getenv("OBSERVATORIO_SIN_NAVEGADOR") == "")
