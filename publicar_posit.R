# Publica el Observatorio en Posit Connect Cloud (cuenta sanchisivan).
# Se ejecuta con doble clic en PUBLICAR_EN_POSIT.bat.
repo <- "https://cloud.r-project.org"
necesarios <- c("rsconnect", "officer", "ragg", "png", "xml2")
instalado <- function(p) requireNamespace(p, quietly = TRUE)
faltan <- necesarios[!vapply(necesarios, instalado, TRUE)]
if (length(faltan)) {
  message("Instalando paquetes: ", paste(faltan, collapse = ", "))
  utils::install.packages(faltan, repos = repo, type = "binary")
  faltan <- necesarios[!vapply(necesarios, instalado, TRUE)]
  if (length(faltan)) stop("No se pudieron instalar: ", paste(faltan, collapse = ", "))
}
archivos <- c("app.R", list.files(c("R", "data", "www"), recursive = TRUE, full.names = TRUE))
message("Publicando ", length(archivos), " archivos en Posit Connect Cloud...")
rsconnect::deployApp(appDir = getwd(), appFiles = archivos,
                     appId = "01a22e15-574d-1e8a-1061-7570f8e4152c",
                     account = "sanchisivan", server = "connect.posit.cloud",
                     launch.browser = FALSE, forceUpdate = TRUE)
message("\nListo: https://connect.posit.cloud/sanchisivan/content/01a22e15-574d-1e8a-1061-7570f8e4152c")
