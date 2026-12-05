# ---------------------------------------------------------------------------
# 26_nombre_posterior.R
#
# Cuando se impuso el nombre, despues de que termina el corpus.
#
# EL PROBLEMA. El corpus llega hasta el 29 de octubre de 2019, de modo que
# puede mostrar que "estallido social" era marginal mientras ocurria el
# evento, pero no puede mostrarlo imponerse. Sin esa segunda mitad el
# argumento queda a medias: alguien puede responder que la frase simplemente
# no se habia acunado todavia y que nadie la impuso.
#
# POR QUE WIKIPEDIA. Se probo primero con GDELT, que indexa prensa, y su
# cobertura de medios chilenos para esta frase en 2019 es de dos articulos en
# once meses, o sea inservible. El registro de renombres de Wikipedia si
# sirve y tiene tres virtudes. Es publico y fechado al segundo. El titulo de
# un articulo es una decision colectiva sobre como se llama una cosa, que es
# exactamente el objeto de interes. Y la discusion que precede a cada
# renombre queda archivada, de modo que se puede leer por que se decidio.
#
# LO QUE NO ES. No es una medida de uso. Es una marca de consolidacion, o sea
# del momento en que el nombre se vuelve el titulo por defecto en la obra de
# referencia mas consultada en espanol. Conviene presentarlo asi y no como un
# indicador de frecuencia.
#
# Salida: output/tablas/nombre_renombres.csv
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({library(data.table); library(jsonlite)})

API <- "https://es.wikipedia.org/w/api.php"
UA  <- "name-history-check/1.0"

# La cadena se sigue hacia adelante desde el titulo con que nacio el articulo.
# No se puede pedir "los renombres hacia este titulo" en una sola llamada, asi
# que se consulta cada titulo conocido de la cadena y se une el resultado.
TITULOS <- c(
  "Protestas en Santiago de Chile de octubre de 2019",
  "Protestas en Chile de 2019",
  "Crisis en Chile de 2019",
  "Protestas en Chile de 2019-presente",
  "Protestas en Chile de 2019-2020",
  "Protestas en Chile contra la desigualdad",
  "Estallido social",
  "Estallido social de Chile",
  "Estallido social en Chile")

mover <- function(t) {
  u <- sprintf("%s?action=query&list=logevents&letype=move&letitle=%s&format=json&lelimit=50&ledir=newer",
               API, URLencode(t, reserved = TRUE))
  r <- tryCatch(fromJSON(u), error = function(e) NULL)
  ev <- r$query$logevents
  if (is.null(ev) || !length(ev)) return(NULL)
  data.table(fecha = as.Date(substr(ev$timestamp, 1, 10)),
             desde = ev$title, hacia = ev$params$target_title)
}

Sys.setenv(http_proxy = Sys.getenv("http_proxy"))
options(HTTPUserAgent = UA)

ren <- rbindlist(lapply(TITULOS, function(t) { Sys.sleep(1); mover(t) }), fill = TRUE)
ren <- unique(ren)[order(fecha)]

# El 27 de octubre de 2019 aparece un movimiento a un titulo de Argentina. No
# pertenece a esta cadena: es otro articulo que paso por el mismo titulo.
ren <- ren[!grepl("Argentina", hacia)]

ren[, dias_desde_18oct := as.integer(fecha - as.Date("2019-10-18"))]
ren[, dentro_del_corpus := fecha <= as.Date("2019-10-29")]
ren[, nombra_estallido := grepl("Estallido social", hacia)]

fwrite(ren, file.path(RUTA_TAB, "nombre_renombres.csv"))
message("  tabla  -> nombre_renombres.csv")
print(ren)

primero <- ren[nombra_estallido == TRUE][order(fecha)][1]
if (nrow(primero) && !is.na(primero$fecha)) {
  message(sprintf(
    "\nEl articulo pasa a llamarse '%s' el %s, %d dias despues del 18 de octubre\ny %d dias despues de que termina el corpus.",
    primero$hacia, format(primero$fecha, "%d de %B de %Y"),
    primero$dias_desde_18oct,
    as.integer(primero$fecha - as.Date("2019-10-29"))))
}
message(sprintf("\nTitulos que tuvo el articulo mientras el corpus estaba abierto: %s",
                paste(unique(ren[dentro_del_corpus == TRUE, hacia]), collapse = " | ")))
