# ---------------------------------------------------------------------------
# 23_subconjuntos.R
#
# La familia de subconjuntos del corpus, con su regla, su tamano y su
# validacion en una sola tabla.
#
# POR QUE. Un paper de datos no entrega un archivo, entrega un conjunto de
# cortes defendibles y dice para que sirve cada uno. Las reglas estaban
# repartidas entre R/18 (subconjunto limpio), R/03 (red del 18-O), R/19
# (nucleo), R/09 (clases de cuenta) y R/15 (cargos). Este script las reune,
# verifica que los tamanos cuadren entre si y produce la tabla que va al
# paper y al sitio.
#
# LO QUE NO HACE. No redefine ninguna regla. Si un numero de aca no coincide
# con el del script que lo origino, el error esta aca y hay que mirarlo, no
# ajustar la cifra.
#
# Las ocho cortes y para que sirve cada uno:
#
#   completo       Todo lo recolectado. Es la unidad de deposito y la unica
#                  cifra que se puede llamar "el corpus". Sirve para medir la
#                  recoleccion misma, no el estallido.
#   limpio         Regla de R/18: fuera la publicacion que entro por hashtag
#                  de fecha sin vocabulario chileno, y fuera toda publicacion
#                  de cuentas de las comunidades 1, 2 y 8. Es el corte
#                  recomendado para cualquier afirmacion sustantiva sobre
#                  Chile.
#   excluido       El complemento del anterior. No es basura: es un corpus
#                  venezolano de las mismas fechas, y sirve de control.
#   originales     Publicaciones que no son retweet. Es el denominador
#                  correcto cuando se quiere medir produccion y no
#                  circulacion.
#   textos_unicos  Textos distintos entre las originales. Separa la autoria
#                  de la repeticion literal, que incluye el copiado manual y
#                  las cuentas que publican lo mismo muchas veces.
#   red_18oct      Las publicaciones del 18 de octubre que forman la red de
#                  retweets, y las cuentas que la componen. Es la unidad de
#                  cualquier analisis estructural.
#   nucleo         Las cuentas mas amplificadas de ese dia, conectadas por
#                  audiencia compartida (R/19). Es lo unico que se nombra en
#                  el sitio, porque son actores publicos de la conversacion.
#   escalables     Cuentas con suficiente actividad para estimarles una
#                  posicion. Es el denominador de cualquier modelo de escala.
#   cargos         Cuentas de cargos publicos identificadas en el padron.
#
# Entradas: data/processed/tabla_analisis.parquet
#           data/processed/subconjunto_limpio.parquet
#           data/processed/corpus_18oct_comunidades.parquet
#           data/processed/nodos_18oct.parquet
#           data/processed/clasificacion_cuentas.parquet
#           data/cuentas_politicas.csv
#           output/tablas/nucleo_nodos.csv
# Salidas : output/tablas/subconjuntos.csv
#           output/tablas/subconjuntos_validacion.csv
#           docs/datos/subconjuntos.js
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({
  library(arrow); library(stringi); library(jsonlite)
})
setDTthreads(0L)

RUTA_JS <- "docs/datos/subconjuntos.js"

MIN_ORIG_ESCALA <- 5L   # publicaciones originales para estimar una posicion

# Los mismos marcadores de R/18. Son deliberadamente independientes de las
# reglas de exclusion, para que la validacion no sea circular.
MARCA_CL <- paste0("we[oó]n|hue[oó]n|\\bwn\\b|\\bwea\\b|cachai|\\bpo\\b|\\bpoh\\b|",
                   "altiro|al tiro|\\bfome\\b|bac[aá]n|cu[aá]tico|\\bpacos?\\b|",
                   "carrete|la raja|\\bluca\\b|\\bcachar\\b|\\bpololo|micro\\b")
MARCA_VE <- paste0("venezuela|caracas|chavism|chavista|maduro|guaid[oó]|",
                   "bolivarian|maracaibo|psuv|telesur|cne\\b|zulia|t[aá]chira")
PAT_LUGAR_CL <- paste0("chile|santiago|valpara|concepci|antofagasta|temuco|iquique|",
                       "serena|rancagua|talca|puerto montt|arica|coquimbo|chill|",
                       "osorno|valdivia|calama|copiap|punta arenas|vi.a del mar")

# ---------------------------------------------------------------------------
# 1. Corpus y marca de limpieza
# ---------------------------------------------------------------------------

x <- cronometrar("Leyendo la tabla de analisis", as.data.table(read_parquet(
  file.path(RUTA_PROC, "tabla_analisis.parquet"),
  col_select = c("status_id", "screen_name", "retweet_screen_name", "is_retweet",
                 "lang", "country", "location", "dia_cl"))))
x[, status_id := as.character(status_id)]
N_COMPLETO <- nrow(x)
message(sprintf("Corpus completo: %s publicaciones, %s cuentas emisoras",
                format(N_COMPLETO, big.mark = "."),
                format(uniqueN(x$screen_name), big.mark = ".")))

lim <- as.data.table(read_parquet(file.path(RUTA_PROC, "subconjunto_limpio.parquet")))
lim[, status_id := as.character(status_id)]
stopifnot(nrow(lim) == N_COMPLETO)
x[lim, limpio := i.limpio, on = "status_id"]
stopifnot(!anyNA(x$limpio))

# El autor es quien escribio: para un retweet, la cuenta retuiteada.
x[, autor := fifelse(is_retweet & !is.na(retweet_screen_name) &
                     retweet_screen_name != "", retweet_screen_name, screen_name)]

# ---------------------------------------------------------------------------
# 2. Los cortes
# ---------------------------------------------------------------------------

co18 <- as.data.table(read_parquet(
  file.path(RUTA_PROC, "corpus_18oct_comunidades.parquet"),
  col_select = c("status_id", "text", "is_retweet", "autor")))
co18[, status_id := as.character(status_id)]

nodos  <- as.data.table(read_parquet(file.path(RUTA_PROC, "nodos_18oct.parquet")))
nucleo <- fread(file.path(RUTA_TAB, "nucleo_nodos.csv"), encoding = "UTF-8")
est    <- fread(file.path(RUTA_TAB, "estructura_datos.csv"), encoding = "UTF-8")
clas   <- as.data.table(read_parquet(file.path(RUTA_PROC, "clasificacion_cuentas.parquet")))
pol    <- fread(file.path(RUTA_PROY, "data", "cuentas_politicas.csv"), encoding = "UTF-8")

# Textos unicos entre las originales. Se normaliza espacio y mayusculas antes
# de comparar, porque la repeticion real no respeta ni lo uno ni lo otro.
orig18 <- co18[is_retweet == FALSE]
orig18[, txt_n := stri_trans_tolower(stri_replace_all_regex(text, "\\s+", " "))]

# Cuentas con actividad suficiente para estimarles una posicion.
act <- x[is_retweet == FALSE, .(originales = .N), by = .(cuenta = screen_name)]
escalables <- act[originales >= MIN_ORIG_ESCALA]

SUB <- rbindlist(list(
  data.table(clave = "completo", nombre = "Corpus completo", unidad = "publicaciones",
             n = N_COMPLETO,
             regla = "Todo lo recolectado entre el 11 y el 29 de octubre de 2019 con las 49 consultas.",
             uso = "Unidad de depósito. Mide la recolección, no el evento."),
  data.table(clave = "limpio", nombre = "Subconjunto limpio", unidad = "publicaciones",
             n = x[limpio == TRUE, .N],
             regla = "Fuera la publicación con hashtag de fecha y sin vocabulario chileno, y fuera toda publicación de cuentas de las comunidades 1, 2 y 8 de la red del 18-O.",
             uso = "Corte recomendado para cualquier afirmación sustantiva sobre Chile."),
  data.table(clave = "excluido", nombre = "Material excluido", unidad = "publicaciones",
             n = x[limpio == FALSE, .N],
             regla = "El complemento del subconjunto limpio.",
             uso = "Corpus venezolano de las mismas fechas. Sirve de control, no es descarte."),
  data.table(clave = "originales", nombre = "Publicaciones originales", unidad = "publicaciones",
             n = x[is_retweet == FALSE, .N],
             regla = "Publicaciones que no son retweet, en todo el corpus.",
             uso = "Denominador correcto para medir producción en vez de circulación."),
  data.table(clave = "textos_corpus", nombre = "Textos únicos del corpus", unidad = "textos",
             n = est[columna == "text", n_unicos],
             regla = "Valores distintos de la columna de texto en el corpus completo. Un retweet repite el texto del original, de modo que el conteo colapsa las copias.",
             uso = "Denominador correcto para cualquier medida de vocabulario o de discurso."),
  data.table(clave = "textos_unicos", nombre = "Textos únicos del 18-O", unidad = "textos",
             n = uniqueN(orig18$txt_n),
             regla = "Textos distintos, normalizados por espacio y mayúsculas, entre las publicaciones originales del 18 de octubre.",
             uso = "Separa autoría de repetición literal."),
  data.table(clave = "dia_18oct", nombre = "Publicaciones del 18 de octubre", unidad = "publicaciones",
             n = x[as.Date(dia_cl) == as.Date("2019-10-18"), .N],
             regla = "Todas las publicaciones del 18 de octubre de 2019, hora de Chile.",
             uso = "Denominador del día del estallido."),
  data.table(clave = "red_18oct_pub", nombre = "Publicaciones de la red del 18-O", unidad = "publicaciones",
             n = nrow(co18),
             regla = "Publicaciones del 18 de octubre cuyo autor o emisor tiene comunidad asignada, o sea que está en la red podada a coreness >= 2. No son todas las del día.",
             uso = "Insumo de la red de retweets de ese día."),
  data.table(clave = "red_18oct_cuentas", nombre = "Cuentas de la red del 18-O", unidad = "cuentas",
             n = nrow(nodos),
             regla = "Cuentas con coreness >= 2 en la red de retweets del 18 de octubre.",
             uso = "Unidad de cualquier análisis estructural."),
  data.table(clave = "nucleo", nombre = "Núcleo de la red", unidad = "cuentas",
             n = nrow(nucleo),
             regla = "Cuentas con 100 o más retweets recibidos ese día, fuera de las comunidades 1, 2 y 8, conectadas por audiencia compartida y podadas a los 6 vínculos más fuertes por cuenta.",
             uso = "Actores públicos de la conversación. Es lo único que se nombra."),
  data.table(clave = "escalables", nombre = "Cuentas escalables", unidad = "cuentas",
             n = nrow(escalables),
             regla = sprintf("Cuentas con %d o más publicaciones originales en el corpus.", MIN_ORIG_ESCALA),
             uso = "Denominador de cualquier modelo de escala o de posición."),
  data.table(clave = "cargos", nombre = "Cuentas de cargos públicos", unidad = "cuentas",
             n = nrow(pol),
             regla = "Padrón de diputados, senadores y ministros con cuenta verificada (R/08a, R/09).",
             uso = "Subconjunto con atributos externos de partido, cámara y bloque.")
))
SUB[, pct_corpus := fifelse(unidad == "publicaciones",
                            round(100 * n / N_COMPLETO, 2), NA_real_)]

# --- Cuadratura: los cortes tienen que sumar lo que dicen sumar -------------
message("\n== Cuadratura ==")
# format(big.mark) sobre un logico avisa que el separador de miles y el
# decimal coinciden, que es ruido: solo se formatea cuando hay numeros.
chk <- function(etiqueta, a, b) {
  ok <- isTRUE(a == b)
  det <- if (is.numeric(a) && is.numeric(b))
           sprintf("  (%s vs %s)", format(a, big.mark = "."), format(b, big.mark = "."))
         else ""
  message(sprintf("  %-48s %s%s", etiqueta, if (ok) "OK" else "NO CUADRA", det))
  ok
}
ok1 <- chk("limpio + excluido = completo",
           SUB[clave == "limpio", n] + SUB[clave == "excluido", n], N_COMPLETO)
ok2b <- chk("textos unicos del corpus <= publicaciones originales",
            SUB[clave == "textos_corpus", n] <= SUB[clave == "originales", n], TRUE)
ok2 <- chk("textos unicos <= originales del 18-O",
           SUB[clave == "textos_unicos", n] <= nrow(orig18), TRUE)
ok3 <- chk("nucleo <= cuentas de la red del 18-O",
           SUB[clave == "nucleo", n] <= SUB[clave == "red_18oct_cuentas", n], TRUE)
ok4 <- chk("red del 18-O <= publicaciones del 18 de octubre",
           SUB[clave == "red_18oct_pub", n] <= SUB[clave == "dia_18oct", n], TRUE)
message(sprintf("  %-46s %.1f%%", "cobertura de la red sobre el dia",
                100 * SUB[clave == "red_18oct_pub", n] / SUB[clave == "dia_18oct", n]))
if (!all(ok1, ok2, ok2b, ok3, ok4)) warning("Algun corte no cuadra: revisar antes de citar la tabla.")

fwrite(SUB, file.path(RUTA_TAB, "subconjuntos.csv"))
message("  tabla  -> subconjuntos.csv")
print(SUB[, .(clave, unidad, n, pct_corpus)])

# ---------------------------------------------------------------------------
# 3. Validacion de los cortes de publicaciones
# ---------------------------------------------------------------------------
#
# Los seis indicadores de R/18, aplicados ahora a cada corte. Ninguno usa los
# terminos de las reglas de exclusion: si el corte limpio es mas chileno que
# el completo en indicadores que no intervinieron en construirlo, la regla
# hizo lo que dice hacer.

tl <- stri_trans_tolower(x$location)
x[, `:=`(loc_cl = stri_detect_regex(tl, PAT_LUGAR_CL),
         loc_ve = stri_detect_regex(tl, MARCA_VE))]
rm(tl); invisible(gc())

# Los marcadores lexicos piden el texto, que no esta en tabla_analisis. Se
# calculan sobre el 18 de octubre, que es el dia con texto disponible, y se
# dice explicitamente que es ese dia y no el corpus entero.
t18 <- stri_trans_tolower(co18$text)
co18[, `:=`(ml_cl = stri_detect_regex(t18, MARCA_CL),
            ml_ve = stri_detect_regex(t18, MARCA_VE))]
rm(t18); invisible(gc())

ind <- function(d, etiqueta) {
  geo <- d[!is.na(country) & country != ""]
  loc <- d[!is.na(location) & location != ""]
  data.table(
    conjunto = etiqueta,
    publicaciones = nrow(d),
    pais_chile = if (nrow(geo)) round(100 * mean(geo$country == "Chile"), 1) else NA_real_,
    ubic_chile = if (nrow(loc)) round(100 * mean(loc$loc_cl, na.rm = TRUE), 1) else NA_real_,
    ubic_venezuela = if (nrow(loc)) round(100 * mean(loc$loc_ve, na.rm = TRUE), 1) else NA_real_,
    idioma_es = round(100 * mean(d$lang == "es", na.rm = TRUE), 1),
    con_geo = round(100 * nrow(geo) / nrow(d), 2),
    con_ubic = round(100 * nrow(loc) / nrow(d), 2))
}

VAL <- rbind(
  ind(x, "Corpus completo"),
  ind(x[limpio == TRUE], "Subconjunto limpio"),
  ind(x[limpio == FALSE], "Material excluido"),
  ind(x[is_retweet == FALSE], "Publicaciones originales"),
  ind(x[as.Date(dia_cl) == as.Date("2019-10-18")], "18 de octubre"),
  ind(x[as.Date(dia_cl) == as.Date("2019-10-18") & limpio == TRUE],
      "18 de octubre, limpio"))

# Los marcadores lexicos, solo donde hay texto.
lim18 <- x[as.Date(dia_cl) == as.Date("2019-10-18") & limpio == TRUE, status_id]
co18[, es_limpio := status_id %in% lim18]

lex <- rbindlist(list(
  data.table(conjunto = "18 de octubre, todo",
             publicaciones = nrow(co18),
             marcador_chileno = round(100 * mean(co18$ml_cl), 2),
             marcador_venezolano = round(100 * mean(co18$ml_ve), 2)),
  data.table(conjunto = "18 de octubre, limpio",
             publicaciones = co18[es_limpio == TRUE, .N],
             marcador_chileno = round(100 * mean(co18[es_limpio == TRUE]$ml_cl), 2),
             marcador_venezolano = round(100 * mean(co18[es_limpio == TRUE]$ml_ve), 2)),
  data.table(conjunto = "18 de octubre, excluido",
             publicaciones = co18[es_limpio == FALSE, .N],
             marcador_chileno = round(100 * mean(co18[es_limpio == FALSE]$ml_cl), 2),
             marcador_venezolano = round(100 * mean(co18[es_limpio == FALSE]$ml_ve), 2)),
  data.table(conjunto = "18 de octubre, originales",
             publicaciones = nrow(orig18),
             marcador_chileno = round(100 * mean(orig18$status_id %in%
                                      co18[ml_cl == TRUE, status_id]), 2),
             marcador_venezolano = round(100 * mean(orig18$status_id %in%
                                         co18[ml_ve == TRUE, status_id]), 2))))

fwrite(lex, file.path(RUTA_TAB, "subconjuntos_lexico.csv"))
fwrite(VAL, file.path(RUTA_TAB, "subconjuntos_validacion.csv"))
message("  tabla  -> subconjuntos_validacion.csv")
message("\n== Validacion por corte ==")
print(VAL)
message("\n== Marcadores lexicos (solo donde hay texto) ==")
print(lex)

# ---------------------------------------------------------------------------
# 4. Composicion por cuenta de los cortes de cuentas
# ---------------------------------------------------------------------------

clas[, cl := tolower(cuenta)]
nucleo[, cl := tolower(cuenta)]
pol[, cl := tolower(cuenta)]
nodos[, cl := tolower(cuenta)]

comp_clase <- function(cls, etiqueta) {
  t <- clas[cl %in% cls, .N, by = clase][order(-N)]
  t[, `:=`(conjunto = etiqueta, pct = round(100 * N / sum(N), 1))][]
}
CLASES <- rbind(
  comp_clase(nodos$cl,  "Cuentas de la red del 18-O"),
  comp_clase(nucleo$cl, "Núcleo de la red"),
  comp_clase(pol$cl,    "Cargos públicos"))
message("\n== Composicion por clase de cuenta ==")
print(dcast(CLASES, conjunto ~ clase, value.var = "pct", fill = 0))

# ---------------------------------------------------------------------------
# 5. Datos para el sitio
# ---------------------------------------------------------------------------

ES <- list(
  cortes     = lapply(seq_len(nrow(SUB)), function(i) as.list(SUB[i])),
  validacion = lapply(seq_len(nrow(VAL)), function(i) as.list(VAL[i])),
  lexico     = lapply(seq_len(nrow(lex)), function(i) as.list(lex[i])),
  clases     = lapply(seq_len(nrow(CLASES)), function(i) as.list(CLASES[i])),
  n_corpus   = N_COMPLETO)

dir.create(dirname(RUTA_JS), showWarnings = FALSE, recursive = TRUE)
writeLines(c("// Generado por R/23_subconjuntos.R -- no editar a mano.",
             paste0("window.SUB = ",
                    toJSON(ES, auto_unbox = TRUE, digits = 4, na = "null"), ";")),
           RUTA_JS, useBytes = TRUE)
message("\nEscrito: ", RUTA_JS, " (", file.size(RUTA_JS), " bytes)")
