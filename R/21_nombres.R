# ---------------------------------------------------------------------------
# 21_nombres.R
#
# El nombre del evento, al minuto.
#
# Motivacion: la nota C22-NI-037 del CEP (Belmar, Ossa, Mascareno, Henriquez
# y Rozas, 25 de octubre de 2026) sostiene que "estallido social" fue una
# descripcion externa y que los participantes se autodescribieron como
# #ChileDespierta. Para la parte de Twitter usa el archivo de trending
# topics, o sea las listas de los diez temas mas comentados, y su nota al
# pie 4 declara dos limites: no revisaron publicaciones individuales en
# redes sociales y no pudieron filtrar por hora.
#
# Este corpus permite las dos cosas. Lo que sigue mide, dentro de la
# conversacion y al segundo, cuando se activo cada nombre candidato.
#
# Entrada : data/processed/tw_chile_social_crisis.csv  (6.119.933 filas)
# Salidas : data/processed/nombres_minuto.parquet      (cache del barrido)
#           docs/datos/nombres.js                      (datos del sitio)
#
# Nota sobre el contenido: por los terminos de servicio de X no se publica
# el texto de las publicaciones. A docs/ solo salen series temporales y
# marcas derivadas, igual que en el resto del sitio.
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({library(data.table); library(arrow); library(jsonlite)})
setDTthreads(0L)

RUTA_CSV   <- file.path(RUTA_PROC, "tw_chile_social_crisis.csv")
RUTA_CACHE <- file.path(RUTA_PROC, "nombres_minuto.parquet")
RUTA_JS    <- "docs/datos/nombres.js"
TZ         <- "America/Santiago"

# Los nombres candidatos del evento, mas los hechos puntuales que la nota
# del CEP menciona como lo que si estaba en el top-10, mas dos marcos de
# reclamo como referencia de escala.
#
# ADVERTENCIA DE CONTAMINACION. El corpus se armo con 49 consultas. La
# frecuencia de un termino que ES una de esas consultas no mide su uso en
# Twitter sino la intensidad con que se lo fue a buscar, asi que no es
# comparable con la de un termino que no lo es. Los terminos marcados abajo
# en CONSULTAS quedan en el analisis como contexto de la recoleccion, nunca
# como denominador de una comparacion.
#
# Hay un segundo caso, mas sutil: un termino que no es consulta pero que
# aparece POR CONTENCION dentro de una que si lo es. "guerra" matchea
# dentro de "#noestamosenguerra". Antes del arreglo "guerra" sumaba 264.743
# publicaciones con su peak de 13.150 en la misma hora en que
# "#noestamosenguerra" llegaba a 12.248, o sea que medi el hashtag y le
# puse otro nombre. Para esos casos se borra la consulta del texto antes de
# buscar el termino, lo que deja los usos genuinos de la palabra y descarta
# los que son solo la etiqueta.
TERMINOS <- list(
  estallido_social  = "estallido social",
  estallido         = "estallido",
  hash_estallido    = "#estallido",
  chiledespierta    = "#chiledespierta",
  chiledesperto     = "#chiledespert[oó]",
  chile_desperto    = "chile despert[oó]",
  despertamos       = "despertamos|despertar",
  revuelta          = "revuelta",
  rebelion          = "rebeli[oó]n",
  revolucion        = "revoluci[oó]n",
  guerra            = "guerra",          # se busca sobre txt sin el hashtag
  noestamosenguerra = "#noestamosenguerra",
  evasionmasiva     = "#evasi[oó]nmasiva",
  paronacional      = "#paronacional",
  cacerolazo        = "cacerolazo|cacerolea|#cacerol",
  renunciapinera    = "#renunciapi[ñn]era",
  toquedequeda      = "#toquedequeda",
  marchadelmillon   = "#marchadelmill[oó]n",
  figueroa          = "figueroa",
  dignidad          = "dignidad",
  abuso             = "abuso|abusiv"
)

# Terminos que son una de las 49 consultas de la recoleccion. Su volumen es
# un artefacto del muestreo. Se informan, no se comparan.
CONSULTAS <- c("chiledesperto", "noestamosenguerra", "evasionmasiva",
               "paronacional", "renunciapinera", "toquedequeda",
               "marchadelmillon")

# Terminos que no son consulta pero que una consulta contiene como
# subcadena. Para cada uno, la consulta que hay que borrar del texto antes
# de buscarlo. Se verifico el resto de los 21 terminos contra las 49
# consultas de data/externos/consultas_originales.csv y no hay otros casos.
CONTENIDOS <- list(guerra = "#noestamosenguerra")

# Hitos que reporta la nota del CEP, para dibujar la curva real debajo de
# ellos. Hora de Chile.
HITOS_CEP <- data.table(
  t     = c("2019-10-19 11:45", "2019-10-19 12:34", "2019-10-19 13:04"),
  etiq  = c("Cita de Figueroa publicada",
            "#ChileDesperto entra al top-10",
            "#ChileDesperto llega al primer lugar"),
  fuente = "C22-NI-037"
)

# ---------------------------------------------------------------------------
# 1. Barrido unico sobre el corpus completo
# ---------------------------------------------------------------------------

barrer <- function() {
  d <- cronometrar("Leyendo el CSV completo", fread(
    RUTA_CSV,
    select = c("created_at", "text", "is_retweet", "screen_name",
               "retweet_screen_name", "retweet_created_at"),
    colClasses = c(created_at = "character", retweet_created_at = "character"),
    showProgress = FALSE, encoding = "UTF-8"))

  iso <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # Dos relojes distintos, y la diferencia importa:
  #   ts_pub = cuando aparecio esta publicacion en el corpus (circulacion)
  #   ts_aut = cuando se escribio el original (autoria). Para un retweet es
  #            la hora del tweet retwitteado, que puede ser de anos antes.
  d[, ts_pub := iso(created_at)]
  d[, ts_aut := iso(fifelse(is_retweet & !is.na(retweet_created_at) &
                            retweet_created_at != "",
                            retweet_created_at, created_at))]
  d[, autor := fifelse(is_retweet & !is.na(retweet_screen_name) &
                       retweet_screen_name != "", retweet_screen_name, screen_name)]
  d[, txt := tolower(text)]
  invisible(gc())

  minuto <- vector("list", length(TERMINOS))
  primer <- vector("list", length(TERMINOS))

  for (k in seq_along(TERMINOS)) {
    nm <- names(TERMINOS)[k]
    # Si una consulta contiene al termino como subcadena, se la borra del
    # texto primero: lo que queda son los usos de la palabra que no son la
    # etiqueta con que se recolecto.
    tx <- if (!is.null(CONTENIDOS[[nm]]))
            gsub(CONTENIDOS[[nm]], " ", d$txt, fixed = TRUE) else d$txt
    i  <- grepl(TERMINOS[[nm]], tx, perl = TRUE)
    message(sprintf("  %-18s %9d%s", nm, sum(i),
                    if (nm %in% CONSULTAS) "   (es consulta)" else ""))
    if (!any(i)) next
    sub <- d[i, .(ts_pub, ts_aut, is_retweet, autor)]

    minuto[[k]] <- sub[, .(termino = nm, n = .N),
      by = .(min = as.POSIXct(floor(as.numeric(ts_pub) / 60) * 60,
                              origin = "1970-01-01", tz = "UTC"),
             tipo = fifelse(is_retweet, "rt", "orig"))]

    # primera autoria, y primera autoria que no sea reciclaje de un tweet
    # anterior a la ventana de recoleccion
    o <- sub[order(ts_aut)]
    primer[[k]] <- data.table(
      termino        = nm,
      primera        = o$ts_aut[1],
      primera_rt     = o$is_retweet[1],
      primera_en_oct = o[ts_aut >= as.POSIXct("2019-10-01", tz = "UTC"), ts_aut][1],
      total          = nrow(sub),
      orig           = sub[is_retweet == FALSE, .N])
  }

  list(minuto = rbindlist(minuto, use.names = TRUE),
       primer = rbindlist(primer, use.names = TRUE))
}

if (file.exists(RUTA_CACHE) && !isTRUE(getOption("nombres.rebarrer"))) {
  message("Usando el cache del barrido: ", RUTA_CACHE)
  mi     <- as.data.table(read_parquet(RUTA_CACHE))
  primer <- as.data.table(read_parquet(sub("\\.parquet$", "_primer.parquet", RUTA_CACHE)))
} else {
  r <- barrer()
  mi <- r$minuto; primer <- r$primer
  write_parquet(mi,     RUTA_CACHE)
  write_parquet(primer, sub("\\.parquet$", "_primer.parquet", RUTA_CACHE))
}
mi[, min := as.POSIXct(min, tz = "UTC")]

# ---------------------------------------------------------------------------
# 2. Agregados para el sitio
# ---------------------------------------------------------------------------

r3 <- function(x, n = 2) round(as.numeric(x), n)
hcl <- function(x, fmt = "%Y-%m-%d %H:%M") format(x, tz = TZ, format = fmt)

# Las series van a dibujarse como lineas, asi que tienen que ir ordenadas y
# con la rejilla completa: una hora sin publicaciones es un cero, no un dato
# ausente, y si se omite la linea lo cruza como si hubiera continuidad. En
# escala logaritmica Plotly deja el cero como hueco, que es justo lo correcto.
rejilla <- function(dt, col, desde, hasta, paso) {
  g <- seq(as.POSIXct(desde, tz = TZ), as.POSIXct(hasta, tz = TZ), by = paso)
  full <- CJ(termino = unique(dt$termino), t = g, unique = TRUE)
  out <- dt[, .(termino, t = get(col), n)][full, on = .(termino, t)]
  out[is.na(n), n := 0L]
  setorder(out, termino, t)
  out[]
}

# (a) serie horaria, 14 al 22 de octubre: la ventana donde se decide el nombre
h <- mi[, .(n = sum(n)), by = .(termino,
        h = as.POSIXct(format(min, tz = TZ, "%Y-%m-%d %H:00:00"), tz = TZ))]
hv <- rejilla(h, "h", "2019-10-14 00:00", "2019-10-22 23:00", "hour")

# (b) 18 y 19 de octubre en bloques de 10 minutos, para mirar los hitos del CEP
m10 <- mi[, .(n = sum(n)), by = .(termino,
          t10 = as.POSIXct(floor(as.numeric(min) / 600) * 600,
                           origin = "1970-01-01", tz = "UTC"))]
m10[, t10 := as.POSIXct(format(t10, tz = TZ, "%Y-%m-%d %H:%M:%S"), tz = TZ)]
m10v <- rejilla(m10, "t10", "2019-10-18 00:00", "2019-10-19 23:50", "10 min")

# (c) totales y primeras apariciones
#
# Hay que distinguir dos relojes o la tabla miente. "primera_pub" es la
# primera vez que el termino aparece dentro de la recoleccion, y sale de la
# serie por minuto, de modo que siempre cae en la ventana del 11 al 29 de
# octubre. "primera" es la primera autoria recuperada, que para un retweet
# es la hora del original y puede ser de anos antes: #ChileDesperto llega
# asi a julio de 2016, reciclado del No+AFP. La columna "antes_ventana"
# marca justamente ese caso, en que la etiqueta ya existia.
pub1 <- mi[, .(primera_pub = min(min)), by = termino]
primer[pub1, primera_pub := i.primera_pub, on = "termino"]
primer[, `:=`(
  primera_pub_cl = hcl(primera_pub, "%Y-%m-%d %H:%M:%S"),
  primera_cl     = hcl(primera,     "%Y-%m-%d %H:%M:%S"),
  antes_ventana  = primera < as.POSIXct("2019-10-11", tz = "UTC"))]

ES <- list(
  horas = lapply(split(hv, hv$termino), function(x)
    list(t = hcl(x$t), n = x$n)),
  min10 = lapply(split(m10v, m10v$termino), function(x)
    list(t = hcl(x$t), n = x$n)),
  totales = lapply(seq_len(nrow(primer)), function(i) with(primer[i], list(
    term = termino, total = total, orig = orig,
    primera_pub = primera_pub_cl, primera_aut = primera_cl,
    antes_ventana = antes_ventana, primera_rt = primera_rt,
    consulta = termino %in% CONSULTAS))),
  hitos = lapply(seq_len(nrow(HITOS_CEP)), function(i) with(HITOS_CEP[i], list(
    t = t, etiq = etiq, fuente = fuente))),
  n_corpus = 6119933L
)

dir.create(dirname(RUTA_JS), showWarnings = FALSE, recursive = TRUE)
writeLines(c("// Generado por R/21_nombres.R -- no editar a mano.",
             paste0("window.NOM = ",
                    toJSON(ES, auto_unbox = TRUE, digits = 4, na = "null"), ";")),
           RUTA_JS, useBytes = TRUE)

message("\nEscrito: ", RUTA_JS, " (", file.size(RUTA_JS), " bytes)")
primer[, consulta := termino %in% CONSULTAS]
print(primer[order(-total),
             .(termino, consulta, total, orig, primera_pub_cl, antes_ventana)])

# La comparacion que vale: solo entre terminos que no son consulta.
cat("
Solo terminos que NO son consulta, por volumen:
")
print(primer[consulta == FALSE][order(-total), .(termino, total, orig)])
