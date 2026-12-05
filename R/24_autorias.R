# ---------------------------------------------------------------------------
# 24_autorias.R
#
# Quien escribe cada nombre del evento.
#
# POR QUE ESTE SCRIPT. R/21 mide circulacion y R/22 mide posicion en la red.
# Las dos son medidas de exposicion, o sea de por donde pasa un termino. La
# pregunta de autoria es distinta y mas exigente: quien lo ESCRIBIO. Una
# cuenta de prensa puede estar muy expuesta a un termino por el solo hecho de
# que la retuitean mucho; que lo haya acunado es otra cosa.
#
# La afirmacion que se quiere probar es que el nombre que termino imponiendose
# se produjo entre observadores y no entre participantes. Eso se prueba con
# autorias originales y con la clase de la cuenta que las escribio, no con
# retweets.
#
# NORMALIZACION. El conteo crudo no sirve, porque hay 672.258 cuentas
# ciudadanas y 125 de cargos: cualquier termino va a tener mayoria ciudadana.
# Lo que se informa es la razon entre la cuota de autorias de una clase en un
# termino y su cuota en el total de autorias originales del corpus. Uno es lo
# esperado. Esa es la unica cifra comparable entre terminos.
#
# CONTAMINACION. Valen las dos advertencias de R/21. Los terminos que son una
# de las 49 consultas tienen su VOLUMEN inflado por el muestreo, y van
# marcados. El reparto POR CLASE dentro de un termino no sufre ese problema,
# porque la consulta determina cuantas filas hay y no quien las escribio. La
# correccion por contencion de "guerra" dentro de #NoEstamosEnGuerra se aplica
# igual que alla.
#
# SOBRE EL TEXTO. Se escribe un archivo local con el texto de las autorias
# originales de "estallido social", para codificarlas a mano. Ese archivo NO
# se versiona ni sale a docs/, por los terminos de servicio de X. A las
# salidas publicas solo van conteos.
#
# Entrada : data/processed/tw_chile_social_crisis.csv
#           data/processed/clasificacion_cuentas.parquet
#           data/cuentas_politicas.csv
# Salidas : output/tablas/autorias_por_clase.csv
#           output/tablas/autorias_resumen.csv
#           output/tablas/nombres_agencia.csv
#           data/processed/autorias_estallido.csv   (texto, NO se versiona)
#           data/processed/autorias_cache.parquet   (cache del barrido)
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({library(data.table); library(arrow)})
setDTthreads(0L)

RUTA_CSV   <- file.path(RUTA_PROC, "tw_chile_social_crisis.csv")
RUTA_CACHE <- file.path(RUTA_PROC, "autorias_cache.parquet")
RUTA_TXT   <- file.path(RUTA_PROC, "autorias_estallido.csv")

# Los mismos terminos de R/21, con la misma correccion por contencion.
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
  guerra            = "guerra",
  noestamosenguerra = "#noestamosenguerra",
  evasionmasiva     = "#evasi[oó]nmasiva",
  paronacional      = "#paronacional",
  cacerolazo        = "cacerolazo|cacerolea|#cacerol",
  renunciapinera    = "#renunciapi[ñn]era",
  toquedequeda      = "#toquedequeda",
  marchadelmillon   = "#marchadelmill[oó]n",
  dignidad          = "dignidad",
  abuso             = "abuso|abusiv"
)
CONSULTAS  <- c("chiledesperto", "noestamosenguerra", "evasionmasiva",
                "paronacional", "renunciapinera", "toquedequeda",
                "marchadelmillon")
CONTENIDOS <- list(guerra = "#noestamosenguerra")
NM <- names(TERMINOS)

# ---------------------------------------------------------------------------
# 1. Agencia del sujeto de cada nombre
# ---------------------------------------------------------------------------
#
# Esquema de codificacion, no diccionario. Para cada nombre candidato se
# pregunta quien es el sujeto gramatical implicito del sustantivo y si ese
# sujeto es un agente que actua. La pregunta importa porque el nombre que se
# impuso resulta ser el unico sin agente, y eso no es neutral: un estallido
# le ocurre a un pais como le ocurre una erupcion, mientras que despertar,
# sublevarse o derribar son cosas que alguien hace.
#
# Las tres categorias:
#   sin_agente   el sustantivo nombra un proceso sin quien lo ejecute
#   agente_prop  el sujeto es quien protesta, y la accion le pertenece
#   agente_ext   el sujeto esta fuera o es compartido con una contraparte
AGENCIA <- data.table(
  termino = c("estallido_social", "estallido", "hash_estallido",
              "chiledespierta", "chiledesperto", "chile_desperto", "despertamos",
              "revuelta", "rebelion", "revolucion",
              "guerra", "noestamosenguerra",
              "evasionmasiva", "paronacional", "cacerolazo", "marchadelmillon",
              "renunciapinera", "toquedequeda", "dignidad", "abuso"),
  agencia = c("sin_agente", "sin_agente", "sin_agente",
              "agente_prop", "agente_prop", "agente_prop", "agente_prop",
              "agente_prop", "agente_prop", "agente_prop",
              "agente_ext", "agente_ext",
              "agente_prop", "agente_prop", "agente_prop", "agente_prop",
              "agente_ext", "agente_ext", "sin_agente", "agente_ext"),
  sujeto = c("algo revienta", "algo revienta", "algo revienta",
             "Chile despierta", "Chile despierta", "Chile despierta", "nosotros despertamos",
             "alguien se subleva", "alguien se subleva", "alguien derriba",
             "dos bandos combaten", "dos bandos combaten",
             "nosotros evadimos", "nosotros paramos", "nosotros golpeamos la olla", "nosotros marchamos",
             "el presidente renuncia", "la autoridad confina", "una cualidad", "alguien abusa de otro"),
  tipo = c(rep("nombre del evento", 10), rep("marco o repertorio", 10)))

# ---------------------------------------------------------------------------
# 2. Barrido de autorias originales
# ---------------------------------------------------------------------------

barrer <- function() {
  d <- cronometrar("Leyendo el CSV completo", fread(
    RUTA_CSV,
    select = c("status_id", "created_at", "text", "is_retweet", "screen_name"),
    colClasses = c(status_id = "character", created_at = "character"),
    showProgress = FALSE, encoding = "UTF-8"))

  # Solo lo escrito por su emisor. Un retweet no es una autoria.
  d <- d[is_retweet == FALSE]
  message(sprintf("Autorias originales en el corpus: %s de %s cuentas",
                  format(nrow(d), big.mark = "."),
                  format(uniqueN(d$screen_name), big.mark = ".")))
  d[, txt := tolower(text)]
  invisible(gc())

  out <- vector("list", length(NM))
  for (k in seq_along(NM)) {
    nm <- NM[k]
    tx <- if (!is.null(CONTENIDOS[[nm]]))
            gsub(CONTENIDOS[[nm]], " ", d$txt, fixed = TRUE) else d$txt
    i <- grepl(TERMINOS[[nm]], tx, perl = TRUE)
    message(sprintf("  %-18s %7d autorias%s", nm, sum(i),
                    if (nm %in% CONSULTAS) "   (es consulta)" else ""))
    if (!any(i)) next
    out[[k]] <- d[i, .(termino = nm, status_id, created_at, cuenta = screen_name)]
  }

  # El texto de las autorias de "estallido social" se guarda aparte para la
  # codificacion de registro, que es lo unico que no se puede automatizar.
  es <- d[grepl(TERMINOS$estallido_social, d$txt, perl = TRUE),
          .(status_id, created_at, cuenta = screen_name, texto = text)]
  fwrite(es, RUTA_TXT)
  message(sprintf("\nTexto de %s autorias de 'estallido social' -> %s (no se versiona)",
                  format(nrow(es), big.mark = "."), basename(RUTA_TXT)))

  rbindlist(out, use.names = TRUE)
}

if (file.exists(RUTA_CACHE) && !isTRUE(getOption("autorias.rebarrer"))) {
  message("Usando el cache: ", RUTA_CACHE)
  au <- as.data.table(read_parquet(RUTA_CACHE))
} else {
  au <- barrer()
  write_parquet(au, RUTA_CACHE)
}

# ---------------------------------------------------------------------------
# 3. Clase de la cuenta que escribio
# ---------------------------------------------------------------------------

cl <- as.data.table(read_parquet(file.path(RUTA_PROC, "clasificacion_cuentas.parquet")))
cl[, cl_ := tolower(cuenta)]
au[, cl_ := tolower(cuenta)]
au[cl, clase := i.clase, on = "cl_"]
au[is.na(clase), clase := "ciudadana"]

# La linea de base es el reparto de clases en TODAS las autorias originales
# del corpus, no en el padron de cuentas. Lo que interesa es con que
# frecuencia escribe cada clase, no cuantas cuentas tiene.
base_cl <- au[, .(autorias = .N), by = .(termino, clase)]
tot_cl  <- cl[, .N, by = clase]   # solo informativo

# Para normalizar hace falta el reparto global de autorias. Se toma el del
# conjunto de los veinte terminos, que es la poblacion en que se compara, y
# se dice explicitamente que esa es la referencia.
glob <- au[, .N, by = clase][, cuota_global := N / sum(N)][]
setnames(glob, "N", "autorias_global")
message("\n== Reparto global de autorias entre los terminos medidos ==")
print(glob)

tab <- dcast(base_cl, termino ~ clase, value.var = "autorias", fill = 0)
clases <- setdiff(names(tab), "termino")
tab[, total := rowSums(.SD), .SDcols = clases]
for (k in clases) {
  cuota_g <- glob[clase == k, cuota_global]
  tab[, (paste0("cuota_", k)) := round(get(k) / total, 4)]
  tab[, (paste0("sobre_", k)) := round((get(k) / total) / cuota_g, 2)]
}
tab[, es_consulta := termino %in% CONSULTAS]
tab[AGENCIA, `:=`(agencia = i.agencia, tipo = i.tipo), on = "termino"]
setorder(tab, -sobre_medio)

fwrite(tab, file.path(RUTA_TAB, "autorias_por_clase.csv"))
message("  tabla  -> autorias_por_clase.csv")
fwrite(AGENCIA, file.path(RUTA_TAB, "nombres_agencia.csv"))
message("  tabla  -> nombres_agencia.csv")

message("\n== Autorias por clase, ordenadas por sobrerrepresentacion de medios ==")
print(tab[, .(termino, es_consulta, agencia, total,
               medio = get("medio"), sobre_medio,
               politica = get("politica"), sobre_politica,
               sobre_ciudadana)])

# ---------------------------------------------------------------------------
# 4. Resumen por tipo de nombre y por agencia
# ---------------------------------------------------------------------------

# Dos cuidados antes de agregar, porque sin ellos el agregado miente.
#
# (a) Solo los nombres del evento. "dignidad" o "abuso" son marcos de reclamo,
#     no candidatos a nombrar el acontecimiento, y promediarlos con los
#     nombres diluye justamente lo que se quiere ver.
#
# (b) Terminos que se contienen. La expresion "estallido" matchea tambien
#     dentro de "estallido social" y de "#estallido", de modo que sumar los
#     tres cuenta las mismas publicaciones dos y tres veces. Se excluye el
#     generico del agregado y se conservan los dos especificos, que son
#     disjuntos entre si. Se verificaron los demas pares y no hay otro caso:
#     el hashtag #chiledespert[oó] no lleva espacio y la frase "chile
#     despert[oó]" si, asi que no se solapan.
SUPERSET <- "estallido"
nombres <- AGENCIA[tipo == "nombre del evento" & termino != SUPERSET, termino]
message(sprintf("\nAgregado sobre %d nombres del evento (fuera '%s' por contener a otros dos)",
                length(nombres), SUPERSET))

res <- au[termino %in% nombres][AGENCIA, on = "termino", nomatch = 0][
         , .(terminos = uniqueN(termino), autorias = .N,
             cuentas = uniqueN(cl_)), by = agencia]
res2 <- merge(
  au[termino %in% nombres][AGENCIA, on = "termino", nomatch = 0][
    , .N, by = .(agencia, clase)],
  glob[, .(clase, cuota_global)], by = "clase")
res2[, cuota := N / sum(N), by = agencia]
res2[, sobre := round(cuota / cuota_global, 2)]

# Prueba binomial del contraste que carga el argumento, para no afirmarlo
# solo con una razon.
prueba <- function(nm) {
  k <- au[termino == nm & clase == "medio", .N]
  n <- au[termino == nm, .N]
  p0 <- glob[clase == "medio", cuota_global]
  b  <- binom.test(k, n, p0)
  data.table(termino = nm, autorias = n, de_medios = k,
             pct = round(100 * k / n, 1), esperado_pct = round(100 * p0, 1),
             razon = round((k / n) / p0, 2),
             ic_baja = round(b$conf.int[1] / p0, 2),
             ic_alta = round(b$conf.int[2] / p0, 2),
             p = signif(b$p.value, 3))
}
contraste <- rbindlist(lapply(nombres, prueba))[order(-razon)]
contraste[, unidad := "publicaciones"]

# ROBUSTEZ. Dos de los codificadores avisaron que un mismo titular aparece
# repetido muchas veces con distinto identificador, porque varios medios
# redifunden la misma nota. Si la cifra de autoria de medios descansara en esa
# redundancia, seria un artefacto. Se recalcula contando cada CUENTA una sola
# vez por termino, que es la version conservadora: ahi cada medio aporta un
# voto y no tantos como veces haya publicado.
uni <- unique(au[, .(termino, cl_, clase)])
glob_u <- uni[, .N, by = clase][, cuota := N / sum(N)][]
prueba_u <- function(nm) {
  k <- uni[termino == nm & clase == "medio", .N]
  n <- uni[termino == nm, .N]
  if (!n) return(NULL)
  p0 <- glob_u[clase == "medio", cuota]
  b  <- binom.test(k, n, p0)
  data.table(termino = nm, autorias = n, de_medios = k,
             pct = round(100 * k / n, 1), esperado_pct = round(100 * p0, 1),
             razon = round((k / n) / p0, 2),
             ic_baja = round(b$conf.int[1] / p0, 2),
             ic_alta = round(b$conf.int[2] / p0, 2),
             p = signif(b$p.value, 3), unidad = "cuentas distintas")
}
contraste_u <- rbindlist(lapply(nombres, prueba_u))[order(-razon)]

fwrite(rbind(contraste, contraste_u), file.path(RUTA_TAB, "autorias_contraste.csv"))
message("  tabla  -> autorias_contraste.csv")
message("\n== Autoria de medios, por publicacion ==")
print(contraste[, !"unidad"])
message("\n== Lo mismo contando cada cuenta una sola vez (robustez) ==")
print(contraste_u[, !"unidad"])

fwrite(res2, file.path(RUTA_TAB, "autorias_resumen.csv"))
message("  tabla  -> autorias_resumen.csv")
message("\n== Agregado por agencia del nombre ==")
print(dcast(res2, agencia ~ clase, value.var = "sobre", fill = NA))
print(res)
