# ---------------------------------------------------------------------------
# 25_registro.R
#
# Que hace cada autoria de "estallido social" con la frase, y quien la escribe.
#
# DE DONDE SALE. R/24 muestra que el 26,8% de las autorias originales de
# "estallido social" viene de cuentas clasificadas como medio, contra un 6,7%
# esperado. Esa cifra descansa en el clasificador heuristico de R/09, que el
# paper declara como limitacion: detecta medios por vocabulario y se equivoca
# en las dos direcciones. Una afirmacion central no deberia apoyarse solo en
# el.
#
# Por eso las 650 autorias se codifican a mano, A CIEGAS. Al codificador se le
# da el texto y nada mas, ni el nombre de la cuenta ni su clase. Eso permite
# dos cosas distintas:
#
#   (1) Medir el REGISTRO, o sea si la frase anuncia un estallido futuro o
#       nombra el presente. Eso no se puede automatizar y es lo que decide si
#       la frase llego como advertencia importada o como descripcion local.
#
#   (2) Validar el clasificador. Si la VOZ que se lee en el texto coincide con
#       la clase que asigno R/09 sin haberla visto, el 26,8% deja de depender
#       de una heuristica. Si no coincide, hay que decirlo.
#
# FIABILIDAD. Un subconjunto de 120 publicaciones que cruza los cuatro lotes
# se codifico dos veces, por codificadores independientes, para informar
# acuerdo observado y kappa de Cohen. Sin eso la codificacion no es auditable.
#
# Entradas: los lotes codificados (fuera del repositorio, llevan texto)
#           data/processed/autorias_estallido_clave.csv
#           data/processed/clasificacion_cuentas.parquet
# Salidas : output/tablas/registro_por_clase.csv
#           output/tablas/registro_fiabilidad.csv
#           output/tablas/registro_validacion.csv
#           output/tablas/registro_por_dia.csv
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({library(data.table); library(arrow)})

LOTES <- Sys.getenv("LOTES_DIR", unset = file.path(
  "C:/Users/alcacplt/AppData/Local/Temp/claude/bd34dad010a70b33",
  "4b4c2ed0-e016-401a-9de6-08867e7cfb8c/scratchpad/lotes"))

leer_cod <- function(f) {
  x <- fread(file.path(LOTES, f), encoding = "UTF-8",
             colClasses = c(status_id = "character"))
  stopifnot(all(c("status_id", "registro", "voz", "confianza") %in% names(x)))
  x[, lapply(.SD, function(v) if (is.character(v)) trimws(tolower(v)) else v)]
}

hay <- sprintf("codificado%d.csv", 1:4)
hay <- hay[file.exists(file.path(LOTES, hay))]
if (!length(hay)) stop("No hay ningun lote codificado en ", LOTES)
cod <- rbindlist(lapply(hay, leer_cod))
cat(sprintf("Lotes leidos: %s\n", paste(hay, collapse = ", ")))
cat(sprintf("Codificadas: %d de 650 (%.1f%%)\n", nrow(cod), 100 * nrow(cod) / 650))
if (nrow(cod) < 650)
  warning("Faltan lotes. Las cifras son parciales y no deben citarse.")
stopifnot(!anyDuplicated(cod$status_id))

clave <- fread("data/processed/autorias_estallido_clave.csv", encoding = "UTF-8",
               colClasses = c(status_id = "character"))
cl <- as.data.table(read_parquet(file.path(RUTA_PROC, "clasificacion_cuentas.parquet")))
cl[, cl_ := tolower(cuenta)]

d <- merge(cod, clave, by = "status_id", all.x = TRUE)
d[, cl_ := tolower(cuenta)]
d[cl, clase := i.clase, on = "cl_"]
d[is.na(clase), clase := "ciudadana"]
d[, dia := as.Date(substr(created_at, 1, 10))]
stopifnot(!anyNA(d$registro), !anyNA(d$voz))

# ---------------------------------------------------------------------------
# 1. Fiabilidad entre codificadores
# ---------------------------------------------------------------------------
#
# Tres estadisticos, no uno, y conviene saber por que.
#
# El kappa de Cohen descuenta el acuerdo esperado por azar dadas las
# marginales de cada codificador. Tiene un defecto conocido, la paradoja del
# kappa: cuando una categoria domina, el acuerdo esperado por azar se vuelve
# altisimo y el kappa se desploma aunque los codificadores coincidan en casi
# todo. Aca pasa exactamente eso, porque "constatacion" se lleva el 94% de las
# filas, de modo que informar solo el kappa daria una impresion falsa de
# codificacion pobre.
#
# Por eso van tambien el acuerdo observado, que es la cifra cruda, y el AC1 de
# Gwet, que esta construido justamente para marginales desbalanceadas y no
# sufre la paradoja. Para una variable equilibrada los tres coinciden; cuando
# divergen, la divergencia misma es informacion sobre la distribucion.
concordancia <- function(a, b) {
  niv <- sort(union(unique(a), unique(b)))
  t <- table(factor(a, niv), factor(b, niv))
  n <- sum(t); k <- length(niv)
  po <- sum(diag(t)) / n
  pe_k <- sum(rowSums(t) / n * colSums(t) / n)             # Cohen
  pi <- (rowSums(t) / n + colSums(t) / n) / 2
  pe_g <- if (k > 1) sum(pi * (1 - pi)) / (k - 1) else 0   # Gwet
  list(n = n, acuerdo = po, categorias = k,
       kappa = (po - pe_k) / (1 - pe_k),
       ac1   = (po - pe_g) / (1 - pe_g),
       pabak = 2 * po - 1,
       tabla = t)
}

f2 <- leer_cod("codificado_fiabilidad.csv")
comun <- merge(cod[, .(status_id, registro_1 = registro, voz_1 = voz)],
               f2[, .(status_id, registro_2 = registro, voz_2 = voz)],
               by = "status_id")
cat(sprintf("Subconjunto de fiabilidad: %d publicaciones codificadas dos veces\n",
            nrow(comun)))

kr <- concordancia(comun$registro_1, comun$registro_2)
kv <- concordancia(comun$voz_1, comun$voz_2)
fiab <- data.table(
  variable = c("registro", "voz"),
  n = c(kr$n, kv$n),
  categorias = c(kr$categorias, kv$categorias),
  acuerdo = round(c(kr$acuerdo, kv$acuerdo), 3),
  kappa_cohen = round(c(kr$kappa, kv$kappa), 3),
  ac1_gwet = round(c(kr$ac1, kv$ac1), 3),
  pabak = round(c(kr$pabak, kv$pabak), 3))
fwrite(fiab, file.path(RUTA_TAB, "registro_fiabilidad.csv"))
message("  tabla  -> registro_fiabilidad.csv")
print(fiab)
message("\nEl kappa de 'registro' es bajo pese a un acuerdo del 95%% porque una")
message("categoria se lleva casi todo. Para ese caso el AC1 es el estadistico")
message("adecuado y es el que conviene informar, con el acuerdo observado al lado.")
cat("\nDesacuerdos en registro:\n"); print(kr$tabla)
cat("\nDesacuerdos en voz:\n");      print(kv$tabla)

# ---------------------------------------------------------------------------
# 2. Validacion del clasificador de cuentas
# ---------------------------------------------------------------------------
#
# La voz se codifico sin ver la cuenta. Si la voz periodistica cae sobre todo
# en cuentas que R/09 llamo medio, el clasificador hace lo que dice hacer.
val <- d[, .N, by = .(clase, voz)]
val[, cuota := round(N / sum(N), 3), by = clase]
fwrite(val, file.path(RUTA_TAB, "registro_validacion.csv"))
message("  tabla  -> registro_validacion.csv")
message("\n== Voz leida en el texto contra clase asignada por R/09 ==")
print(dcast(val, clase ~ voz, value.var = "N", fill = 0))
message("\n(cuotas por fila)")
print(dcast(val, clase ~ voz, value.var = "cuota", fill = 0))

# La cifra que importa, recalculada con la voz del texto en vez de la clase
# de la cuenta. Es la version del 26,8% que no depende de la heuristica.
obs <- d[, .(n = .N), by = voz][, cuota := round(n / sum(n), 3)][order(-n)]
message("\n== Reparto de las 650 autorias segun la voz leida en el texto ==")
print(obs)

# ---------------------------------------------------------------------------
# 3. Registro, y cuando cambia
# ---------------------------------------------------------------------------

reg <- d[, .N, by = .(registro, clase)]
fwrite(dcast(reg, registro ~ clase, value.var = "N", fill = 0),
       file.path(RUTA_TAB, "registro_por_clase.csv"))
message("  tabla  -> registro_por_clase.csv")
message("\n== Registro por clase de cuenta ==")
print(dcast(reg, registro ~ clase, value.var = "N", fill = 0))

# El corte que importa. La frase entra al corpus el 15 de octubre, tres dias
# antes del 18, y la pregunta es si esos usos previos son advertencia. Si lo
# son y los posteriores son constatacion, el giro de referente queda fechado.
d[, tramo := fifelse(dia < as.Date("2019-10-18"), "antes del 18",
              fifelse(dia == as.Date("2019-10-18"), "18 de octubre", "despues del 18"))]
tr <- dcast(d[, .N, by = .(tramo, registro)], tramo ~ registro,
            value.var = "N", fill = 0)
setcolorder(tr, c("tramo", intersect(c("advertencia", "constatacion", "metalinguistico",
                                       "ajeno", "indeterminado"), names(tr))))
tr <- tr[match(c("antes del 18", "18 de octubre", "despues del 18"), tramo, nomatch = 0)]
fwrite(tr, file.path(RUTA_TAB, "registro_por_tramo.csv"))
message("  tabla  -> registro_por_tramo.csv")
message("\n== Registro antes y despues del 18 de octubre ==")
print(tr)

dia <- d[, .N, by = .(dia, registro)]
w <- dcast(dia, dia ~ registro, value.var = "N", fill = 0)
if (all(c("advertencia", "constatacion") %in% names(w)))
  w[, pct_constatacion := round(100 * constatacion / (advertencia + constatacion), 1)]
fwrite(w, file.path(RUTA_TAB, "registro_por_dia.csv"))
message("  tabla  -> registro_por_dia.csv")
message("\n== Registro por dia. El 18 de octubre es el corte ==")
print(w)

message("\n== Registro por voz ==")
print(dcast(d[, .N, by = .(registro, voz)], registro ~ voz,
            value.var = "N", fill = 0))
