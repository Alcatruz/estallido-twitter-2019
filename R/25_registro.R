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

cod <- rbindlist(lapply(sprintf("codificado%d.csv", 1:4), leer_cod))
cat(sprintf("Codificadas: %d de 650\n", nrow(cod)))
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
# Kappa de Cohen a mano, para no depender de un paquete por dos lineas. Mide
# el acuerdo por encima del que se obtendria por azar dadas las marginales de
# cada codificador.
kappa_cohen <- function(a, b) {
  niv <- sort(union(unique(a), unique(b)))
  t <- table(factor(a, niv), factor(b, niv))
  n <- sum(t)
  po <- sum(diag(t)) / n
  pe <- sum(rowSums(t) / n * colSums(t) / n)
  list(n = n, acuerdo = po, kappa = (po - pe) / (1 - pe), tabla = t)
}

f2 <- leer_cod("codificado_fiabilidad.csv")
comun <- merge(cod[, .(status_id, registro_1 = registro, voz_1 = voz)],
               f2[, .(status_id, registro_2 = registro, voz_2 = voz)],
               by = "status_id")
cat(sprintf("Subconjunto de fiabilidad: %d publicaciones codificadas dos veces\n",
            nrow(comun)))

kr <- kappa_cohen(comun$registro_1, comun$registro_2)
kv <- kappa_cohen(comun$voz_1, comun$voz_2)
fiab <- data.table(
  variable = c("registro", "voz"),
  n = c(kr$n, kv$n),
  acuerdo = round(c(kr$acuerdo, kv$acuerdo), 3),
  kappa = round(c(kr$kappa, kv$kappa), 3))
fwrite(fiab, file.path(RUTA_TAB, "registro_fiabilidad.csv"))
message("  tabla  -> registro_fiabilidad.csv")
print(fiab)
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
