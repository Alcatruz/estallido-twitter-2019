# ---------------------------------------------------------------------------
# 22_exposicion.R
#
# Donde vive cada termino dentro de la red del 18-O, y si la estructura de
# comunidades sobrevive a un modelo.
#
# PROCEDENCIA. Las tres tecnicas vienen del curso de analisis de redes
# sociales de Ernesto Calvo (Concepcion). Se aplican aca al corpus del
# estallido; no se usa ningun dato del curso.
#
#   (1) Paradoja de la amistad (Snippet 6 del curso). Para una variable
#       definida sobre las aristas, se compara la exposicion de cada cuenta
#       -la suma de la variable en sus aristas incidentes- con la exposicion
#       promedio de sus vecinas. En log-log contra la diagonal, una cuenta
#       por encima de la linea esta rodeada de vecinas mas expuestas que
#       ella: el termino circula mas alla de su vecindario. Por debajo, el
#       termino esta encapsulado donde ella esta.
#
#   (2) Residuo de centralidad (del script de ERGM del curso, lm(eig ~ bet)).
#       La centralidad de autovector mide ser popular entre los populares; la
#       intermediacion mide estar en el camino entre grupos. El residuo de
#       regresar la primera sobre la segunda separa a las cuentas populares
#       DENTRO de una comunidad de las que hacen PUENTE entre comunidades.
#
#   (3) ERGM (Clase 4 del curso). La especificacion del curso es dirigida y
#       con homofilia de bloque politico. Aca no se puede replicar tal cual,
#       por dos razones que conviene dejar escritas:
#         - La red completa tiene 56.724 nodos y un ERGM a esa escala no es
#           estimable. Se estima sobre el nucleo de 429 cuentas de R/19.
#         - Ese nucleo es una proyeccion por audiencia compartida, o sea no
#           dirigida, asi que ostar, istar y mutual no aplican.
#         - R/15 ya establecio que el eje ideologico no es estimable en este
#           corpus porque falta el polo de Chile Vamos. La homofilia que se
#           prueba aca es de comunidad y de clase de cuenta, no de bloque.
#
# SOBRE LA CONTAMINACION POR CONSULTA. R/21 establece que la frecuencia de un
# termino que es una de las 49 consultas no es comparable con la de uno que
# no lo es. Esa advertencia se aplica a la frecuencia marginal. Lo que mide
# este script es distinto: condicional en que el termino aparezca, DONDE
# aparece dentro de la red. La consulta determina cuantas filas hay, no en
# que vecindario caen, asi que la distribucion espacial si es interpretable
# para los dos tipos de termino. Se marca cual es cual de todos modos.
#
# Entradas: data/processed/red_18oct.rds
#           data/processed/corpus_18oct_comunidades.parquet
#           output/tablas/nucleo_nodos.csv, nucleo_aristas.csv
# Salidas : output/tablas/exposicion_terminos.csv
#           output/tablas/exposicion_comunidad.csv
#           output/tablas/puentes_nucleo.csv
#           output/tablas/ergm_nucleo.csv
#           output/tablas/ergm_estabilidad.csv
#           data/processed/exposicion_nodos.parquet   (cache, no versionado)
#           data/processed/ergm_m3_init.rds           (cache, no versionado)
#           docs/datos/exposicion.js
# ---------------------------------------------------------------------------

source("R/00_setup.R")
suppressPackageStartupMessages({
  library(data.table); library(arrow); library(igraph)
  library(Matrix); library(jsonlite)
})
setDTthreads(0L)
set.seed(SEMILLA)

RUTA_CORPUS <- file.path(RUTA_PROC, "corpus_18oct_comunidades.parquet")
RUTA_CACHE  <- file.path(RUTA_PROC, "exposicion_nodos.parquet")
RUTA_JS     <- "docs/datos/exposicion.js"

# Los terminos cuya ubicacion en la red interesa. Cuatro son consultas de la
# recoleccion y cuatro no; se marca abajo.
# Nota: #ApagaLaTele estaba en esta lista y salio. El 18 de octubre tiene 6
# apariciones en todo el dia, las seis en publicaciones originales, o sea cero
# aristas. No es un error del calculo: ese hashtag es de los dias anteriores.
#
# "represion" no incluye "milicos" a proposito: #VayanseMilicos es una de las
# 49 consultas y la palabra quedaria contenida dentro de ella, que es el mismo
# problema que R/21 encontro con "guerra" dentro de #NoEstamosEnGuerra.
TERMINOS <- list(
  evasionmasiva    = "#evasi[oó]nmasiva",
  paronacional     = "#paronacional",
  toquedequeda     = "#toquedequeda",
  chiledesperto    = "#chiledespert[oó]",
  chiledespierta   = "#chiledespierta",
  estallido_social = "estallido social",
  abuso            = "abuso|abusiv",
  cacerolazo       = "cacerolazo|cacerolea|#cacerol",
  represion        = "carabineros|\\bpacos?\\b|lacrim[oó]gen|perdigon|perdig[oó]n",
  dignidad         = "dignidad"
)
CONSULTAS <- c("evasionmasiva", "paronacional", "toquedequeda", "chiledesperto")
NM <- names(TERMINOS)

# ---------------------------------------------------------------------------
# 1. La red y los indicadores por arista
# ---------------------------------------------------------------------------

g <- readRDS(file.path(RUTA_PROC, "red_18oct.rds"))
nv <- vcount(g); ne <- ecount(g)
message(sprintf("Red del 18-O: %s nodos, %s aristas, dirigida=%s",
                format(nv, big.mark = "."), format(ne, big.mark = "."),
                is_directed(g)))

exp_nodos <- function() {
  co <- cronometrar("Leyendo el corpus del 18-O", as.data.table(read_parquet(
    RUTA_CORPUS,
    col_select = c("screen_name", "retweet_screen_name", "text", "is_retweet"))))

  # Solo los retweets son aristas: la arista es el acto de amplificar.
  co <- co[is_retweet == TRUE & !is.na(retweet_screen_name) &
           retweet_screen_name != "" & !is.na(screen_name) & screen_name != ""]
  message(sprintf("Retweets con par emisor-autor: %s", format(nrow(co), big.mark = ".")))

  co[, txt := tolower(text)]
  for (nm in NM) co[, (nm) := as.integer(grepl(TERMINOS[[nm]], txt, perl = TRUE))]

  # La arista del grafo esta agregada por par, asi que el indicador tambien:
  # cuantos de los retweets de ese par llevaban el termino.
  ar <- co[, lapply(.SD, sum), by = .(from = screen_name, to = retweet_screen_name),
           .SDcols = NM]
  rm(co); invisible(gc())

  ed <- as.data.table(as_data_frame(g, what = "edges"))
  ed[, i := .I]
  ed <- merge(ed, ar, by = c("from", "to"), all.x = TRUE, sort = FALSE)
  setorder(ed, i)
  stopifnot(nrow(ed) == ne, identical(ed$i, seq_len(ne)))

  calzan <- ed[!is.na(get(NM[1])), .N]
  message(sprintf("Aristas con texto calzado: %s de %s (%.1f%%)",
                  format(calzan, big.mark = "."), format(ne, big.mark = "."),
                  100 * calzan / ne))
  for (nm in NM) ed[is.na(get(nm)), (nm) := 0L]

  # --- matrices de la paradoja de la amistad ---
  # La exposicion se lee sin direccion: amplificar y ser amplificado exponen
  # igual a la cuenta al termino que circula por esa arista.
  em <- ends(g, E(g), names = FALSE)
  INC <- sparseMatrix(i = c(em[, 1], em[, 2]), j = rep(seq_len(ne), 2),
                      x = 1, dims = c(nv, ne))
  ADJ <- sparseMatrix(i = c(em[, 1], em[, 2]), j = c(em[, 2], em[, 1]),
                      x = 1, dims = c(nv, nv))
  ADJ <- as(ADJ > 0, "dMatrix")            # binaria: vecindario, no multiplicidad
  deg <- as.vector(Matrix::rowSums(ADJ))

  out <- data.table(cuenta = V(g)$name, comunidad = V(g)$membership,
                    x = V(g)$x, y = V(g)$y, grado = deg,
                    fuerza_in = V(g)$fuerza_in, coreness = V(g)$coreness)

  for (nm in NM) {
    v  <- as.numeric(ed[[nm]])
    f  <- as.vector(INC %*% v)                        # friends
    ff <- as.vector(ADJ %*% f) / pmax(deg, 1)         # friends of friends
    out[, (paste0("f_",  nm)) := f]
    out[, (paste0("ff_", nm)) := ff]
    message(sprintf("  %-17s aristas con el termino: %7s | cuentas expuestas: %7s",
                    nm, format(sum(v > 0), big.mark = "."),
                    format(sum(f > 0), big.mark = ".")))
  }
  out[]
}

if (file.exists(RUTA_CACHE) && !isTRUE(getOption("exposicion.recalcular"))) {
  message("Usando el cache: ", RUTA_CACHE)
  nod <- as.data.table(read_parquet(RUTA_CACHE))
} else {
  nod <- exp_nodos()
  write_parquet(nod, RUTA_CACHE)
}

# ---------------------------------------------------------------------------
# 2. Resumen de la paradoja de la amistad, por termino
# ---------------------------------------------------------------------------
#
# Tres cifras por termino:
#   cuentas_expuestas  cuantas tienen al menos una arista con el termino
#   sobre_diagonal     entre las cuentas QUE YA ESTAN EXPUESTAS, que fraccion
#                      tiene vecinas en promedio mas expuestas que ella misma.
#                      La restriccion a las expuestas es necesaria: si se
#                      incluyen las cuentas con exposicion cero, cualquier
#                      vecina con exposicion positiva las deja sobre la
#                      diagonal y el indicador da 0,97 para todo, que fue
#                      exactamente lo que paso en la primera version.
#                      Alto = el termino se difunde mas alla del vecindario
#                      inmediato; bajo = esta encapsulado donde ya esta.
#   gini_exposicion    concentracion de la exposicion entre las cuentas
#                      expuestas. 1 seria todo el termino en una sola cuenta.

gini <- function(x) {
  x <- sort(x[x >= 0]); n <- length(x); s <- sum(x)
  if (n == 0 || s == 0) return(NA_real_)
  (2 * sum(seq_len(n) * x) / (n * s)) - (n + 1) / n
}

res <- rbindlist(lapply(NM, function(nm) {
  f  <- nod[[paste0("f_",  nm)]]
  ff <- nod[[paste0("ff_", nm)]]
  ex <- f > 0                               # cuentas expuestas
  if (!any(ex)) return(data.table(
    termino = nm, es_consulta = nm %in% CONSULTAS, cuentas_expuestas = 0L,
    vecindario_activo = sum(ff > 0), sobre_diagonal = NA_real_,
    exposicion_media = NA_real_, gini_exposicion = NA_real_,
    comunidades_con_el = 0L))
  data.table(
    termino           = nm,
    es_consulta       = nm %in% CONSULTAS,
    cuentas_expuestas = sum(ex),
    vecindario_activo = sum(f > 0 | ff > 0),
    sobre_diagonal    = round(mean(ff[ex] > f[ex]), 3),
    exposicion_media  = round(mean(f[ex]), 3),
    gini_exposicion   = round(gini(f[ex]), 3),
    comunidades_con_el = uniqueN(nod$comunidad[ex]))
}))
setorder(res, -cuentas_expuestas)
print(res)
fwrite(res, file.path(RUTA_TAB, "exposicion_terminos.csv"))
message("  tabla  -> exposicion_terminos.csv")

# ---------------------------------------------------------------------------
# 3. Reparto de la exposicion entre comunidades
# ---------------------------------------------------------------------------
#
# Donde cae la exposicion de cada termino. Se restringe a las comunidades que
# R/18 conserva: 1, 2 y 8 entraron por hashtag de fecha y no contienen
# vocabulario del estallido, asi que se informan aparte.
COM_FUERA <- c(1, 2, 8)

# Los nombres salen del perfil de R/03 (output/tablas/18oct_perfil_comunidades.csv),
# por composicion geografica y por las cuentas mas amplificadas de cada una.
# Los nombres son los mismos del paper (tabla del indice de contaminacion),
# para que las dos salidas no se contradigan.
NOMBRE_COM <- c("1" = "Medios estatales (VE)", "2" = "Medios opositores (VE)",
                "5" = "Prensa chilena", "6" = "Mixta",
                "7" = "Fandom K-pop (CL)", "8" = "Guardia Nac. Bolivariana (VE)",
                "10" = "Núcleo político (CL)", "11" = "Ciudadana (CL)")

tam_c <- nod[, .(cuentas = .N), by = comunidad]
grandes <- tam_c[cuentas >= 500][order(-cuentas)]$comunidad
tam_c[, cuota_cuentas := cuentas / sum(cuentas)]

repa <- rbindlist(lapply(NM, function(nm) {
  f <- nod[[paste0("f_", nm)]]
  if (!any(f > 0)) return(NULL)
  t <- data.table(comunidad = nod$comunidad, f = f)[f > 0,
        .(exposicion = sum(f)), by = comunidad]
  t[, `:=`(termino = nm, cuota = exposicion / sum(exposicion))]
  t[comunidad %in% grandes]
}))
repa <- merge(repa, tam_c, by = "comunidad")

# Sobrerrepresentacion: cuanta exposicion se lleva la comunidad dividido por
# cuanto le tocaria por su tamano. 1 es lo esperado, 6 es seis veces mas de lo
# que le corresponde. Es lo que convierte la afirmacion cualitativa del CEP
# -que "estallido social" era descripcion de la prensa y los columnistas- en
# algo medible: cuanto se concentra el termino en la comunidad de medios.
repa[, `:=`(sobre = round(cuota / cuota_cuentas, 2),
            cuota = round(cuota, 4),
            nombre = NOMBRE_COM[as.character(comunidad)],
            limpia = !comunidad %in% COM_FUERA)]
setorder(repa, termino, -sobre)
fwrite(repa, file.path(RUTA_TAB, "exposicion_comunidad.csv"))
message("  tabla  -> exposicion_comunidad.csv")

message("\n== Cuota de exposicion por comunidad (>= 500 cuentas) ==")
print(dcast(repa, termino ~ comunidad, value.var = "cuota", fill = 0))
message("\n== Sobrerrepresentacion: cuota de exposicion / cuota de cuentas ==")
print(dcast(repa, termino ~ comunidad, value.var = "sobre", fill = 0))
message("\n== Tamano y nombre de cada comunidad grande ==")
print(unique(repa[, .(comunidad, nombre, cuentas,
                      cuota_cuentas = round(cuota_cuentas, 4), limpia)])[order(-cuentas)])

# ---------------------------------------------------------------------------
# 4. Residuo de centralidad sobre el nucleo: quien hace puente
# ---------------------------------------------------------------------------
#
# La intermediacion exacta sobre 56.724 nodos es O(V*E) y no corre. El nucleo
# de R/19 son las 429 cuentas mas amplificadas del dia, que es donde la
# pregunta tiene sentido: entre esas cuentas, cuales son populares dentro de
# su comunidad y cuales conectan comunidades distintas.

nuc <- fread(file.path(RUTA_TAB, "nucleo_nodos.csv"), encoding = "UTF-8")
ari <- fread(file.path(RUTA_TAB, "nucleo_aristas.csv"), encoding = "UTF-8")
gn  <- graph_from_data_frame(ari[, .(from, to, peso, jaccard)], directed = FALSE,
                            vertices = nuc$cuenta)
message(sprintf("\nNucleo: %s cuentas, %s vinculos por audiencia compartida",
                format(vcount(gn), big.mark = "."), format(ecount(gn), big.mark = ".")))

nuc[, `:=`(eig = eigen_centrality(gn, weights = E(gn)$jaccard)$vector[cuenta],
           bet = betweenness(gn, weights = 1 / E(gn)$jaccard, normalized = TRUE)[cuenta])]
aj <- lm(eig ~ bet, data = nuc)
nuc[, residuo := round(residuals(aj), 4)]
message(sprintf("lm(eig ~ bet): R2 = %.3f, pendiente = %.3f",
                summary(aj)$r.squared, coef(aj)[2]))

puentes <- nuc[order(residuo), .(cuenta, com, clase, es_cargo, partido,
                                 rt_recibidos, eig = round(eig, 4),
                                 bet = round(bet, 4), residuo)]
fwrite(puentes, file.path(RUTA_TAB, "puentes_nucleo.csv"))
message("  tabla  -> puentes_nucleo.csv")

message("\n== Mas puente que popularidad (residuo mas negativo) ==")
print(head(as.data.frame(puentes[, .(cuenta, com, clase, rt_recibidos, bet, residuo)]), 10))
message("\n== Mas popularidad que puente (residuo mas positivo) ==")
print(head(as.data.frame(puentes[order(-residuo),
      .(cuenta, com, clase, rt_recibidos, bet, residuo)]), 10))

# ---------------------------------------------------------------------------
# 5. ERGM sobre el nucleo
# ---------------------------------------------------------------------------
#
# Pregunta: la estructura de comunidades que describe R/03 sobrevive al
# control por grado y por clausura triadica, o es un artefacto de que unas
# pocas cuentas concentran toda la audiencia?

RUTA_ERGM <- file.path(RUTA_TAB, "ergm_nucleo.csv")
saltar_ergm <- isTRUE(getOption("exposicion.sin_ergm")) && file.exists(RUTA_ERGM)
if (saltar_ergm) message("\nERGM: se reutiliza ", basename(RUTA_ERGM))
suppressPackageStartupMessages({ library(network); library(ergm) })

# Las comunidades chicas no dan variacion para estimar homofilia propia; se
# agrupan en "resto" para que diff = TRUE no produzca parametros degenerados.
tam_com <- nuc[, .N, by = com][order(-N)]
com_est <- tam_com[N >= 20]$com
nuc[, com_f := fifelse(com %in% com_est, as.character(com), "resto")]
message("\nComunidades del nucleo (>= 20 cuentas se estiman aparte):")
print(tam_com)

nuc[, laud := log1p(audiencia)]
nuc[, lrt  := log1p(rt_recibidos)]

net <- network::network(as.matrix(ari[, .(from, to)]), matrix.type = "edgelist",
                        directed = FALSE, vertices = data.frame(vertex.names = nuc$cuenta))
network::set.vertex.attribute(net, "com_f",    nuc$com_f[match(network::network.vertex.names(net), nuc$cuenta)])
network::set.vertex.attribute(net, "clase",    nuc$clase[match(network::network.vertex.names(net), nuc$cuenta)])
network::set.vertex.attribute(net, "es_cargo", as.character(nuc$es_cargo[match(network::network.vertex.names(net), nuc$cuenta)]))
network::set.vertex.attribute(net, "laud",     nuc$laud[match(network::network.vertex.names(net), nuc$cuenta)])
network::set.vertex.attribute(net, "lrt",      nuc$lrt[match(network::network.vertex.names(net), nuc$cuenta)])
message(sprintf("Red para el ERGM: %d nodos, %d aristas, densidad %.4f",
                network::network.size(net), network::network.edgecount(net),
                network::network.density(net)))

# Los modelos 1 y 2 no tienen terminos dependientes entre diadas, de modo que
# la pseudoverosimilitud coincide con la verosimilitud y se resuelven al
# instante. El 3 si la tiene y va por MCMC.
#
# NOTA SOBRE LA ESPECIFICACION. El primer intento llevaba gwesp y gwdsp
# juntos, como el modelo 5 del curso. Sobre esta red no converge: a las dos
# horas seguia en la iteracion 10 de 40, con pasos de 0,1 y mejoras de dos
# puntos de log-verosimilitud, que es el comportamiento tipico de un modelo
# cerca de la degeneracion. Los dos terminos compiten por la misma senal de
# clausura en una proyeccion donde los triangulos son abundantes por
# construccion, porque dos cuentas con audiencia compartida tienden a
# compartirla tambien con una tercera. Se deja gwesp solo, con decaimiento
# fijo, que es la forma estable del mismo control.
# NOTA SOBRE LA TERMINACION. El criterio por defecto de ergm 4 exige que el
# cero quede dentro de una region de confianza del 99% de las ecuaciones de
# estimacion, y cuando no lo logra agranda la muestra y vuelve a intentar. Con
# gwesp sobre esta red eso no termina: a la iteracion 17 los coeficientes ya
# eran estables (la log-verosimilitud mejoraba 0,03 por paso y el paso era 1)
# pero la muestra seguia creciendo sin pasar el test. Se usa el criterio de
# Hotelling, que es el clasico y no infla la muestra indefinidamente, y se
# informa la convergencia junto con el modelo en vez de suponerla.
ctrl <- control.ergm(MCMC.burnin = 50000, MCMC.interval = 4000,
                     MCMC.samplesize = 6000, MCMLE.maxit = 20,
                     MCMLE.termination = "Hotelling",
                     parallel = 0, seed = SEMILLA)

ajustar <- function(f, etiqueta, init = NULL, ctl = ctrl) {
  if (saltar_ergm) return(NULL)
  message("\n--- ", etiqueta, " ---")
  # En ergm 4 los valores iniciales van dentro de control.ergm() y no como
  # argumento de ergm(). Pasarlos arriba devuelve un error que no detiene el
  # script, solo deja el modelo sin ajustar, que fue lo que paso la primera
  # vez que se intento reanudar.
  if (!is.null(init)) ctl$init <- unname(init)
  m <- try(ergm(f, control = ctl, verbose = FALSE), silent = TRUE)
  if (inherits(m, "try-error")) {
    message("  no converge: ", trimws(as.character(m)))
    return(NULL)
  }
  s <- summary(m)
  # Si el MCMLE agota las iteraciones sin cerrar, ergm lo deja en
  # m$iterations igual al maximo del control. m$failure no sirve para esto
  # y devolvia TRUE siempre, que fue el error de la primera version.
  conv <- if (is.null(m$sample)) NA
          else !isTRUE(m$iterations >= ctl$MCMLE.maxit)
  message(sprintf("  AIC %.1f  BIC %.1f  convergencia MCMLE: %s",
                  AIC(m), BIC(m),
                  if (is.null(m$sample)) "no aplica (MPLE exacto)"
                  else if (isTRUE(conv)) "alcanzada" else "no declarada"))
  print(round(s$coefficients, 4))
  list(modelo = m, etiqueta = etiqueta,
       mcmc = !is.null(m$sample), converge = conv)
}

# Modelo 1: solo densidad y atributos de nodo. Linea de base.
m1 <- ajustar(net ~ edges + nodecov("laud") + nodefactor("clase"), "1. grado y atributos")

# Modelo 2: homofilia de comunidad y de clase, sin clausura.
m2 <- ajustar(net ~ edges + nodecov("laud") + nodefactor("clase") +
                nodematch("com_f", diff = TRUE) + nodematch("clase"),
              "2. + homofilia")

# Modelo 3: con clausura triadica. La pregunta es si la homofilia de comunidad
# sobrevive al control, o si lo que parecia homofilia era solo que los
# triangulos cierran solos.
F3 <- net ~ edges + nodecov("laud") + nodefactor("clase") +
        nodematch("com_f", diff = TRUE) + nodematch("clase") +
        gwesp(0.25, fixed = TRUE)

# El modelo 3 tarda cerca de una hora, asi que su estimacion se guarda. Una
# corrida posterior arranca de ahi en vez de repetir la primera pasada. Para
# forzar el ajuste desde cero, borrar el archivo.
RUTA_INIT <- file.path(RUTA_PROC, "ergm_m3_init.rds")
ctrl2 <- control.ergm(MCMC.burnin = 100000, MCMC.interval = 8000,
                      MCMC.samplesize = 12000, MCMLE.maxit = 15,
                      MCMLE.termination = "Hotelling",
                      parallel = 0, seed = SEMILLA)

if (!saltar_ergm && file.exists(RUTA_INIT)) {
  message("\nSe reanuda el modelo 3 desde los coeficientes guardados.")
  m3 <- ajustar(F3, "3. + clausura triadica", init = readRDS(RUTA_INIT), ctl = ctrl2)
} else {
  m3 <- ajustar(F3, "3. + clausura triadica")
  if (!is.null(m3)) saveRDS(coef(m3$modelo), RUTA_INIT)

  # Reanudacion. Si el MCMLE agota las iteraciones, el aviso del propio ergm
  # dice que se puede continuar pasando los coeficientes como init. Se hace
  # una vez, con mas burnin y mas muestra. Si tampoco cierra se conserva el
  # primer ajuste y la tabla lo marca como no convergido, porque una
  # estimacion provisoria informada como tal es preferible a un modelo mas
  # pobre que si cierra.
  if (!is.null(m3) && identical(m3$converge, FALSE)) {
    message("\nEl modelo 3 no cerro. Se reanuda desde su propia estimacion.")
    m3b <- ajustar(F3, "3. + clausura triadica (reanudado)",
                   init = coef(m3$modelo), ctl = ctrl2)
    if (!is.null(m3b) && identical(m3b$converge, TRUE)) {
      message("  La reanudacion cerro. Se usa esta estimacion.")
      m3 <- m3b
    } else if (!is.null(m3b)) {
      message("  La reanudacion tampoco cerro. Se conserva el primer ajuste.")
    }
  }
}
if (!is.null(m3)) m3$etiqueta <- "3. + clausura triadica"

# ---------------------------------------------------------------------------
# 5b. Estabilidad del modelo 3
# ---------------------------------------------------------------------------
#
# El criterio del MCMLE no se declara satisfecho para este modelo, ni en el
# primer ajuste ni al reanudarlo. Conviene entender por que. En las ultimas
# iteraciones la log-verosimilitud se mueve una decima sobre un modelo cuyo
# AIC es 15.552, y el p-valor del test de no convergencia salta entre 1e-4 y
# 1e-17 de una iteracion a la otra. Eso no es una estimacion lejos del optimo:
# es un test con una muestra MCMC enorme, que detecta desviaciones minimas y
# las declara significativas.
#
# La evidencia que si se puede dar es la estabilidad. Si dos ajustes que
# partieron de puntos distintos, con burnin, intervalo y muestra distintos,
# llegan a los mismos coeficientes, la estimacion sirve aunque el criterio
# formal no cierre. Eso es lo que compara esta tabla, y se informa en vez de
# afirmar una convergencia que no hubo.
if (!is.null(m3) && file.exists(RUTA_INIT) && !is.null(m3$modelo$sample)) {
  prev <- readRDS(RUTA_INIT)
  act  <- coef(m3$modelo)
  ee   <- summary(m3$modelo)$coefficients[, "Std. Error"]
  if (setequal(names(prev), names(act))) {
    estab <- data.table(
      termino   = names(act),
      primero   = round(as.numeric(prev[names(act)]), 4),
      reanudado = round(as.numeric(act), 4),
      ee        = round(as.numeric(ee), 4))
    estab[, `:=`(dif = round(reanudado - primero, 4),
                 dif_en_ee = round(abs(reanudado - primero) / ee, 3))]
    fwrite(estab, file.path(RUTA_TAB, "ergm_estabilidad.csv"))
    message("  tabla  -> ergm_estabilidad.csv")
    message(sprintf("  Estabilidad del modelo 3: mayor diferencia %.4f (%.2f EE)",
                    max(abs(estab$dif)), max(estab$dif_en_ee)))
    print(estab)
  }
}

mods <- Filter(Negate(is.null), list(m1, m2, m3))
if (saltar_ergm) {
  tabla <- fread(RUTA_ERGM)
  message("ERGM reutilizado: ", nrow(tabla), " coeficientes de ",
          uniqueN(tabla$modelo), " modelos.")
} else if (length(mods)) {
  tabla <- rbindlist(lapply(mods, function(z) {
    s <- summary(z$modelo)$coefficients
    data.table(modelo = z$etiqueta, termino = rownames(s),
               estimado = round(s[, "Estimate"], 4),
               ee = round(s[, "Std. Error"], 4),
               p = signif(s[, "Pr(>|z|)"], 3),
               aic = round(AIC(z$modelo), 1), bic = round(BIC(z$modelo), 1),
               por_mcmc = z$mcmc, converge = z$converge)
  }))
  fwrite(tabla, RUTA_ERGM)
  message("\n  tabla  -> ergm_nucleo.csv")
} else {
  tabla <- data.table()
  message("\nNingun ERGM convergio; no se escribe la tabla.")
}

# ---------------------------------------------------------------------------
# 6. Datos para el sitio
# ---------------------------------------------------------------------------
#
# No se publica texto ni nombres de cuentas que no esten ya en el nucleo de
# R/19, que son actores publicos de esa conversacion. Las nubes log-log de
# 56.724 puntos se agregan a una rejilla antes de salir.

rej_loglog <- function(nm, n = 36) {
  f  <- nod[[paste0("f_",  nm)]]
  ff <- nod[[paste0("ff_", nm)]]
  act <- f > 0 | ff > 0
  if (!any(act)) return(NULL)
  lf <- log10(f[act] + 1); lff <- log10(ff[act] + 1)
  bx <- cut(lf,  breaks = seq(0, max(lf,  0.001), length.out = n + 1), include.lowest = TRUE)
  by <- cut(lff, breaks = seq(0, max(lff, 0.001), length.out = n + 1), include.lowest = TRUE)
  t <- data.table(bx, by)[, .N, by = .(bx, by)][!is.na(bx) & !is.na(by)]
  mid <- function(z, lv, mx) {
    b <- seq(0, mx, length.out = n + 1)
    (b[as.integer(z)] + b[as.integer(z) + 1]) / 2
  }
  list(x = round(mid(t$bx, bx, max(lf, 0.001)), 4),
       y = round(mid(t$by, by, max(lff, 0.001)), 4),
       n = t$N)
}

# Paneles sobre el layout: rejilla de 70x70 sobre el espacio latente, con la
# exposicion media de cada celda. Es el equivalente agregado del cex=log(f+1)
# del curso, que con 56.724 puntos no se renderiza en un navegador.
rej_mapa <- function(nm, n = 70) {
  f <- nod[[paste0("f_", nm)]]
  d <- data.table(x = nod$x, y = nod$y, f = f)[is.finite(x) & is.finite(y)]
  rx <- range(d$x); ry <- range(d$y)
  d[, `:=`(cx = pmin(n, 1 + floor((x - rx[1]) / diff(rx) * n)),
           cy = pmin(n, 1 + floor((y - ry[1]) / diff(ry) * n)))]
  t <- d[, .(x = round(rx[1] + (cx - .5) / n * diff(rx), 3),
             y = round(ry[1] + (cy - .5) / n * diff(ry), 3),
             cuentas = .N, expuestas = sum(f > 0),
             exp_media = round(mean(f), 3)), by = .(cx, cy)]
  t <- t[cuentas >= 3][order(-exp_media)]
  list(x = t$x, y = t$y, n = t$cuentas,
       e = t$expuestas, m = t$exp_media)
}

ES <- list(
  terminos = lapply(seq_len(nrow(res)), function(i) as.list(res[i])),
  loglog   = setNames(lapply(NM, rej_loglog), NM),
  mapa     = setNames(lapply(NM, rej_mapa), NM),
  reparto  = lapply(seq_len(nrow(repa)), function(i) as.list(repa[i])),
  puentes  = lapply(seq_len(min(24L, nrow(puentes))), function(i)
               as.list(puentes[i, .(cuenta, com, clase, rt_recibidos,
                                    eig, bet, residuo)])),
  populares = lapply(1:24, function(i) {
               p <- puentes[order(-residuo)]
               as.list(p[i, .(cuenta, com, clase, rt_recibidos, eig, bet, residuo)]) }),
  ergm     = if (nrow(tabla)) lapply(seq_len(nrow(tabla)), function(i) as.list(tabla[i])) else list(),
  ajuste   = list(r2 = round(summary(aj)$r.squared, 4),
                  pendiente = round(coef(aj)[[2]], 4)),
  n_nodos  = nv, n_aristas = ne, n_nucleo = nrow(nuc),
  consultas = CONSULTAS
)

dir.create(dirname(RUTA_JS), showWarnings = FALSE, recursive = TRUE)
writeLines(c("// Generado por R/22_exposicion.R -- no editar a mano.",
             paste0("window.EXP = ",
                    toJSON(ES, auto_unbox = TRUE, digits = 4, na = "null"), ";")),
           RUTA_JS, useBytes = TRUE)
message("\nEscrito: ", RUTA_JS, " (", file.size(RUTA_JS), " bytes)")
