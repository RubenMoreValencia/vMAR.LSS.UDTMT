# Run from vMAR.LSS.UDTMT after building build-h06.
root <- normalizePath(".", mustWork = TRUE)
cli <- file.path(root, "build-h06", "lss_udtmt_cli")
es <- normalizePath(file.path(root, "..", "vMAR.LSS.ES", "resources", "es"), mustWork = TRUE)
plnref <- normalizePath(file.path(root, "..", "vMAR.LSS.PLN", "reference"), mustWork = TRUE)
stopifnot(file.exists(cli))
files <- sort(list.files(es, pattern = "\\.csv$", full.names = TRUE))
dic <- lapply(files, function(p) read.csv(p, fileEncoding = "UTF-8", colClasses = "character",
  check.names = FALSE, na.strings = character(), stringsAsFactors = FALSE))
names(dic) <- c("lexico", "semantico", "funcional", "preguntas", "variantes")
source(file.path(plnref, "06_procesamiento_texto.R"), encoding = "UTF-8")
source(file.path(plnref, "07_analisis_preguntas.R"), encoding = "UTF-8")
for (f in sort(list.files(plnref, pattern = "^[0-9][0-9]_.*\\.R$", full.names = TRUE))) {
  if (!basename(f) %in% c("06_procesamiento_texto.R", "07_analisis_preguntas.R"))
    source(f, encoding = "UTF-8")
}
.pln_obtener_funcion_lexico <- function(nombre) get(nombre, envir = .GlobalEnv, inherits = FALSE)
normalizar_pregunta_pln <- function(pregunta) {
  x <- chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunaeiouun", enc2utf8(paste(pregunta, collapse = " ")))
  trimws(gsub(" +", " ", gsub("[^a-z0-9_ ]+", " ", tolower(x))))
}
for (f in c("01_stocks_flujos_udtmt.R", "02_memoria_udtmt.R",
            "07_componentes_trayectoria_udtmt.R", "08_respuesta_refinada_udtmt.R",
            "09_relaciones_semanticas_udtmt.R")) source(file.path("reference", f), encoding = "UTF-8")
cases <- list(
 c("La evidencia confirma la mejora del proceso.", "¿Qué evidencia aparece?"),
 c("La calma llega despues de la lluvia", "¿Qué cambia en el texto?"),
 c("La memoria conserva el estado.", "¿Qué recuerda la memoria?"),
 c("La lluvia provoca cambios.", "¿Cuál es la causa?"),
 c("Niño ve sol. La evidencia confirma el proceso.", "¿Qué relaciones aparecen?"),
 c("zxqabc", "¿Qué contexto aparece?")
)
join <- function(x) paste(x, collapse = "|")
fail <- character()
for (i in seq_along(cases)) {
  z <- cases[[i]]
  tryCatch({
    tmp <- tempfile()
    status <- system2(cli, c(shQuote(es), shQuote(z[1]), shQuote(z[2])), stdout = tmp)
    stopifnot(status == 0L)
    got <- read.csv(tmp, fileEncoding = "UTF-8", colClasses = "character",
                    na.strings = character(), check.names = FALSE)
    unlink(tmp)
    a <- analizar_texto_pln(z[1], dic)
    tr <- construir_trayectoria_pln(z[1], z[2], dic)
    tr <- refinar_trayectoria_udtmt_ds(a, tr)
    st <- actualizar_stock_textual_ds(crear_stock_textual_ds(a), crear_flujo_textual_ds(a))
    fl <- crear_flujo_textual_ds(a)
    resp <- construir_respuesta_refinada_udtmt_ds(tr)$respuesta
    expected <- c(stock_tokens = join(st$token), flow_tokens = join(fl$token),
      context_tokens = join(tr$contexto_limpio), signal_tokens = join(tr$senales_dinamicas),
      operator_tokens = join(tr$operadores_textuales), transform_tokens = join(tr$flujos_transformacion),
      evidence_tokens = join(tr$evidencia_refinada), reading = tr$lectura_refinada, response = resp)
    actual <- vapply(names(expected), function(n) got[[n]][1], character(1))
    diff <- names(expected)[is.na(actual) | is.na(expected) | actual != expected]
    if (abs(as.numeric(got$activation_total) - sum(st$activacion_actualizada)) > 1e-6)
      diff <- c(diff, "activation_total")
    # Full R relation extractor contains additional rules. Report its count for review.
    rel <- extraer_relaciones_textuales_udtmt_ds(a, tr, texto = z[1])
    cat("Caso", i, "| relaciones C/R", got$relations, "/", nrow(rel), "\n")
    if (length(diff)) {
      for (n in diff) cat(" ", n, "| C:", actual[n], "| R:", expected[n], "\n")
      fail <- c(fail, paste(i, paste(diff, collapse = ",")))
    } else cat("Caso", i, "| componentes PASS\n")
  }, error = function(e) {
    fail <<- c(fail, paste(i, conditionMessage(e)))
    cat("Caso", i, "| ERROR:", conditionMessage(e), "\n")
  })
}
if (length(fail)) stop("H06 R1 FAIL: ", paste(fail, collapse = " | "))
cat("LSS-H06 R–C componentes PASS:", length(cases), "cases; relaciones informativas\n")
