validar_h23 <- function(
  base = path.expand("~/Desktop/vMAR_LSS_Proyecto")
) {
  repo <- file.path(base, "vMAR.LSS.UDTMT")
  stopifnot(file.exists(file.path(repo, "CMakeLists.txt")))

  build <- tempfile("vmar-h23-r5-")
  dir.create(build)
  on.exit(unlink(build, recursive=TRUE), add=TRUE)

  ejecutar <- function(cmd, args) {
    rc <- system2(cmd, args)
    if (rc != 0L)
      stop("Fallo de comando: ", cmd, " (", rc, ")")
  }

  ejecutar("cmake", c(
    "-S", shQuote(repo),
    "-B", shQuote(build),
    "-DCMAKE_BUILD_TYPE=Release",
    "-DBUILD_TESTING=ON"
  ))

  ejecutar("cmake", c(
    "--build", shQuote(build),
    "--parallel", "--target", "lss_h23_r5_cli"
  ))

  cli <- file.path(build, "lss_h23_r5_cli")
  stopifnot(file.exists(cli))

  # Anotaciones manuales independientes.
  textos <- c(
    "La evidencia sostiene la mejora",
    "La evidencia no sostiene la mejora",
    "La evidencia puede sostener la mejora",
    "La evidencia no puede sostener la mejora",
    "La evidencia puede no sostener la mejora",
    "La evidencia sostiene la mejora",
    "La evidencia no solo sostiene la mejora",
    "La evidencia nunca sostiene la mejora"
  )

  casos <- data.frame(
    texto = textos,
    polaridad = c(0,1,0,2,1,0,2,1),
    modalidad = c(0,0,1,1,1,0,0,0),
    decision = c(0,1,1,2,1,2,2,1),
    memoria = c(0,0,1,2,1,2,2,0),
    polaridad_mem = c(0,1,0,2,1,0,2,1),
    inicio = rep(3,8),
    fin = nchar(textos, type="bytes"),
    stringsAsFactors=FALSE
  )

  filas <- lapply(seq_len(nrow(casos)), function(i) {
    salida <- system2(
      cli, as.character(i-1L),
      stdout=TRUE, stderr=TRUE
    )

    if (!is.null(attr(salida,"status")) ||
        length(salida)!=1L)
      stop("Salida C invalida en caso ", i)

    campos <- strsplit(salida, "\t", fixed=TRUE)[[1]]
    if (length(campos)!=8L)
      stop("Formato C invalido")

    esperado <- unlist(
      casos[i,-1,drop=FALSE], use.names=FALSE
    )

    obtenido <- suppressWarnings(as.numeric(campos[-1]))

    ok <- identical(campos[1], casos$texto[i]) &&
      !anyNA(obtenido) &&
      all(obtenido==esperado)

    data.frame(
      caso=i,
      texto=casos$texto[i],
      aprobado=ok,
      esperado=paste(esperado,collapse=","),
      obtenido=paste(campos[-1],collapse=","),
      stringsAsFactors=FALSE
    )
  })

  resultados <- do.call(rbind, filas)

  carpeta <- tempfile(
    "R_macOS_",
    tmpdir=file.path(base,"Expedientes_LSS","H23")
  )

  dir.create(carpeta, recursive=TRUE)

  write.csv(
    resultados,
    file.path(carpeta,"paridad_H23.csv"),
    row.names=FALSE,
    fileEncoding="UTF-8"
  )

  print(
    resultados[,c("caso","texto","aprobado")],
    row.names=FALSE
  )

  cat(
    "\nLSS-H23-R5",
    if(all(resultados$aprobado)) "PASS" else "FAIL",
    "| casos",nrow(resultados),
    "| aprobados",sum(resultados$aprobado),
    "| fallidos",sum(!resultados$aprobado),
    "\nResultados",carpeta,"\n"
  )

  if (!all(resultados$aprobado))
    stop("Revisar paridad_H23.csv")

  invisible(resultados)
}

resultado_h23 <- validar_h23()
