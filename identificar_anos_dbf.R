# ===============================================================
# Descobre de qual ano é cada arquivo .dbf do SINAN
# Como usar: abra no RStudio, ajuste PASTA abaixo e clique em "Source".
# ===============================================================

library(foreign)

# Pasta onde estão os .dbf baixados (troque pelo caminho da sua pasta)
PASTA <- "dados_historicos"

# TRUE = cria uma cópia de cada arquivo com o nome DENGON_AAAA.dbf (o original não é apagado)
RENOMEAR <- FALSE

arqs <- list.files(PASTA, pattern = "\\.dbf$", full.names = TRUE, ignore.case = TRUE, recursive = TRUE)
if (!length(arqs)) stop("Nenhum .dbf encontrado em: ", normalizePath(PASTA, mustWork = FALSE))

resumo <- do.call(rbind, lapply(arqs, function(a) {
  df <- tryCatch(read.dbf(a, as.is = TRUE), error = function(e) NULL)
  if (is.null(df) || !"DT_NOTIFIC" %in% names(df)) {
    return(data.frame(arquivo = basename(a), ano_principal = NA, registros = NA,
                      anos_encontrados = "não consegui ler / sem DT_NOTIFIC"))
  }
  anos <- sort(table(format(as.Date(df$DT_NOTIFIC), "%Y")), decreasing = TRUE)
  data.frame(
    arquivo = basename(a),
    ano_principal = names(anos)[1],
    registros = nrow(df),
    anos_encontrados = paste0(names(anos), " (", anos, ")", collapse = ", ")
  )
}))

print(resumo, row.names = FALSE)

if (RENOMEAR) {
  for (i in seq_len(nrow(resumo))) {
    ano <- resumo$ano_principal[i]
    if (is.na(ano)) next
    origem  <- arqs[i]
    destino <- file.path(dirname(origem), paste0("DENGON_", ano, ".dbf"))
    if (file.exists(destino)) {
      message("Já existe ", basename(destino), " — pulei ", resumo$arquivo[i])
    } else {
      file.copy(origem, destino)
      message(resumo$arquivo[i], "  ->  ", basename(destino))
    }
  }
}
