# ===============================================================
# Painel SINAN - DENGUE
#  NVEPI DIRAPS Norte-DF
#
#  Uma primeira versão deste painel foi elaborada por:
#   - Luiza Sousa da Silva — Médica veterinária, especialista em
#     Vigilância em Saúde (UnB/HUB)
#   - Bianca Mayra de Moraes Alves Fragoso — Enfermeira, especialista em
#     Vigilância em Saúde (UnB/HUB)
# ===============================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(bslib)
library(DT)
library(tidyr)
library(stringr)
library(lubridate)
library(data.table)
library(stringi)
library(readxl)
library(foreign)  
library(leaflet)
library(leaflet.extras)
library(shinydashboard)
source("boletim_dengue.R", encoding = "UTF-8")
# ===============================================================
# CONFIGURAÇÃO — 
# ===============================================================

# Pasta onde salva os downloads do SINAN.
# 
PASTA_DADOS <- "dados_historicos"

# Parte do nome do arquivo baixado 
PADRAO_ARQUIVO <- "DENGON"

# Planilhas de apoio — basta o NOME do arquivo. Elas são procuradas (com subpastas) nas pastas abaixo, nesta ordem.
ARQ_UBS        <- "ubs_gsap_coordenadas.xlsx"   # UBS, GSAP, RA e coordenadas das UBS
ARQ_TERRITORIO <- "territorio_ubs.xlsx"         # endereço/bairro/CEP -> UBS de referência (vocês preenchem)
ARQ_CNES_DF    <- "cnes_df.csv"                 # nomes de todas as unidades do DF (CNES 09/2026) — opcional
ARQ_PLANO      <- "plano_acao_arboviroses.xlsx" # plano de ação das arboviroses (5W2H + status)
PASTAS_APOIO <- c(
  getwd(),                                        # pasta do app.R
  PASTA_DADOS
  # , "\\\\servidor/pasta_da_sua_equipe/painel_dengue"   # opcional: pasta de rede da equipe
)

# Quando o endereço não bate com a tabela de território, o painel usa a coordenada da residência
# (ID_GEO1/ID_GEO2 do SINAN) e escolhe a UBS mais próxima da mesma RA, até esta distância:
DIST_MAX_KM <- 5

# Ano usado na aba de incidência 
ANO_INCIDENCIA <- 2026

# Diagrama de controle
MOSTRAR_DIAGRAMA <- TRUE
PASTA_HISTORICO  <- "dados_historicos"
PASTA_CACHE      <- "cache"     # pasta criada sozinha, ao lado do app.R, com os dados já processados
# ===============================================================
# FUNÇÕES DE LEITURA
# ===============================================================

# Campo vazio (funciona para texto, número e data)
vazio <- function(x) is.na(x) | trimws(as.character(x)) == ""

# Lê um .DBF do SINAN e corrige acentuação (SINAN exporta em latin1)
ler_dbf <- function(arq) {
  df <- foreign::read.dbf(arq, as.is = TRUE)
  df[] <- lapply(df, function(x) {
    if (is.character(x)) iconv(x, from = "latin1", to = "UTF-8", sub = "") else x
  })
  df$ARQUIVO_ORIGEM <- basename(arq)
  df$DATA_ARQUIVO   <- file.mtime(arq)
  df
}

# Procura os arquivos pelo NOME em qualquer subpasta. Aceita .dbf e .zip (descompacta sozinho).
localizar_arquivos_sinan <- function(pasta, padrao) {
  if (!dir.exists(pasta)) stop("Pasta não encontrada: ", pasta)

  todos <- list.files(pasta, pattern = "\\.(dbf|zip)$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  todos <- todos[grepl(padrao, basename(todos), ignore.case = TRUE)]

  dbfs <- todos[grepl("\\.dbf$", todos, ignore.case = TRUE)]
  zips <- todos[grepl("\\.zip$", todos, ignore.case = TRUE)]

  for (z in zips) {
    destino <- file.path(tempdir(), "sinan_unzip", tools::file_path_sans_ext(basename(z)))
    dir.create(destino, recursive = TRUE, showWarnings = FALSE)
    extraidos <- utils::unzip(z, exdir = destino)
    extraidos <- extraidos[grepl("\\.dbf$", extraidos, ignore.case = TRUE)]
    if (length(extraidos)) Sys.setFileTime(extraidos, file.mtime(z))  # mantém a data do download
    dbfs <- c(dbfs, extraidos)
  }

  if (!length(dbfs)) {
    stop("Nenhum arquivo .dbf/.zip com '", padrao, "' no nome foi encontrado em: ", pasta)
  }
  dbfs
}

# Lê todos os arquivos encontrados e remove notificações repetidas,
# mantendo sempre a versão do download MAIS RECENTE.
# Guarda o resultado já processado em .rds e só relê os .dbf quando algum arquivo mudar
VERSAO_CACHE <- "1"   

com_cache <- function(nome, arquivos, gerar) {
  assinatura <- paste(c(VERSAO_CACHE,
                        sort(paste(basename(arquivos), file.size(arquivos),
                                   format(file.mtime(arquivos), "%Y%m%d%H%M%S")))),
                      collapse = "|")
  arq_cache <- file.path(PASTA_CACHE, paste0(nome, ".rds"))
  
  if (file.exists(arq_cache)) {
    salvo <- tryCatch(readRDS(arq_cache), error = function(e) NULL)
    if (!is.null(salvo) && identical(salvo$assinatura, assinatura)) {
      message("Usando cache: ", arq_cache, " (arquivos não mudaram)")
      return(salvo$dados)
    }
  }
  
  message("Lendo os .dbf e refazendo o cache: ", arq_cache)
  dados <- gerar()
  dir.create(PASTA_CACHE, showWarnings = FALSE, recursive = TRUE)
  tryCatch(saveRDS(list(assinatura = assinatura, dados = dados), arq_cache),
           error = function(e) warning("Não consegui salvar o cache: ", conditionMessage(e)))
  dados
}

carregar_dados_sinan <- function(pasta, padrao) {
  arqs <- localizar_arquivos_sinan(pasta, padrao)
  
  com_cache("base_sinan", arqs, function() {
    message("Lendo ", length(arqs), " arquivo(s):\n",
            paste0(" - ", basename(arqs), collapse = "\n"))
    
    df <- lapply(arqs, ler_dbf) |>
      data.table::rbindlist(fill = TRUE) |>
      as.data.frame()
    
    chaves <- intersect(c("NU_NOTIFIC", "ID_MUNICIP", "DT_NOTIFIC"), names(df))
    
    df %>%
      arrange(desc(DATA_ARQUIVO)) %>%
      distinct(across(all_of(chaves)), .keep_all = TRUE)
  })
}

# Procura um arquivo pelo nome nas pastas indicadas (primeiro direto, depois nas subpastas)
achar_arquivo <- function(nome, pastas) {
  pastas <- pastas[!is.na(pastas) & dir.exists(pastas)]
  for (p in pastas) {
    f <- file.path(p, nome)
    if (file.exists(f)) return(f)
  }
  padrao <- paste0("^", gsub(".", "\\.", nome, fixed = TRUE), "$")
  for (p in pastas) {
    f <- list.files(p, pattern = padrao, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (length(f)) return(f[1])
  }
  NA_character_
}

# Texto sem acento, maiúsculo e sem espaços repetidos (para comparar endereços)
txt <- function(v) {
  if (is.numeric(v)) v <- format(v, scientific = FALSE, trim = TRUE)
  v <- as.character(v)
  v[is.na(v) | v == "NA"] <- ""
  v
}
normaliza_txt <- function(v) {
  stringr::str_squish(stringi::stri_trans_general(toupper(txt(v)), "Latin-ASCII"))
}

# Nome da RA na planilha -> nome da RA usado no painel
RA_PAINEL <- c(
  "ARAPOANGA" = "Arapoanga", "ARAPOANGAS" = "Arapoanga",
  "FERCAL" = "Fercal", "PLANALTINA" = "Planaltina",
  "SOBRADINHO" = "Sobradinho", "SOBRADINHO I" = "Sobradinho",
  "SOBRADINHO II" = "Sobradinho II"
)
ra_painel <- function(v) unname(RA_PAINEL[normaliza_txt(v)])

# -------------------- LEITURA DA BASE ---------------------------
dados <- carregar_dados_sinan(PASTA_DADOS, PADRAO_ARQUIVO) %>%
  mutate(ANO_NOTIFICACAO = lubridate::year(as.Date(DT_NOTIFIC)))

# -------------------- UBS / GSAP (planilha de coordenadas) --------------------
arq_ubs <- achar_arquivo(ARQ_UBS, PASTAS_APOIO)
if (is.na(arq_ubs)) {
  warning("Planilha '", ARQ_UBS, "' não encontrada — UBS/GSAP aparecerão como 'Não localizada'.")
  ubs_raw <- tibble::tibble(GSAP = character(), ra = character(), ubs_padrao = character(),
                            lat = character(), long = character())
} else {
  ubs_raw <- readxl::read_xlsx(arq_ubs, col_types = "text")
}

ubs <- ubs_raw %>%
  transmute(
    UBS = str_squish(ubs_padrao),
    GSAP = str_squish(GSAP),
    NOME_BAIRRO = ra_painel(ra),
    lat = suppressWarnings(as.numeric(gsub(",", ".", lat))),
    long = suppressWarnings(as.numeric(gsub(",", ".", long)))
  ) %>%
  filter(!is.na(UBS), UBS != "") %>%
  distinct(UBS, .keep_all = TRUE)

# Opcional: se a planilha tiver uma coluna CNES (cnes / ID_UNIDADE), a UBS notificadora vira o último recurso
col_cnes <- intersect(c("ID_UNIDADE", "cnes", "CNES", "co_cnes"), names(ubs_raw))
ubs_cnes <- if (length(col_cnes)) {
  tibble::tibble(CNES = str_pad(gsub("\\D", "", ubs_raw[[col_cnes[1]]]), 7, pad = "0"),
                 UBS = str_squish(ubs_raw$ubs_padrao)) %>%
    filter(CNES != "0000000") %>% distinct(CNES, .keep_all = TRUE)
} else NULL

# Nomes das unidades do DF (para mostrar quem notificou)
arq_cnes_df <- achar_arquivo(ARQ_CNES_DF, PASTAS_APOIO)
nomes_cnes <- if (is.na(arq_cnes_df)) {
  tibble::tibble(CNES = character(), NOME_UNIDADE = character())
} else {
  read.csv(arq_cnes_df, colClasses = "character", fileEncoding = "UTF-8") %>%
    transmute(CNES = str_pad(CNES, 7, pad = "0"), NOME_UNIDADE = NOME) %>%
    distinct(CNES, .keep_all = TRUE)
}

# RA que só tem uma GSAP (ex.: Fercal, Arapoanga): dá para saber a GSAP mesmo sem achar a UBS
gsap_unico_ra <- ubs %>%
  filter(!is.na(NOME_BAIRRO)) %>%
  group_by(NOME_BAIRRO) %>%
  summarise(GSAP_RA = if (n_distinct(GSAP) == 1) first(GSAP) else NA_character_, .groups = "drop")

# -------------------- TERRITÓRIO (endereço -> UBS de referência) --------------------
arq_terr <- achar_arquivo(ARQ_TERRITORIO, PASTAS_APOIO)
territorio <- tibble::tibble(NOME_BAIRRO_T = character(), UBS = character(),
                             padrao = character(), cep = character())
if (!is.na(arq_terr)) {
  territorio <- tryCatch(
    readxl::read_xlsx(arq_terr, sheet = "territorio", col_types = "text") %>%
      transmute(
        NOME_BAIRRO_T = ra_painel(ra),
        UBS = str_squish(ubs_padrao),
        padrao = str_squish(stringi::stri_trans_general(txt(padrao_endereco), "Latin-ASCII")),
        cep = gsub("\\D", "", txt(cep))
      ) %>%
      filter(!is.na(UBS), UBS != "", padrao != "" | cep != ""),
    error = function(e) {
      warning("Não consegui ler a aba 'territorio' de ", arq_terr, ": ", conditionMessage(e))
      territorio
    }
  )
  faltando <- setdiff(territorio$UBS, ubs$UBS)
  if (length(faltando)) warning("UBS na tabela de território que não existem em ", ARQ_UBS, ": ",
                                paste(faltando, collapse = ", "))
}

# Distância em km entre um ponto e vários pontos
haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  6371 * 2 * asin(pmin(1, sqrt(a)))
}

# Liga cada notificação à UBS de referência e à GSAP, nesta ordem:
#   1) endereço/bairro/CEP da residência bate com a tabela de território
#   2) coordenada da residência (ID_GEO1/ID_GEO2) -> UBS mais próxima da mesma RA
#   3) (opcional) UBS que notificou, se a planilha tiver CNES
#   4) sem UBS: GSAP preenchida só quando a RA tem uma única GSAP
vincular_ubs_referencia <- function(df) {
  n <- nrow(df)
  col <- function(nm) if (nm %in% names(df)) df[[nm]] else rep(NA_character_, n)

  ubs_ref <- rep(NA_character_, n)
  metodo  <- rep("Não localizada", n)
  dist_km <- rep(NA_real_, n)

  endereco <- normaliza_txt(paste(txt(col("NM_BAIRRO")), txt(col("NM_LOGRADO")),
                                  txt(col("NM_COMPLEM")), txt(col("NM_REFEREN"))))
  endereco <- str_squish(gsub("[[:punct:]]", " ", endereco))   # D'ARMAS = D ARMAS, 1-A = 1 A
  cep <- gsub("\\D", "", txt(col("NU_CEP")))

  # 1) Tabela de território (a primeira linha que bater vale)
  for (i in seq_len(nrow(territorio))) {
    livre <- is.na(ubs_ref)
    if (!any(livre)) break
    t <- territorio[i, ]
    mesma_ra <- if (is.na(t$NOME_BAIRRO_T)) rep(TRUE, n) else df$NOME_BAIRRO == t$NOME_BAIRRO_T
    bate <- rep(FALSE, n)
    if (t$padrao != "") {
      bate <- tryCatch(stringr::str_detect(endereco, stringr::regex(t$padrao, ignore_case = TRUE)),
                       error = function(e) {
                         warning("Padrão inválido na tabela de território: '", t$padrao, "'")
                         rep(FALSE, n)
                       })
    }
    if (t$cep != "") bate <- bate | startsWith(cep, t$cep)
    sel <- livre & mesma_ra & bate
    ubs_ref[sel] <- t$UBS
    metodo[sel]  <- "Endereço (tabela de território)"
  }

  # 2) Coordenada da residência -> UBS mais próxima
  num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", txt(v))))
  g1 <- num(col("ID_GEO1")); g2 <- num(col("ID_GEO2"))
  troca <- !is.na(g1) & g1 < -40                       # se veio longitude no campo 1, inverte
  lat <- ifelse(troca, g2, g1); lon <- ifelse(troca, g1, g2)
  no_df <- !is.na(lat) & !is.na(lon) & lat > -16.1 & lat < -15.4 & lon > -48.4 & lon < -47.2
  ubs_geo <- ubs %>% filter(!is.na(lat), !is.na(long))

  for (k in which(is.na(ubs_ref) & no_df)) {
    cand <- ubs_geo[ubs_geo$NOME_BAIRRO %in% df$NOME_BAIRRO[k], ]
    if (!nrow(cand)) cand <- ubs_geo
    if (!nrow(cand)) break
    d <- haversine_km(lat[k], lon[k], cand$lat, cand$long)
    j <- which.min(d)
    if (d[j] <= DIST_MAX_KM) {
      ubs_ref[k] <- cand$UBS[j]
      dist_km[k] <- round(d[j], 2)
      metodo[k]  <- "Coordenada (UBS mais próxima)"
    }
  }

  # 3) UBS notificadora (só se a planilha tiver CNES)
  if (!is.null(ubs_cnes)) {
    cnes_not <- str_pad(gsub("\\D", "", txt(col("ID_UNIDADE"))), 7, pad = "0")
    ubs_not <- ubs_cnes$UBS[match(cnes_not, ubs_cnes$CNES)]
    sel <- is.na(ubs_ref) & !is.na(ubs_not)
    ubs_ref[sel] <- ubs_not[sel]
    metodo[sel]  <- "UBS notificadora"
  }

  df %>%
    mutate(
      UBS_REF = ubs_ref,
      VINCULO_UBS = metodo,
      DIST_UBS_KM = dist_km,
      ENDERECO_RESID = str_squish(paste(txt(col("NM_LOGRADO")), txt(col("NU_NUMERO")),
                                        txt(col("NM_COMPLEM")), "-", txt(col("NM_BAIRRO"))))
    ) %>%
    left_join(ubs %>% select(UBS, GSAP_UBS = GSAP), by = c("UBS_REF" = "UBS")) %>%
    left_join(gsap_unico_ra, by = "NOME_BAIRRO") %>%
    mutate(
      GSAP_REF = coalesce(GSAP_UBS, GSAP_RA, "Não localizada"),
      UBS_REF  = coalesce(UBS_REF, "Não localizada")
    ) %>%
    select(-GSAP_UBS, -GSAP_RA)
}

# -------------------- FUNÇÕES AUXILIARES -----------------------
extrai_idade_anos <- function(x) {
  x_chr <- as.character(x)
  x_chr[is.na(x_chr)] <- NA_character_
  x_chr <- ifelse(!is.na(x_chr) & str_length(x_chr) < 4,
                  str_pad(x_chr, 4, pad = "0"),
                  x_chr)
  is_ano <- !is.na(x_chr) & str_sub(x_chr, 1, 1) == "4"
  idade <- rep(NA_real_, length(x_chr))
  idade[is_ano] <- as.numeric(str_sub(x_chr[is_ano], 3, 4))
  idade[!is.na(x_chr) & str_sub(x_chr, 1, 1) %in% c("1", "2", "3")] <- 0   # horas, dias ou meses = menor de 1 ano
  return(idade)
}

# -------------------- RECODIFICAÇÕES INICIAIS -------------------
dados <- dados %>%
  filter(SG_UF == 53) %>%
  mutate(
    NM_BAIRRO = str_to_upper(str_trim(NM_BAIRRO)),
    NOME_BAIRRO = case_when(
      ID_BAIRRO == 6010 | ID_DISTRIT == 568 |
        str_detect(NM_BAIRRO, "ARAPOANGAS|ARAPONGA|ARAPOANGA") ~ "Arapoanga",
      ID_BAIRRO %in% c(6020,6030,6040,6050,6060,6999) | ID_DISTRIT == 17 |
        str_detect(NM_BAIRRO, "JARDIM RORIZ|JD RORIZ|JARDIN RORIZ|JARDIM RORIS|VILA F[ÁA]TIMA|VILA DE F[ÁA]TIMA|SUCUPIRA|VILA MILITAR|BURITIS|SETOR RESIDENCIAL LESTE|HORTA COMUNIT[ÁA]RIA|VILA VICENTINA|TRADICIONAL|SETOR TRADICIONAL|VALE DO AMANHECER|EST[ÂA]NCIA|MESTRE D'ARMAS|C[ÓO]RREGO DO ARROZAL|BICA DO DER") ~ "Planaltina",
      ID_BAIRRO %in% c(5010,5020,5030,5040,5999) | ID_DISTRIT == 11 |
        str_detect(NM_BAIRRO, "SOBRADINHO I\\b|SOBRADINHO 1\\b|NOVA COLINA|ALTO DA BOA VISTA|ALFAMA|NOVA DIGN[ÉE]IA|COLORADO|GRANDE COLORADO|VILA DNOCS|LAGO OESTE") ~ "Sobradinho",
      ID_BAIRRO %in% c(26010,26020,26030,26999) | ID_DISTRIT == 34 |
        str_detect(NM_BAIRRO, "SOBRADINHO II|SOBRADINHO 2\\b|SETOR DE MANS[ÕO]ES|VILA BASEVI") ~ "Sobradinho II",
      ID_BAIRRO %in% c(31010,31020,31999) | ID_DISTRIT == 435 |
        str_detect(NM_BAIRRO, "FERCAL|C[ÓO]RREGO DO OURO|RUA DO MATO|ENGENHO VELHO") ~ "Fercal",
      TRUE ~ "Outro"
    ),
    STATUS_CASO = ifelse(vazio(DT_ENCERRA), "Em acompanhamento", "Encerrado"),
    STATUS_NOTIFICACAO = case_when(
      !vazio(DT_DIGITA) & !vazio(DT_ENCERRA) ~ "Encerrada",
      !vazio(DT_DIGITA) ~ "Digitada",
      TRUE ~ "Pendente"
    ),
    DESFECHO_DENGUE = ifelse(vazio(DT_ENCERRA), "Aguardando encerramento", "Encerrado"),
    ENCAMINHAMENTO = NA_character_,
    PENDENTE = ifelse(vazio(DT_ENCERRA), "Pendente", "Encerrada"),
    IDADE_ANOS = extrai_idade_anos(NU_IDADE_N)
  ) %>%
  filter(NOME_BAIRRO != "Outro") %>%
  vincular_ubs_referencia()

message("Vínculo com UBS de referência:\n",
        paste0(" - ", names(table(dados$VINCULO_UBS)), ": ", table(dados$VINCULO_UBS), collapse = "\n"))
# -------------------- EDIÇÕES DAS PENDÊNCIAS (ficam salvas para toda a equipe) --------------------
# Cada vez que alguém salva, uma linha é acrescentada neste arquivo (na pasta do painel).
# Vale sempre a edição mais recente de cada notificação.
ARQ_EDICOES <- "edicoes_pendencias.csv"
CAMPOS_EDITAVEIS <- c("STATUS_CASO", "STATUS_NOTIFICACAO", "DESFECHO_DENGUE",
                      "ENCAMINHAMENTO", "GSAP_REF", "UBS_REF")

ler_edicoes <- function(arq = ARQ_EDICOES) {
  if (!file.exists(arq)) return(NULL)
  ed <- tryCatch(read.csv2(arq, colClasses = "character", fileEncoding = "UTF-8"),
                 error = function(e) NULL)
  if (is.null(ed) || !nrow(ed)) return(NULL)
  ed %>% arrange(DATA_HORA) %>% group_by(NU_NOTIFIC) %>% slice_tail(n = 1) %>% ungroup()
}

aplicar_edicoes <- function(df, ed) {
  df <- df %>% mutate(NU_NOTIFIC = as.character(NU_NOTIFIC))
  if (is.null(ed) || !nrow(ed)) {
    return(df %>% mutate(EDITADO_POR = NA_character_, DATA_HORA = NA_character_))
  }
  ed <- ed %>% select(NU_NOTIFIC, any_of(CAMPOS_EDITAVEIS), EDITADO_POR, DATA_HORA)
  df <- df %>% left_join(ed, by = "NU_NOTIFIC", suffix = c("", ".ed"))
  for (v in CAMPOS_EDITAVEIS) {
    nv <- paste0(v, ".ed")
    if (nv %in% names(df)) df[[v]] <- ifelse(!is.na(df[[nv]]), df[[nv]], as.character(df[[v]]))
  }
  df %>% select(-ends_with(".ed"))
}
# População estimada 2026 — projeção InfoSaúde 2026 (Plano Regional de Contingência das Arboviroses).
# Planaltina e Arapoanga: total de Planaltina (221.859) distribuído pela proporção da PDAD 2024 (IPEDF):
# Planaltina 71,3% e Arapoanga 28,7%.
pop_norte <- tibble::tibble(
  NOME_BAIRRO = c("Arapoanga","Fercal","Planaltina","Sobradinho","Sobradinho II"),
  pop_2025    = c(63689, 9503, 158170, 75970, 85977)
)

# -------------------- FUNÇÃO PADRÃO DE RECORTE DE BAIRRO --------------------
recod_ra_norte <- function(df) {
  df %>%
    dplyr::mutate(
      dplyr::across(where(is.character), ~ stringi::stri_enc_toutf8(.)),
      NM_BAIRRO = stringr::str_to_upper(stringr::str_squish(NM_BAIRRO)),
      NM_BAIRRO_ASC = stringi::stri_trans_general(NM_BAIRRO, "Latin-ASCII"),
      ID_DISTRIT_RESID = suppressWarnings(as.integer(ID_DISTRIT)),
      NOME_BAIRRO = dplyr::case_when(
        ID_BAIRRO == 216 | ID_DISTRIT_RESID == 568 |
          stringr::str_detect(NM_BAIRRO_ASC, "ARAPOANGAS|ARAPONGA|ARAPOANGA") ~ "Arapoanga",

        ID_BAIRRO %in% c(217, 218, 219, 220, 221, 222) | ID_DISTRIT_RESID == 17 |
          stringr::str_detect(
            NM_BAIRRO_ASC,
            "JARDIM RORIZ|JD RORIZ|JARDIN RORIZ|JARDIM RORIS|VILA FATIMA|VILA DE FATIMA|SUCUPIRA|VILA MILITAR|BURITIS|SETOR RESIDENCIAL LESTE|HORTA COMUNITARIA|VILA VICENTINA|TRADICIONAL|SETOR TRADICIONAL|VALE DO AMANHECER|ESTANCIA|MESTRE D'ARMAS|CORREGO DO ARROZAL|BICA DO DER"
          ) ~ "Planaltina",

        ID_BAIRRO %in% c(266, 267, 268, 269, 274) | ID_DISTRIT_RESID == 11 |
          stringr::str_detect(
            NM_BAIRRO_ASC,
            "SOBRADINHO I\\b|SOBRADINHO 1\\b|NOVA COLINA|ALTO DA BOA VISTA|ALFAMA|NOVA DIGNIA|COLORADO|GRANDE COLORADO|VILA DNOCS|LAGO OESTE"
          ) ~ "Sobradinho",

        ID_BAIRRO %in% c(270, 271, 272, 273) | ID_DISTRIT_RESID == 34 |
          stringr::str_detect(NM_BAIRRO_ASC, "SOBRADINHO II|SOBRADINHO 2\\b|SETOR DE MANSOES|VILA BASEVI") ~ "Sobradinho II",

        ID_BAIRRO %in% c(275, 276, 277) | ID_DISTRIT_RESID == 435 |
          stringr::str_detect(NM_BAIRRO_ASC, "FERCAL|CORREGO DO OURO|RUA DO MATO|ENGENHO VELHO") ~ "Fercal",

        TRUE ~ "Outro"
      )
    ) %>%
    dplyr::select(-NM_BAIRRO_ASC)
}

# -------------------- LEITURA ANUAL (DIAGRAMA DE CONTROLE) --------------------
# Só é usada quando MOSTRAR_DIAGRAMA = TRUE. Lê TODOS os .dbf de PASTA_HISTORICO (e subpastas),
# com qualquer nome. O ano vem da data de notificação de cada registro.
COLS_HIST <- c("NU_NOTIFIC", "ID_MUNICIP", "DT_NOTIFIC", "SG_UF", "NM_BAIRRO", "ID_BAIRRO", "ID_DISTRIT", "CLASSI_FIN", "DT_SIN_PRI")

carregar_historico <- function() {
  if (!dir.exists(PASTA_HISTORICO)) return(NULL)
  arqs <- list.files(PASTA_HISTORICO, pattern = "\\.dbf$", recursive = TRUE,
                     full.names = TRUE, ignore.case = TRUE)
  if (!length(arqs)) return(NULL)

  partes <- lapply(arqs, function(a) {
    df <- tryCatch(foreign::read.dbf(a, as.is = TRUE), error = function(e) {
      warning("Não consegui ler ", basename(a), ": ", conditionMessage(e)); NULL
    })
    if (is.null(df)) return(NULL)
    df <- df[, intersect(COLS_HIST, names(df)), drop = FALSE]
    if ("NM_BAIRRO" %in% names(df)) df$NM_BAIRRO <- iconv(df$NM_BAIRRO, "latin1", "UTF-8", sub = "")
    df <- df[!is.na(df$SG_UF) & as.character(df$SG_UF) == "53", , drop = FALSE]
    anos <- table(lubridate::year(as.Date(df$DT_NOTIFIC)))
    message("Histórico: ", basename(a), " -> ", paste0(names(anos), " (", anos, ")", collapse = ", "))
    df
  })

  df <- as.data.frame(data.table::rbindlist(partes, fill = TRUE))
  if (!nrow(df)) return(NULL)
  chaves <- intersect(c("NU_NOTIFIC", "ID_MUNICIP", "DT_NOTIFIC"), names(df))

  df %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(chaves)), .keep_all = TRUE) %>%   # arquivo repetido não conta 2x
    recod_ra_norte() %>%
    dplyr::mutate(
      data_not = dplyr::coalesce(lubridate::as_date(DT_SIN_PRI), lubridate::as_date(DT_NOTIFIC)),
      ano = lubridate::epiyear(data_not),
      se = lubridate::epiweek(data_not)
    ) %>%
    dplyr::filter(!is.na(data_not), !is.na(se), NOME_BAIRRO != "Outro", !CLASSI_FIN %in% c(5, "5")) %>%
    dplyr::select(ano, se, NOME_BAIRRO)
}

historico <- if (MOSTRAR_DIAGRAMA) {
  arqs_hist <- if (dir.exists(PASTA_HISTORICO)) {
    list.files(PASTA_HISTORICO, pattern = "\\.dbf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  } else character()
  com_cache("historico", arqs_hist, carregar_historico)
} else NULL
# -------------------- PLANO DE AÇÃO (ARBOVIROSES) --------------------
ORDEM_ESTAGIOS <- c("1 - Preparação", "2 - Mobilização", "3 - Alerta", "4 - Emergência", "5 - Crise")
NIVEIS_STATUS  <- c("Atrasada", "A iniciar", "Em andamento", "Em execução contínua",
                    "Concluída", "Cancelada", "Aguardando ativação")

arq_plano <- achar_arquivo(ARQ_PLANO, PASTAS_APOIO)

# Lê as duas abas da planilha (estágio atual e ações)
ler_plano_acao <- function(arq) {
  if (is.na(arq) || !file.exists(arq)) {
    return(list(acoes = NULL, estagio = NA_character_, data_decisao = as.Date(NA), obs = ""))
  }
  est <- readxl::read_xlsx(arq, sheet = "estagio_atual", col_types = "text")
  valor <- function(campo) {
    v <- est$valor[est$campo == campo]
    if (length(v)) v[1] else NA_character_
  }
  list(
    acoes = readxl::read_xlsx(arq, sheet = "acoes"),
    estagio = valor("estagio_atual"),
    data_decisao = suppressWarnings(as.Date(as.numeric(valor("data_decisao")), origin = "1899-12-30")),
    obs = valor("observacao")
  )
}

# Regras do status que aparece no painel
calcular_status_plano <- function(acoes, estagio_atual, hoje = Sys.Date()) {
  if (is.null(acoes) || !nrow(acoes)) return(acoes)
  nivel_atual <- match(estagio_atual, ORDEM_ESTAGIOS)
  if (is.na(nivel_atual)) nivel_atual <- 1
  
  acoes %>%
    mutate(
      nivel = match(estagio, ORDEM_ESTAGIOS),
      ativa = is.na(nivel) | nivel <= nivel_atual,   # "Rotina" (sem estágio) fica sempre ativa
      prazo_inicio = as.Date(prazo_inicio),
      prazo_fim = as.Date(prazo_fim),
      data_atualizacao = as.Date(data_atualizacao),
      status_equipe = str_squish(coalesce(as.character(status), "")),
      STATUS_PAINEL = case_when(
        !ativa ~ "Aguardando ativação",
        status_equipe == "Concluída" ~ "Concluída",
        status_equipe == "Cancelada" ~ "Cancelada",
        !is.na(prazo_fim) & prazo_fim < hoje ~ "Atrasada",
        status_equipe == "Em andamento" & coalesce(prazo_tipo, "") == "Contínuo" ~ "Em execução contínua",
        status_equipe == "Em andamento" ~ "Em andamento",
        TRUE ~ "A iniciar"
      ),
      STATUS_PAINEL = factor(STATUS_PAINEL, levels = NIVEIS_STATUS)
    )
}

if (is.na(arq_plano)) warning("Planilha '", ARQ_PLANO, "' não encontrada — a aba Plano de Ação ficará vazia.")
# -------------------- INDICADORES OPERACIONAIS (InfoSaúde) --------------------
# Planilha semanal de atendimentos por dengue (InfoSaúde). O painel procura, nas pastas de apoio,
# o .xlsx mais recente cujo nome COMEÇA com o texto abaixo (ex.: BANCO_INDICADORES_DENGUE_2023_2026.xlsx).
PADRAO_INDICADORES <- "BANCO_INDICADORES_DENGUE"
ANO_INICIO_SERIE   <- 2023   # primeiro ano da aba Série histórica

# Estágios e cores do Plano de Contingência das Arboviroses 2026/2027
ESTAGIOS_OP <- c("1 - Inter-epidêmico", "2 - Mobilização", "3 - Alerta", "4 - Emergência", "5 - Crise")
CORES_ESTAGIO <- c("1 - Inter-epidêmico" = "#2E8B57", "2 - Mobilização" = "#E2B007",
                   "3 - Alerta" = "#E07B00", "4 - Emergência" = "#C62828", "5 - Crise" = "#7B3FA0")

# Procura a planilha pelo começo do nome (pega a mais recente, se houver mais de uma)
achar_planilha_indicadores <- function(pastas = PASTAS_APOIO, padrao = PADRAO_INDICADORES) {
  pastas <- pastas[!is.na(pastas) & dir.exists(pastas)]
  f <- unlist(lapply(pastas, list.files, pattern = paste0("^", padrao, ".*\\.xlsx$"),
                     recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
  if (!length(f)) return(NA_character_)
  f[which.max(file.mtime(f))]
}

# Lê a aba BANCO_CONSOLIDADO. Do InfoSaúde o painel usa só os atendimentos;
# notificações e casos prováveis continuam vindo do SINAN.
ler_indicadores <- function(arq) {
  df <- readxl::read_xlsx(arq, sheet = "BANCO_CONSOLIDADO")
  nomes <- normaliza_txt(names(df))
  coluna <- function(regex) {
    i <- grep(regex, nomes)[1]
    if (is.na(i)) stop("Coluna não encontrada na planilha de indicadores: ", regex)
    df[[i]]
  }
  tibble::tibble(
    ano       = suppressWarnings(as.integer(coluna("^ANO$"))),
    se        = suppressWarnings(as.integer(coluna("^SEMANA EPIDEMIOLOGICA$"))),
    inicio_se = as.Date(coluna("^INICIO DA SE$")),
    atend     = suppressWarnings(as.numeric(coluna("^ATENDIMENTOS POR DENGUE$"))),
    total     = suppressWarnings(as.numeric(coluna("^TOTAL DE ATENDIMENTOS$")))
  ) %>%
    filter(!is.na(ano), !is.na(se), !is.na(atend)) %>%
    arrange(ano, se)
}

# Calcula os indicadores e o estágio indicado em cada semana (critérios do Quadro do Plano)
calcular_estagios <- function(ind) {
  ind %>%
    arrange(ano, se) %>%
    mutate(
      # Ind. 1: 4 últimas semanas (esta + 3 anteriores) contra as 4 semanas antes delas
      soma4     = atend + lag(atend, 1) + lag(atend, 2) + lag(atend, 3),
      soma4_ant = lag(soma4, 4),
      ind1      = ifelse(!is.na(soma4_ant) & soma4_ant > 0, 100 * (soma4 - soma4_ant) / soma4_ant, NA_real_),
      # Ind. 2: % de atendimentos de dengue no total de atendimentos da semana
      ind2      = ifelse(!is.na(total) & total > 0, 100 * atend / total, NA_real_),
      var_sem   = ifelse(!is.na(lag(atend)) & lag(atend) > 0, 100 * (atend / lag(atend) - 1), NA_real_),
      est_ind1  = case_when(
        is.na(ind1) ~ NA_integer_,
        ind1 < 10   ~ 1L,
        ind1 < 50   ~ 2L,
        !is.na(ind2) & ind2 >= 3 ~ 4L,   # >= 50% com Ind. 2 >= 3%  -> Emergência
        !is.na(ind2) & ind2 >= 1 ~ 3L,   # >= 50% com Ind. 2 >= 1%  -> Alerta
        TRUE ~ 2L                        # >= 50% sem a condição    -> fica em Mobilização
      ),
      est_ind2  = case_when(
        is.na(ind2) ~ NA_integer_,
        ind2 < 1  ~ 1L,
        ind2 < 3  ~ 2L,
        ind2 < 5  ~ 3L,
        ind2 < 15 ~ 4L,
        TRUE      ~ 5L
      ),
      # Basta um indicador atingir o critério para subir de estágio
      estagio   = suppressWarnings(pmax(est_ind1, est_ind2, na.rm = TRUE))
    ) %>%
    select(-soma4, -soma4_ant)
}
# ------------------------- UI ----------------------------------
abas <- list(
  tabPanel("Visão Geral",
           br(),
           fluidRow(
             column(6, div(class="card",
                           h4("Total de notificações", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("total_notificacoes"), style="text-align:center; color:#111111;"))),
             column(6, div(class="card",
                           h4("Pendentes", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("notificacoes_pendentes"), style="text-align:center; color:#111111;")))
           ),
           fluidRow(
             column(3, div(class="card",
                           h4("Casos prováveis", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("card_provaveis"), style="text-align:center; color:#111111;"))),
             column(3, div(class="card",
                           h4("Confirmados", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("card_confirmados"), style="text-align:center; color:#111111;"))),
             column(3, div(class="card",
                           h4("Sinais de alarme + grave", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("card_graves"), style="text-align:center; color:#BF0413;"))),
             column(3, div(class="card",
                           h4("Óbitos", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("card_obitos"), style="text-align:center; color:#73030D;"),
                           tags$p(textOutput("card_obitos_inv", inline = TRUE),
                                  style="text-align:center; color:#4B5563; font-size:12px;")))
           ),
           tags$p(style="color:#4B5563; font-size:12px; text-align:center;",
                  textOutput("info_arquivos", inline = TRUE))
  ),
  tabPanel("Perfil Epidemiológico",
           br(),
           fluidRow(
             column(4, plotOutput("grafico_sexo", height="360px")),
             column(4, plotOutput("grafico_faixa_etaria", height="360px")),
             column(4, plotOutput("grafico_raca", height="360px"))
           ),
           br(),
           fluidRow(
             column(7, div(class="card", plotOutput("grafico_graves_idade", height="380px"))),
             column(5, div(class="card", plotOutput("grafico_gestantes", height="380px")))
           )
  ),
  tabPanel("Desfechos",
           br(),
           div(class="card",
               h4("Classificação final por Semana Epidemiológica", style="text-align:center; color:#111111;"),
               plotOutput("grafico_classi_se", height="420px"),
               tags$p(style="color:#111111; font-size:12px; margin-top:6px;",
                      "CLASSI_FIN: 5=Descartado, 10=Dengue, 11=Dengue c/ alarme, 12=Dengue grave, 13=Chikungunya; demais valores → Prováveis.")
           ),
           br(),
           fluidRow(
             column(6,
                    div(class="card",
                        h4("Evolução dos casos (%, total selecionado)", style="text-align:center; color:#111111;"),
                        plotOutput("grafico_evolucao", height="420px"),
                        tags$p(style="color:#111111; font-size:12px; margin-top:6px;",
                               "EVOLUCAO: 1=Cura, 2=Óbito pelo agravo, 3=Óbito por outras causas, 4=Óbito em investigação, 9=Ignorado.")
                    )
             ),
             column(6,
                    div(class="card",
                        h4("Hospitalização (%, total selecionado)", style="text-align:center; color:#111111;"),
                        plotOutput("grafico_hosp", height="420px"),
                        tags$p(style="color:#111111; font-size:12px; margin-top:6px;",
                               "HOSPITALIZ: 1=Sim, 2=Não, 9=Ignorado.")
                    )
             )
           ),
           br(),
           fluidRow(
             column(6,
                    div(class="card",
                        h4("Critério de confirmação (casos confirmados)", style="text-align:center; color:#111111;"),
                        plotOutput("grafico_criterio", height="380px"),
                        tags$p(style="color:#111111; font-size:12px; margin-top:6px;",
                               "CRITERIO: 1=Laboratorial, 2=Clínico-epidemiológico, 3=Em investigação.")
                    )
             ),
             column(6,
                    div(class="card",
                        h4("Resultado dos exames (% das notificações)", style="text-align:center; color:#111111;"),
                        plotOutput("grafico_testagem", height="380px"),
                        tags$p(style="color:#111111; font-size:12px; margin-top:6px;",
                               "RESUL_NS1, RESUL_SORO, RESUL_PCR_: 1=Positivo, 2=Negativo, 3=Inconclusivo, 4=Não realizado.")
                    )
             )
           )
  ),
  tabPanel("Pendências",
           br(),
           div(class="card", h4("Notificações em aberto", style="text-align:center; color:#0D1F3C;"),
               DTOutput("tabela_pendentes")),
           fluidRow(
             column(4, div(class="card",
                           h4("Encerramento oportuno (≤ 60 dias)", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("card_oportuno"), style="text-align:center; color:#111111;"),
                           tags$p("Notificações com mais de 60 dias encerradas no prazo. Referência: 80%.",
                                  style="text-align:center; color:#4B5563; font-size:12px;"))),
             column(8, div(class="card",
                           h4("Encerramento oportuno por UBS de referência", style="text-align:center; color:#0D1F3C;"),
                           DTOutput("tabela_oportuno")))
           )
  ),
  tabPanel("Território (UBS/GSAP)",
           br(),
           fluidRow(
             column(6, div(class="card",
                           h4("Notificações por GSAP de referência", style="text-align:center; color:#0D1F3C;"),
                           plotOutput("grafico_gsap", height="380px"))),
             column(6, div(class="card",
                           h4("Como o endereço foi ligado à UBS", style="text-align:center; color:#0D1F3C;"),
                           plotOutput("grafico_vinculo", height="380px")))
           ),
           div(class="card",
               h4("Notificações por UBS de referência", style="text-align:center; color:#0D1F3C;"),
               DTOutput("tabela_ubs")),
           div(class="card",
               h4("Endereços sem UBS — use para completar a tabela de território",
                  style="text-align:center; color:#0D1F3C;"),
               tags$p(style="color:#4B5563; font-size:12px;",
                      "Bairros/logradouros mais frequentes entre as notificações que não foram ligadas a nenhuma UBS. ",
                      "Copie o texto para a coluna 'padrao_endereco' do arquivo ", ARQ_TERRITORIO, "."),
               DTOutput("tabela_sem_ubs")),
           div(class="card",
               h4("Unidades notificadoras (CNES) que não estão na planilha de UBS",
                  style="text-align:center; color:#0D1F3C;"),
               tags$p(style="color:#4B5563; font-size:12px;",
                      "Se algum destes códigos for de uma UBS da Região Norte, copie o código para a coluna 'cnes' ",
                      "da linha dessa UBS em ", ARQ_UBS, ". Hospitais, UPAs e laboratórios podem ficar de fora."),
               DTOutput("tabela_cnes_faltando"))
  ),
  tabPanel("Incidência (Boxplot por mês)",
           br(),
           div(class="card",
               h4(paste0("Distribuição mensal da incidência por 100.000 hab. — RA Norte (", ANO_INCIDENCIA, ")"),
                  style="text-align:center; color:#0D1F3C;"),
               plotOutput("boxplot_incidencia_mes", height="460px"),
               tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                      "Incidência mensal por RA = (casos prováveis no mês / população estimada 2026) × 100.000. ",
                      "População: projeção InfoSaúde 2026; Planaltina e Arapoanga distribuídas pela proporção da PDAD 2024 (IPEDF).")
           ),
           div(class="card",
               h4(paste0("Incidência acumulada de casos prováveis por RA (", ANO_INCIDENCIA, ")"),
                  style="text-align:center; color:#0D1F3C;"),
               plotOutput("inc_acumulada_ra", height="360px"),
               tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                      "Classificação do Ministério da Saúde: baixa (< 100), média (100 a 299) e alta (≥ 300) casos por 100.000 hab.")
           )
  ),
  tabPanel("Sorotipo",
           br(),
           div(class="card",
               h4("Sorotipo por Semana Epidemiológica", style="text-align:center; color:#0D1F3C;"),
               plotOutput("grafico_sorotipo_se", height="420px"),
               tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                      "Codificação SOROTIPO: 1=DENV-1, 2=DENV-2, 3=DENV-3, 4=DENV-4; demais valores → Negativo.")
           )
  ),
  tabPanel("Qualidade dos dados",
           br(),
           div(class="card",
               h4("Completude dos campos-chave da ficha", style="text-align:center; color:#0D1F3C;"),
               plotOutput("grafico_completude", height="380px"),
               tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                      "Campo em branco ou 'Ignorado (9)' conta como não preenchido. ",
                      "Classificação: excelente ≥ 90%, bom 75–89%, regular 50–74%, ruim < 50%.")
           ),
           div(class="card",
               h4("Completude por UBS de referência (%)", style="text-align:center; color:#0D1F3C;"),
               DTOutput("tabela_completude")),
           div(class="card",
               h4("Exames realizados por unidade notificadora", style="text-align:center; color:#0D1F3C;"),
               tags$p(style="color:#4B5563; font-size:12px;",
                      "% de notificações com pelo menos um resultado de NS1, sorologia IgM ou RT-PCR ",
                      "(positivo, negativo ou inconclusivo). Só entram notificações com mais de 15 dias. ",
                      "Vermelho < 25%, amarelo 25–49%, verde ≥ 50%."),
               DTOutput("tabela_exames_unidade"))
  ),
  tabPanel("Mapa",
           br(),
           div(class="card",
               radioButtons("tipo_mapa", NULL,
                            choices = c("Residência (UBS de referência)", "Unidade notificadora"),
                            inline = TRUE),
               leafletOutput("mapa_calor", height = "600px"),
               tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                      "Casos prováveis. Residência: casos agrupados no ponto da UBS de referência do território ",
                      "(o SINAN não traz a coordenada da residência). Unidade notificadora: UBS, hospitais regionais, ",
                      "UPAs e policlínicas da Região Norte. Clique nas bolinhas para ver o número de casos.")
           )
  ),
  tabPanel("Plano de Ação",
           br(),
           div(style = "text-align:right; margin-bottom:8px;",
               actionButton("plano_atualizar", "Atualizar plano de ação",
                            icon = icon("rotate"), class = "btn-primary btn-sm")),
           uiOutput("plano_banner"),
           div(class = "card",
               h4("Indicadores da AGR vinculados ao plano (arboviroses)", style = "text-align:center; color:#0D1F3C;"),
               tags$p(textOutput("ind_agr_periodo", inline = TRUE),
                      style = "text-align:center; color:#4B5563; font-size:12px;"),
               fluidRow(
                 column(3, uiOutput("ind27_card")),
                 column(3, uiOutput("ind30_card")),
                 column(6, plotOutput("ind_agr_mensal", height = "230px"))
               )),
           fluidRow(
             column(4, selectInput("plano_estagio", "Estágio operacional:",
                                   choices = c("Todos", ORDEM_ESTAGIOS, "Rotina (todos os estágios)"),
                                   selected = "Todos")),
             column(4, selectInput("plano_eixo", "Eixo:", choices = "Todos", selected = "Todos")),
             column(4, selectInput("plano_status", "Status:",
                                   choices = c("Todos", NIVEIS_STATUS), selected = "Todos"))
           ),
           fluidRow(
             column(2, div(class="card", h5("Ativas", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("plano_n_ativas"), style="text-align:center; color:#111111;"))),
             column(2, div(class="card", h5("A iniciar", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("plano_n_iniciar"), style="text-align:center; color:#B45309;"))),
             column(3, div(class="card", h5("Em andamento / contínuas", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("plano_n_andamento"), style="text-align:center; color:#1D4ED8;"))),
             column(2, div(class="card", h5("Concluídas", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("plano_n_concluidas"), style="text-align:center; color:#1B7F3B;"))),
             column(3, div(class="card", h5("Atrasadas", style="text-align:center; color:#C9A84C;"),
                           h3(textOutput("plano_n_atrasadas"), style="text-align:center; color:#BF0413;")))
           ),
           div(class="card",
               h4("Situação das ações por eixo", style="text-align:center; color:#0D1F3C;"),
               plotOutput("plano_grafico_eixo", height="320px")),
           div(class="card",
               h4("Matriz de ações (5W2H)", style="text-align:center; color:#0D1F3C;"),
               tags$p(style="color:#4B5563; font-size:12px;",
                      "Para atualizar status, prazos ou observações, edite a planilha ", ARQ_PLANO,
                      " (aba 'acoes') e salve. O painel atualiza sozinho em até 1 minuto."),
               DTOutput("plano_tabela"))
  ),
  tabPanel("Indicadores operacionais",
           br(),
           uiOutput("ind_banner"),
           fluidRow(
             column(3, uiOutput("ind1_card")),
             column(3, uiOutput("ind2_card")),
             column(3, uiOutput("ind_pcr_card")),
             column(3, uiOutput("ind_sorotipo_card"))
           ),
           div(class = "card",
               fluidRow(column(3, selectInput("ind_ano", "Ano:", choices = NULL))),
               h4("Estágio indicado em cada semana", style = "text-align:center; color:#0D1F3C;"),
               plotOutput("ind_faixa_estagio", height = "140px"),
               fluidRow(
                 column(6, plotOutput("ind1_grafico", height = "330px")),
                 column(6, plotOutput("ind2_grafico", height = "330px"))
               )),
           div(class = "card",
               h4("Atendimentos por dengue × casos prováveis notificados", style = "text-align:center; color:#0D1F3C;"),
               plotOutput("ind_atend_casos", height = "330px"),
               tags$p(style = "color:#4B5563; font-size:12px; margin-top:6px;",
                      "Atendimentos: InfoSaúde (CID/CIAP de dengue). Casos prováveis: SINAN, pela semana de início dos sintomas. ",
                      "Muitos atendimentos e poucas notificações na mesma semana podem indicar subnotificação ",
                      "(lembrando que o mesmo paciente pode ser atendido mais de uma vez).")),
           div(class = "card", style = "font-size:13px; line-height:1.55; color:#111111;",
               h4("Como os indicadores são calculados", style = "color:#0D1F3C;"),
               tags$ul(
                 tags$li(tags$b("Ind. 1 — Aumento nos atendimentos: "),
                         "soma dos atendimentos por dengue nas 4 últimas semanas, menos a soma das 4 semanas anteriores, ",
                         "dividido pela soma das 4 semanas anteriores (× 100). < 10% inter-epidêmico; 10% a < 50% mobilização; ",
                         "≥ 50% alerta (se o Ind. 2 for ≥ 1%) ou emergência (se o Ind. 2 for ≥ 3%)."),
                 tags$li(tags$b("Ind. 2 — % de atendimentos de dengue: "),
                         "atendimentos por dengue ÷ total de atendimentos da semana (× 100). < 1% inter-epidêmico; ",
                         "1% a < 3% mobilização; 3% a < 5% alerta; 5% a < 15% emergência; ≥ 15% crise."),
                 tags$li(tags$b("Positividade de PCR e inversão de sorotipo: "),
                         "ainda sem dados no painel (fonte do plano: GAL/Trakcare)."),
                 tags$li(tags$b("Estágio indicado: "),
                         "o maior estágio atingido entre os indicadores, porque basta um indicador para subir de estágio. ",
                         "Para voltar ao estágio anterior, todos os indicadores precisam estar naquele nível ou abaixo.")
               ),
               tags$p(tags$b("Cuidados: "),
                      "os atendimentos são da Região de Saúde Norte inteira e não mudam com os filtros de RA, GSAP ou UBS. ",
                      "Com poucos atendimentos por semana, pequenas variações já passam de 10% no Ind. 1. ",
                      "O estágio mostrado aqui é um apoio à decisão: a ativação do estágio operacional é decidida de forma ",
                      "colegiada no CTR-ARBO (Plano de Contingência das Arboviroses — Região de Saúde Norte 2026/2027)."))
  ),
  tabPanel("Série histórica",
           br(),
           div(class = "card",
               h4(textOutput("serie_titulo", inline = TRUE), style = "text-align:center; color:#0D1F3C;"),
               plotOutput("serie_casos", height = "400px"),
               tags$p(style = "color:#4B5563; font-size:12px; margin-top:6px;",
                      "Casos prováveis (todas as notificações, exceto descartadas), pela semana de início dos sintomas. ",
                      "Respeita o filtro de Região Administrativa. As semanas mais recentes do ano atual podem subir ",
                      "por atraso de notificação.")),
           div(class = "card",
               h4("Atendimentos por dengue por semana epidemiológica (InfoSaúde)", style = "text-align:center; color:#0D1F3C;"),
               plotOutput("serie_atend", height = "360px"),
               tags$p(style = "color:#4B5563; font-size:12px; margin-top:6px;",
                      "Total da Região de Saúde Norte; não muda com os filtros.")),
           div(class = "card",
               h4("Resumo por ano", style = "text-align:center; color:#0D1F3C;"),
               DTOutput("serie_tabela"),
               tags$p(style = "color:#4B5563; font-size:12px; margin-top:6px;",
                      "Incidência calculada com a população de 2026 (projeção InfoSaúde) para todos os anos. ",
                      "Estágio mais alto: maior estágio indicado pelos indicadores operacionais em alguma semana do ano."))
  )
)

if (MOSTRAR_DIAGRAMA) {
  abas <- c(abas, list(
    tabPanel("Diagrama de Controle",
             br(),
             div(class="card",
                 h4("Diagrama de Controle — últimos 10 anos (baseline sem anos epidêmicos)",
                    style="text-align:center; color:#0D1F3C;"),
                 plotOutput("ctrl_chart", height="480px"),
                 tags$p(style="color:#4B5563; font-size:12px; margin-top:6px;",
                        "Baseline (mediana e limites) calculado removendo: 2019, 2020, 2022, 2023 e 2024. ",
                        "Ano corrente traçado em linha. Eixo: semanas epidemiológicas (1–53).")
             ),
             div(class="card", style="font-size:13px; line-height:1.55; color:#111111;",
                 h4("Como ler este diagrama", style="color:#0D1F3C;"),
                 
                 tags$h5(tags$b("1. O que é o diagrama de controle")),
                 tags$p("O diagrama de controle compara, semana a semana, o número de casos do ano atual com o ",
                        "comportamento considerado esperado (endêmico) para a mesma semana nos anos anteriores. ",
                        "Ele permite identificar precocemente quando os casos estão acima do esperado, o que pode ",
                        "indicar o início de uma epidemia, e apoiar a decisão sobre a intensificação das ações de ",
                        "vigilância, controle vetorial e assistência."),
                 
                 tags$h5(tags$b("2. Metodologia utilizada")),
                 tags$ul(
                   tags$li(tags$b("Dados: "), "notificações de dengue do SINAN (DENGON) com residência na Região de Saúde Norte ",
                           "(Planaltina, Arapoanga, Sobradinho, Sobradinho II e Fercal)."),
                   tags$li(tags$b("Casos contados: "), "casos prováveis, ou seja, todas as notificações exceto as descartadas ",
                           "(CLASSI_FIN = 5). Casos ainda em investigação entram na contagem."),
                   tags$li(tags$b("Semana epidemiológica: "), "definida pela data de início dos sintomas (DT_SIN_PRI), com semanas ",
                           "de domingo a sábado, conforme o calendário epidemiológico. Quando a data de sintomas está em branco, ",
                           "usa-se a data de notificação."),
                   tags$li(tags$b("Série histórica: "), "últimos 10 anos disponíveis na pasta de dados históricos."),
                   tags$li(tags$b("Anos excluídos da linha de base: "), "anos epidêmicos (2019, 2020, 2022, 2023 e 2024) e o próprio ano ",
                           "atual. Os anos epidêmicos são retirados para que o nível esperado não fique inflado por epidemias passadas, ",
                           "o que esconderia uma nova epidemia."),
                   tags$li(tags$b("Cálculo, para cada semana epidemiológica: "), "com os anos que sobram (linha de base), calcula-se a ",
                           "mediana, o 1º quartil (Q1) e o 3º quartil (Q3) do número de casos naquela semana. Semanas sem casos ",
                           "contam como zero."),
                   tags$li(tags$b("Limites: "), "Limite Superior de Controle (LSC) = mediana + 1,5 × (Q3 − Q1). ",
                           "Limite Inferior de Controle (LIC) = mediana − 1,5 × (Q3 − Q1), nunca menor que zero. ",
                           "Trata-se de uma adaptação do método dos quartis, usando as cercas de Tukey (1,5 × intervalo ",
                           "interquartil), que são menos sensíveis a valores extremos do que a média e o desvio-padrão.")
                 ),
                 
                 tags$h5(tags$b("3. O que representa cada elemento do gráfico")),
                 tags$ul(
                   tags$li(tags$span(style="color:#1f78b4; font-weight:bold;", "Linha azul contínua (Mediana): "),
                           "número de casos esperado para cada semana. É o nível endêmico, o comportamento típico de um ano não epidêmico."),
                   tags$li(tags$span(style="color:#6baed6; font-weight:bold;", "Faixa azul clara (Q1 a Q3): "),
                           "variação usual dos casos. Em metade dos anos da linha de base, os casos daquela semana ficaram dentro desta faixa."),
                   tags$li(tags$span(style="color:#33a02c; font-weight:bold;", "Linha verde tracejada (LSC): "),
                           "limite superior de controle. Valores acima dele indicam excesso de casos em relação ao esperado ",
                           "(possível situação epidêmica)."),
                   tags$li(tags$span(style="color:#6a3d9a; font-weight:bold;", "Linha roxa tracejada (LIC): "),
                           "limite inferior de controle. Valores abaixo dele indicam menos casos que o esperado. Pode refletir ",
                           "baixa transmissão, mas também subnotificação ou atraso de digitação."),
                   tags$li(tags$span(style="color:#d62728; font-weight:bold;", "Linha vermelha com pontos (Ano atual): "),
                           "casos prováveis do ano corrente em cada semana epidemiológica. É a linha que deve ser comparada com as demais.")
                 ),
                 tags$p(tags$b("Interpretação: "),
                        "ano atual dentro da faixa Q1–Q3 indica situação dentro do esperado; entre Q3 e o LSC indica situação de ",
                        "alerta, que merece acompanhamento mais próximo; acima do LSC por duas ou mais semanas seguidas indica ",
                        "excesso de casos e possível epidemia, devendo ser discutido no CTR-ARBO."),
                 
                 tags$h5(tags$b("4. Cuidados na leitura")),
                 tags$ul(
                   tags$li("As 2 a 3 semanas mais recentes tendem a parecer mais baixas por atraso na notificação e na digitação, ",
                           "e não necessariamente por queda real de casos."),
                   tags$li("Ao filtrar por Região Administrativa, os números ficam pequenos e os limites oscilam mais. ",
                           "Interprete com cautela, principalmente na Fercal."),
                   tags$li("A linha de base depende dos anos disponíveis na pasta e da lista de anos epidêmicos definida pela equipe. ",
                           "Se essa lista mudar, os limites mudam."),
                   tags$li("O diagrama é um instrumento de apoio. A definição do estágio operacional segue os indicadores do ",
                           "Plano de Contingência e é decidida de forma colegiada pelo CTR-ARBO.")
                 ),
                 
                 tags$h5(tags$b("5. Referências")),
                 tags$ul(style="font-size:12px; color:#4B5563;",
                         tags$li("BRASIL. Ministério da Saúde. Secretaria de Vigilância em Saúde e Ambiente. Guia de Vigilância em Saúde. ",
                                 "6. ed. Brasília: Ministério da Saúde, 2023."),
                         tags$li("BRASIL. Ministério da Saúde. Diretrizes nacionais para prevenção e controle de epidemias de dengue. ",
                                 "Brasília: Ministério da Saúde, 2009."),
                         tags$li("BORTMAN, M. Elaboración de corredores o canales endémicos mediante planillas de cálculo. ",
                                 "Revista Panamericana de Salud Pública, v. 5, n. 1, p. 1-8, 1999."),
                         tags$li("TUKEY, J. W. Exploratory Data Analysis. Reading: Addison-Wesley, 1977."),
                         tags$li("DISTRITO FEDERAL. Secretaria de Estado de Saúde. Plano de Contingência para Respostas às Emergências ",
                                 "em Saúde Pública por Dengue, Chikungunya e Zika. Brasília: SES-DF, 2024."),
                         tags$li("REGIÃO DE SAÚDE NORTE (SES-DF). Plano de Contingência das Arboviroses – Dengue, Chikungunya e Zika – ",
                                 "Região de Saúde Norte 2026/2027 (proposta).")
                 )
             )
    )
  ))
}
# -------------------- MENU LATERAL COM ÍCONES --------------------
# Ícone de cada aba (nomes do Font Awesome). Aba nova sem ícone aqui recebe um círculo.
ICONES_ABAS <- c(
  "Visão Geral"                  = "gauge",
  "Perfil Epidemiológico"        = "users",
  "Desfechos"                    = "clipboard-check",
  "Pendências"                   = "tasks",
  "Território (UBS/GSAP)"        = "map-location-dot",
  "Incidência (Boxplot por mês)" = "chart-bar",
  "Sorotipo"                     = "virus",
  "Qualidade dos dados"          = "check-double",
  "Mapa"                         = "map",
  "Plano de Ação"                = "list-check",
  "Indicadores operacionais"     = "traffic-light",
  "Série histórica"              = "chart-line",
  "Diagrama de Controle"         = "chart-area"
)

# Transforma a lista 'abas' (tabPanel) em itens do menu lateral e no conteúdo de cada aba
nomes_abas <- vapply(abas, function(a) htmltools::tagGetAttribute(a, "title"), character(1))
ids_abas   <- paste0("aba_", seq_along(abas))
menu_abas  <- lapply(seq_along(abas), function(i) {
  ic <- ICONES_ABAS[nomes_abas[i]]
  menuItem(nomes_abas[i], tabName = ids_abas[i], icon = icon(if (is.na(ic)) "circle" else unname(ic)))
})
itens_abas <- lapply(seq_along(abas), function(i) {
  do.call(tabItem, c(list(tabName = ids_abas[i]), abas[[i]]$children))
})

# Visual  (menu azul-marinho, faixa de título, cards com borda dourada)
CSS_SDS_NORTE <- "
  :root {
    --azul-marinho: #0D1F3C; --azul-escuro: #0F2550; --azul-medio: #1A3A6B;
    --dourado: #C9A84C; --dourado-claro: #E2C06D;
    --texto: #111111; --texto-suave: #4B5563; --linha: #D8DEE8;
    --fundo: #F7F8FA; --card: #FFFFFF; --sombra: 0 8px 24px rgba(13,31,60,.08);
  }
  body, .content-wrapper, .right-side { background-color: var(--fundo) !important; }
  body, h1, h2, h3, h4, h5, .main-header .logo, .sidebar-menu { font-family: 'Inter', sans-serif !important; }
  body { color: var(--texto); padding-bottom: 64px; }

  /* topo e menu lateral */
  .skin-blue .main-header .logo,
  .skin-blue .main-header .logo:hover { background: var(--azul-marinho) !important; color: #fff; font-weight: 700; }
  .skin-blue .main-header .navbar { background: linear-gradient(135deg, var(--azul-marinho), var(--azul-escuro)) !important;
                                    border-bottom: 4px solid var(--dourado); }
  .skin-blue .main-sidebar, .skin-blue .left-side { background-color: var(--azul-marinho) !important; }
  .skin-blue .sidebar-menu > li > a { color: #E8EDF5 !important; }
  .skin-blue .main-sidebar label { color: #E8EDF5; font-size: 12px; }
  .skin-blue .sidebar-menu > li.active > a,
  .skin-blue .sidebar-menu > li:hover > a { background: var(--azul-medio) !important; border-left: 4px solid var(--dourado) !important; color: #fff !important; }

  /* botões do boletim no menu lateral */
  .main-sidebar .btn { width: 100%; }
  .main-sidebar .btn-primary { background: var(--dourado) !important; border-color: var(--dourado) !important; color: var(--azul-marinho) !important; font-weight: 600; }

  /* faixa de título */
  .titulo-header { background: linear-gradient(135deg, var(--azul-marinho), var(--azul-escuro)); color: #fff;
                   padding: 20px; text-align: center; border-bottom: 4px solid var(--dourado);
                   border-radius: 0 0 14px 14px; box-shadow: var(--sombra); margin: -15px -15px 18px -15px; }
  .titulo-header h2 { margin: 0 0 6px 0; font-weight: 700; font-size: 26px; color: #fff !important; }
  .titulo-header h5 { margin: 0; font-size: 15px; color: #E8EDF5; }

  /* cards do painel de dengue */
  .card { background: var(--card); border: 1px solid #E7EBF1; border-top: 4px solid var(--dourado);
          border-radius: 14px; padding: 14px; box-shadow: var(--sombra); margin-bottom: 12px; }
  .well { background: #fff; border: 1px solid #E7EBF1; border-radius: 14px; box-shadow: var(--sombra); }

  .btn-primary { background-color: var(--azul-marinho) !important; border-color: var(--azul-marinho) !important; }

  /* rodapé com logos */
  .footer-sds { position: fixed; bottom: 0; left: 0; width: 100%; background: #fff; color: var(--texto-suave);
                padding: 6px 24px; z-index: 1100; font-size: 12px; border-top: 1px solid #E7EBF1;
                display: flex; align-items: center; justify-content: space-between; }
    .footer-sds .logos-rodape { display: flex; align-items: center; gap: 18px; }

  /* tabela de pendências: letra menor e barra de rolagem mais grossa */
  #tabela_pendentes table.dataTable { font-size: 12px; }
  #tabela_pendentes .dataTables_scrollBody::-webkit-scrollbar { height: 14px; width: 12px; }
  #tabela_pendentes .dataTables_scrollBody::-webkit-scrollbar-thumb { background: #C9A84C; border-radius: 8px; }
  #tabela_pendentes .dataTables_scrollBody::-webkit-scrollbar-track { background: #E7EBF1; }
"
ui <- dashboardPage(
  skin = "blue",
  title = "Painel de Dengue — SDS Norte",
  dashboardHeader(title = "Dengue | SDS Norte", titleWidth = 260),
  dashboardSidebar(
    width = 260,
    do.call(sidebarMenu, c(list(id = "tabs"), menu_abas)),
    tags$hr(style = "border-color:#1A3A6B; margin:10px 12px;"),
    tags$div(style = "padding:0 12px; color:#E8EDF5; font-size:12px; font-weight:600;", "FILTROS"),
    selectInput("ano", "Ano da notificação:",
                choices = c("Todos", sort(unique(dados$ANO_NOTIFICACAO))), selected = "Todos"),
    selectInput("ra", "Região Administrativa:",
                choices = c("Todas", sort(unique(dados$NOME_BAIRRO))), selected = "Todas"),
    selectInput("gsap", "GSAP de referência:",
                choices = c("Todas", sort(unique(dados$GSAP_REF))), selected = "Todas"),
    selectInput("ubs", "UBS de referência:",
                choices = c("Todas", sort(unique(dados$UBS_REF))), selected = "Todas"),
    tags$hr(style = "border-color:#1A3A6B; margin:10px 12px;"),
    tags$div(style = "padding:0 12px; color:#E8EDF5; font-size:12px; font-weight:600;", "BOLETIM EPIDEMIOLÓGICO"),
    tags$div(style = "padding:8px 15px 70px 15px;",
             downloadButton("baixar_boletim_pdf", "PDF", class = "btn-primary btn-sm",
                            style = "margin-bottom:6px;"),
             downloadButton("baixar_boletim_html", "HTML", class = "btn-default btn-sm"))
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700&display=swap"),
      tags$style(HTML(CSS_SDS_NORTE))
    ),
    tags$div(
      class = "titulo-header",
      h2("Painel de Monitoramento de Dengue"),
      h5("Região de Saúde Norte | NVEPI — DIRAPS | Base de dados: SINAN")
    ),
    do.call(tabItems, itens_abas),
    tags$footer(class = "footer-sds",
                tags$span("Elaborado por Kamilla Araújo Leite - Sanitarista"),
                tags$div(class = "logos-rodape",
                         tags$img(src = "logo_nvepi.png", height = "40px"),
                         tags$img(src = "logo_sala_situacao.png", height = "40px"),
                         tags$img(src = "logo_residencia.png", height = "30px")))
  )
)

# ------------------------ SERVER --------------------------------
server <- function(input, output, session) {

  # Relê o arquivo de edições a cada 5 segundos (mostra o que outras pessoas salvaram)
  edicoes <- reactiveFileReader(5000, session, ARQ_EDICOES, ler_edicoes)
  dados_rv <- reactiveValues(data = aplicar_edicoes(dados, NULL))
  observe({
    dados_rv$data <- aplicar_edicoes(dados, edicoes())
  })

  output$info_arquivos <- renderText({
    ult <- max(dados$DATA_ARQUIVO, na.rm = TRUE)
    paste0("Fonte: SINAN  |  Download mais recente: ", format(ult, "%d/%m/%Y %H:%M"))
  })

  dados_filtrados <- reactive({
    df <- dados_rv$data

    if (!is.null(input$ano) && input$ano != "Todos") {
      df <- df %>% filter(ANO_NOTIFICACAO == as.numeric(input$ano))
    }

    if (!is.null(input$ra) && input$ra != "Todas") {
      df <- df %>% filter(NOME_BAIRRO == input$ra)
    }

    if (!is.null(input$gsap) && input$gsap != "Todas") {
      df <- df %>% filter(GSAP_REF == input$gsap)
    }

    if (!is.null(input$ubs) && input$ubs != "Todas") {
      df <- df %>% filter(UBS_REF == input$ubs)
    }

    df
  })

  # Lista de UBS acompanha a RA e a GSAP escolhidas
  observeEvent(list(input$ra, input$gsap), {
    df <- dados
    if (!is.null(input$ra) && input$ra != "Todas") df <- df %>% filter(NOME_BAIRRO == input$ra)
    if (!is.null(input$gsap) && input$gsap != "Todas") df <- df %>% filter(GSAP_REF == input$gsap)
    opcoes <- c("Todas", sort(unique(df$UBS_REF)))
    atual <- isolate(input$ubs)
    updateSelectInput(session, "ubs", choices = opcoes,
                      selected = if (!is.null(atual) && atual %in% opcoes) atual else "Todas")
  }, ignoreInit = TRUE)

  # ================= TERRITÓRIO =================
  output$grafico_gsap <- renderPlot({
    df <- dados_filtrados() %>% count(GSAP_REF, name = "n")
    validate(need(nrow(df) > 0, "Sem dados para o filtro selecionado."))

    ggplot(df, aes(x = reorder(GSAP_REF, n), y = n,
                   fill = GSAP_REF == "Não localizada")) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = n), hjust = -0.2, size = 4, color = "#111111") +
      scale_fill_manual(values = c("FALSE" = "#0F2550", "TRUE" = "#95A5A6")) +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
      coord_flip() +
      labs(x = "", y = "Notificações") +
      tema_painel()
  })

  output$grafico_vinculo <- renderPlot({
    df <- dados_filtrados() %>%
      count(VINCULO_UBS, name = "n") %>%
      mutate(pct = 100 * n / sum(n),
             lbl = paste0(n, " (", sprintf("%.1f", pct), "%)"))
    validate(need(nrow(df) > 0, "Sem dados para o filtro selecionado."))

    ggplot(df, aes(x = reorder(VINCULO_UBS, n), y = n, fill = VINCULO_UBS)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = lbl), hjust = -0.1, size = 4, color = "#111111") +
      scale_fill_manual(values = c(
        "Endereço (tabela de território)" = "#0F2550",
        "Coordenada (UBS mais próxima)" = "#4A90D9",
        "UBS notificadora" = "#C9A84C",
        "Não localizada" = "#95A5A6"
      )) +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.25))) +
      coord_flip() +
      labs(x = "", y = "Notificações") +
      tema_painel()
  })

  output$tabela_ubs <- renderDT({
    tbl <- dados_filtrados() %>%
      group_by(`GSAP` = GSAP_REF, `UBS de referência` = UBS_REF, RA = NOME_BAIRRO) %>%
      summarise(
        `Notificações` = n(),
        `Pendentes` = sum(PENDENTE == "Pendente", na.rm = TRUE),
        `Ligadas pelo endereço` = sum(VINCULO_UBS == "Endereço (tabela de território)"),
        `Ligadas pela coordenada` = sum(VINCULO_UBS == "Coordenada (UBS mais próxima)"),
        .groups = "drop"
      ) %>%
      arrange(GSAP, desc(`Notificações`))

    datatable(tbl, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 15, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json")))
  }, server = FALSE)

  output$tabela_sem_ubs <- renderDT({
    tbl <- dados_filtrados() %>%
      filter(UBS_REF == "Não localizada") %>%
      mutate(Bairro = normaliza_txt(NM_BAIRRO),
             Logradouro = normaliza_txt(if ("NM_LOGRADO" %in% names(.)) NM_LOGRADO else NA)) %>%
      count(RA = NOME_BAIRRO, Bairro, Logradouro, name = "Notificações") %>%
      arrange(desc(`Notificações`))

    datatable(tbl, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 15, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json")))
  }, server = FALSE)

  output$tabela_cnes_faltando <- renderDT({
    cnes_ok <- if (is.null(ubs_cnes)) character() else ubs_cnes$CNES
    tbl <- dados_filtrados() %>%
      mutate(CNES = str_pad(gsub("\\D", "", txt(ID_UNIDADE)), 7, pad = "0")) %>%
      filter(CNES != "0000000", !CNES %in% cnes_ok) %>%
      count(CNES, name = "Notificações") %>%
      left_join(nomes_cnes, by = "CNES") %>%
      transmute(`CNES notificador` = CNES,
                `Unidade` = coalesce(NOME_UNIDADE, "(não encontrada no cnes_df.csv)"),
                `Notificações`) %>%
      arrange(desc(`Notificações`))

    datatable(tbl, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 15,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json")))
  }, server = FALSE)

  dados_filtrados_base <- reactive({
    dados_filtrados() %>%
      dplyr::mutate(
        CS_RACA = trimws(as.character(CS_RACA)),
        CS_SEXO = toupper(trimws(as.character(CS_SEXO))),
        CS_RACA_DESC = case_when(
          CS_RACA == "1" ~ "Branca",
          CS_RACA == "2" ~ "Preta",
          CS_RACA == "3" ~ "Amarela",
          CS_RACA == "4" ~ "Parda",
          CS_RACA == "5" ~ "Indígena",
          TRUE ~ "Ignorado"
        ),
        CS_SEXO = case_when(
          CS_SEXO %in% c("M", "1") ~ "Masculino",
          CS_SEXO %in% c("F", "2") ~ "Feminino",
          TRUE ~ "Ignorado"
        )
      )
  })

  output$total_notificacoes <- renderText({ nrow(dados_filtrados()) })
  output$notificacoes_pendentes <- renderText({
    sum(dados_filtrados()$PENDENTE == "Pendente", na.rm = TRUE)
  })
  
  conta <- function(cond) format(sum(cond, na.rm = TRUE), big.mark = ".")
  
  output$card_provaveis <- renderText({
    conta(!dados_filtrados()$CLASSI_FIN %in% c(5, "5"))
  })
  output$card_confirmados <- renderText({
    conta(dados_filtrados()$CLASSI_FIN %in% c(10, 11, 12, "10", "11", "12"))
  })
  output$card_graves <- renderText({
    conta(dados_filtrados()$CLASSI_FIN %in% c(11, 12, "11", "12"))
  })
  output$card_obitos <- renderText({
    conta(dados_filtrados()$EVOLUCAO %in% c(2, "2"))
  })
  output$card_obitos_inv <- renderText({
    paste0("pelo agravo  |  ", conta(dados_filtrados()$EVOLUCAO %in% c(4, "4")), " em investigação")
  })
  
  oportunidade <- reactive({
    dados_filtrados() %>%
      mutate(
        dt_not = lubridate::as_date(DT_NOTIFIC),
        dt_enc = lubridate::as_date(DT_ENCERRA),
        dias_enc = as.numeric(dt_enc - dt_not)
      ) %>%
      filter(!is.na(dt_not), dt_not <= Sys.Date() - 60) %>%
      mutate(oportuno = !is.na(dias_enc) & dias_enc <= 60)
  })
  
  output$card_oportuno <- renderText({
    d <- oportunidade()
    if (!nrow(d)) return("Sem notificações com mais de 60 dias")
    paste0(sprintf("%.1f", 100 * mean(d$oportuno)), "%  (",
           format(sum(d$oportuno), big.mark = "."), " de ", format(nrow(d), big.mark = "."), ")")
  })
  
  output$tabela_oportuno <- renderDT({
    tbl <- oportunidade() %>%
      group_by(GSAP = GSAP_REF, `UBS de referência` = UBS_REF) %>%
      summarise(
        `Notificações (+60 dias)` = n(),
        `Encerradas em até 60 dias` = sum(oportuno),
        `% oportuno` = round(100 * mean(oportuno), 1),
        .groups = "drop"
      ) %>%
      arrange(`% oportuno`)
    
    datatable(tbl, rownames = FALSE,
              options = list(pageLength = 8, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"))) %>%
      formatStyle("% oportuno", color = styleInterval(80, c("#BF0413", "#1B7F3B")), fontWeight = "bold")
  }, server = FALSE)
  tema_painel <- function(legenda = "none") {
    theme_minimal(base_family = "Inter", base_size = 13) +
      theme(
        panel.grid.major = element_line(color = "#E6EBF2", linewidth = 0.5),
        panel.grid.minor = element_blank(),
        axis.line = element_line(color = "#D0D5DD", linewidth = 0.8),
        axis.text = element_text(color = "#4B5563"),
        axis.title = element_text(color = "#4B5563"),
        plot.title = element_text(color = "#111111", face = "bold"),
        legend.position = legenda,
        axis.title.x = element_text(margin = margin(t = 6)),
        axis.title.y = element_text(margin = margin(r = 6))
      )
  }

  output$grafico_raca <- renderPlot({
    df <- dados_filtrados_base() %>%
      count(CS_RACA_DESC) %>%
      mutate(CS_RACA_DESC = factor(CS_RACA_DESC, levels = c(
        "Branca", "Preta", "Amarela", "Parda", "Indígena", "Ignorado"
      )))

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = CS_RACA_DESC, y = n, fill = CS_RACA_DESC)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = n), vjust = -0.3, size = 4.2, color = "#111111") +
      scale_fill_manual(values = c(
        "Branca" = "#4A90D9", "Preta" = "#0F2550", "Amarela" = "#C9A84C",
        "Parda" = "#4CAF82", "Indígena" = "#7D5BA6", "Ignorado" = "#95A5A6"
      )) +
      labs(title = "Raça/cor", x = "", y = "Número de notificações") +
      tema_painel() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$grafico_sexo <- renderPlot({
    df <- dados_filtrados_base() %>%
      count(CS_SEXO) %>%
      mutate(
        pct = round(n / sum(n) * 100, 1),
        CS_SEXO = factor(CS_SEXO, levels = c("Masculino", "Feminino", "Ignorado"))
      )

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = CS_SEXO, y = n, fill = CS_SEXO)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = paste0(n, " (", pct, "%)")),
                vjust = -0.5, size = 4.2, color = "#111111") +
      scale_fill_manual(values = c(
        "Masculino" = "#0F2550", "Feminino" = "#C9A84C", "Ignorado" = "#95A5A6"
      )) +
      labs(title = "Distribuição por sexo", x = "", y = "Número de notificações") +
      tema_painel()
  })

  output$grafico_faixa_etaria <- renderPlot({
    df <- dados_filtrados_base() %>%
      filter(!is.na(IDADE_ANOS)) %>%
      mutate(
        faixa = cut(
          IDADE_ANOS,
          breaks = c(-1, 9, 19, 39, 59, Inf),
          labels = c("0–9", "10–19", "20–39", "40–59", "60+")
        )
      ) %>%
      count(faixa)

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = faixa, y = n)) +
      geom_col(fill = "#003566") +
      geom_text(aes(label = n), vjust = -0.3, size = 4.2, color = "#111111") +
      labs(title = "Faixa etária (anos)", x = "", y = "Número de notificações") +
      tema_painel()
  })
  
  output$grafico_graves_idade <- renderPlot({
    df <- dados_filtrados_base() %>%
      filter(!is.na(IDADE_ANOS), !CLASSI_FIN %in% c(5, "5")) %>%
      mutate(
        faixa = cut(IDADE_ANOS, breaks = c(-1, 0, 4, 9, 19, 39, 59, 79, Inf),
                    labels = c("< 1", "1–4", "5–9", "10–19", "20–39", "40–59", "60–79", "80+")),
        grave = CLASSI_FIN %in% c(11, 12, "11", "12")
      ) %>%
      group_by(faixa) %>%
      summarise(provaveis = n(), graves = sum(grave), .groups = "drop") %>%
      mutate(pct = 100 * graves / provaveis)
    
    validate(need(sum(df$provaveis) > 0, "Sem casos prováveis para o filtro selecionado."))
    
    ggplot(df, aes(x = faixa, y = pct)) +
      geom_col(fill = "#BF0413") +
      geom_text(aes(label = paste0(sprintf("%.1f", pct), "%\n(", graves, "/", provaveis, ")")),
                vjust = -0.2, size = 3.5, color = "#111111") +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.3))) +
      labs(title = "Sinais de alarme + grave por faixa etária",
           x = "", y = "% dos casos prováveis") +
      tema_painel()
  })
  
  output$grafico_gestantes <- renderPlot({
    df <- dados_filtrados_base() %>%
      filter(CS_GESTANT %in% c(1:4, as.character(1:4)), !CLASSI_FIN %in% c(5, "5")) %>%
      mutate(
        trimestre = case_when(
          CS_GESTANT %in% c(1, "1") ~ "1º trimestre",
          CS_GESTANT %in% c(2, "2") ~ "2º trimestre",
          CS_GESTANT %in% c(3, "3") ~ "3º trimestre",
          TRUE ~ "IG ignorada"
        ),
        trimestre = factor(trimestre, levels = c("1º trimestre", "2º trimestre", "3º trimestre", "IG ignorada")),
        gravidade = ifelse(CLASSI_FIN %in% c(11, 12, "11", "12"),
                           "Sinais de alarme / grave", "Demais casos prováveis")
      ) %>%
      count(trimestre, gravidade, name = "n")
    
    validate(need(nrow(df) > 0, "Nenhuma gestante entre os casos prováveis do filtro selecionado."))
    
    ggplot(df, aes(x = trimestre, y = n, fill = gravidade)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = n), position = position_stack(vjust = 0.5), color = "white", size = 4) +
      scale_fill_manual(values = c("Demais casos prováveis" = "#0F2550",
                                   "Sinais de alarme / grave" = "#BF0413")) +
      labs(title = paste0("Gestantes entre os casos prováveis: ", sum(df$n)),
           x = "", y = "Casos", fill = "") +
      tema_painel("bottom")
  })
  MES_NOMES <- c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")

  incidencia_mensal_ra <- reactive({
    req(nrow(pop_norte) == 5)

    base_ano <- dados_filtrados() %>%
      mutate(
        NOME_BAIRRO = stringr::str_squish(as.character(NOME_BAIRRO)),
        data_not = lubridate::as_date(DT_NOTIFIC),
        ano = lubridate::year(data_not),
        mes = lubridate::month(data_not)
      ) %>%
      filter(!is.na(data_not),
             ano == ANO_INCIDENCIA,
             NOME_BAIRRO %in% pop_norte$NOME_BAIRRO,
             !CLASSI_FIN %in% c(5, "5"))

    grelha <- tidyr::expand_grid(NOME_BAIRRO = pop_norte$NOME_BAIRRO, mes = 1:12)

    base_ano %>%
      count(NOME_BAIRRO, mes, name = "casos") %>%
      right_join(grelha, by = c("NOME_BAIRRO", "mes")) %>%
      mutate(casos = tidyr::replace_na(casos, 0L)) %>%
      left_join(pop_norte, by = "NOME_BAIRRO") %>%
      mutate(
        inc_100k = (casos / pop_2025) * 1e5,
        mes_lab = factor(MES_NOMES[mes], levels = MES_NOMES)
      )
  })

  output$boxplot_incidencia_mes <- renderPlot({
    df <- incidencia_mensal_ra()

    validate(
      need(sum(df$casos) > 0,
           paste0("Sem notificações de ", ANO_INCIDENCIA, " na base baixada (confira o período exportado do SINAN).")),
      need(any(!is.na(df$inc_100k)), "Incidência toda NA (verifique pop_2025).")
    )

    ggplot(df, aes(x = mes_lab, y = inc_100k)) +
      geom_boxplot(outlier.alpha = 0.15, width = 0.6, fill = "#FFFFFF", color = "#111111") +
      geom_jitter(aes(color = NOME_BAIRRO), width = 0.15, height = 0, alpha = 0.85, size = 2.1) +
           scale_color_manual(values = c(
        "Arapoanga" = "#4A90D9", "Fercal" = "#C9A84C", "Planaltina" = "#4CAF82",
        "Sobradinho" = "#E05C5C", "Sobradinho II" = "#9B7FD4"
      )) +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.08))) +
      labs(x = paste0("Mês (", ANO_INCIDENCIA, ")"), y = "Incidência por 100.000 hab.",
           title = paste0("Boxplot mensal da incidência de dengue — Região Norte (", ANO_INCIDENCIA, ")")) +
      tema_painel("bottom") +
      theme(legend.text = element_text(color = "#111111"), legend.title = element_blank())
  })
  
  output$inc_acumulada_ra <- renderPlot({
    df <- incidencia_mensal_ra() %>%
      group_by(NOME_BAIRRO, pop_2025) %>%
      summarise(casos = sum(casos), .groups = "drop") %>%
      mutate(
        inc = casos / pop_2025 * 1e5,
        nivel = cut(inc, breaks = c(-Inf, 100, 300, Inf), right = FALSE,
                    labels = c("Baixa (< 100)", "Média (100 a 299)", "Alta (≥ 300)"))
      )
    
    validate(need(sum(df$casos) > 0, "Sem casos prováveis no ano selecionado."))
    
    ggplot(df, aes(x = reorder(NOME_BAIRRO, inc), y = inc, fill = nivel)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = paste0(sprintf("%.1f", inc), "  (", casos, " casos)")),
                hjust = -0.1, size = 4, color = "#111111") +
      geom_hline(yintercept = c(100, 300), linetype = 2, color = "#4B5563") +
      scale_fill_manual(values = c("Baixa (< 100)" = "#4CAF82",
                                   "Média (100 a 299)" = "#C9A84C",
                                   "Alta (≥ 300)" = "#BF0413"), drop = FALSE) +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.35))) +
      coord_flip() +
      labs(x = "", y = "Casos prováveis por 100.000 hab.", fill = "Incidência") +
      tema_painel("bottom")
  })
  SE_LABELS <- paste0("SE ", 1:53)

  base_se <- reactive({
    dados_filtrados() %>%
      mutate(
        data_not = dplyr::coalesce(lubridate::as_date(DT_SIN_PRI), lubridate::as_date(DT_NOTIFIC)),
        se = lubridate::epiweek(data_not),
        se_lab = factor(SE_LABELS[pmax(1, pmin(se, 53))], levels = SE_LABELS),
        SOROTIPO_DESC = case_when(
          SOROTIPO %in% c(1, "1") ~ "DENV-1",
          SOROTIPO %in% c(2, "2") ~ "DENV-2",
          SOROTIPO %in% c(3, "3") ~ "DENV-3",
          SOROTIPO %in% c(4, "4") ~ "DENV-4",
          TRUE ~ "Negativo"
        ),
        CLASSI_DESC = case_when(
          CLASSI_FIN %in% c(5, "5") ~ "Descartado",
          CLASSI_FIN %in% c(10, "10") ~ "Dengue",
          CLASSI_FIN %in% c(11, "11") ~ "Dengue c/ alarme",
          CLASSI_FIN %in% c(12, "12") ~ "Dengue grave",
          CLASSI_FIN %in% c(13, "13") ~ "Chikungunya",
          TRUE ~ "Prováveis"
        ),
        HOSP_DESC = case_when(
          HOSPITALIZ %in% c(1, "1") ~ "Sim",
          HOSPITALIZ %in% c(2, "2") ~ "Não",
          TRUE ~ "Ignorado"
        ),
        EVOLU_DESC = case_when(
          EVOLUCAO %in% c(1, "1") ~ "Cura",
          EVOLUCAO %in% c(2, "2") ~ "Óbito pelo agravo",
          EVOLUCAO %in% c(3, "3") ~ "Óbito por outras causas",
          EVOLUCAO %in% c(4, "4") ~ "Óbito em investigação",
          TRUE ~ "Ignorado"
        )
      ) %>%
      filter(!is.na(data_not), !is.na(se_lab))
  })

  output$grafico_sorotipo_se <- renderPlot({
    df <- base_se() %>%
      count(se_lab, SOROTIPO_DESC, name = "n") %>%
      mutate(SOROTIPO_DESC = factor(SOROTIPO_DESC, levels = c(
        "DENV-1", "DENV-2", "DENV-3", "DENV-4", "Negativo"
      )))

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = se_lab, y = n, fill = SOROTIPO_DESC)) +
      geom_col(position = "stack", width = 0.9) +
      scale_fill_manual(values = c(
        "DENV-1" = "#4A90D9", "DENV-2" = "#0F2550", "DENV-3" = "#C9A84C",
        "DENV-4" = "#4CAF82", "Negativo" = "#95A5A6"
      )) +
      labs(x = "Semana Epidemiológica", y = "Notificações", fill = "Sorotipo") +
      tema_painel("bottom") +
      theme(legend.text = element_text(color = "#4B5563"),
            legend.title = element_text(color = "#111111")) +
      guides(fill = guide_legend(nrow = 1))
  })

  output$grafico_classi_se <- renderPlot({
    df <- base_se() %>%
      count(se_lab, CLASSI_DESC, name = "n") %>%
      mutate(CLASSI_DESC = factor(CLASSI_DESC, levels = c(
        "Descartado", "Dengue", "Dengue c/ alarme", "Dengue grave", "Chikungunya", "Prováveis"
      )))

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = se_lab, y = n, fill = CLASSI_DESC)) +
      geom_col(position = "stack", width = 0.9) +
      scale_fill_manual(values = c(
        "Descartado" = "#95A5A6", "Dengue" = "#0F2550", "Dengue c/ alarme" = "#BF0413",
        "Dengue grave" = "#73030D", "Chikungunya" = "#4CAF82", "Prováveis" = "#C9A84C"
      )) +
      labs(x = "Semana Epidemiológica", y = "Notificações", fill = "Classificação") +
      tema_painel("bottom") +
      theme(legend.text = element_text(color = "#4B5563"),
            legend.title = element_text(color = "#111111")) +
      guides(fill = guide_legend(nrow = 2))
  })

  output$grafico_evolucao <- renderPlot({
    df <- base_se() %>%
      count(EVOLU_DESC, name = "n") %>%
      mutate(
        pct = 100 * n / sum(n),
        lbl = paste0(n, " (", sprintf("%.1f", pct), "%)")
      )

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = reorder(EVOLU_DESC, -n), y = pct, fill = EVOLU_DESC)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = lbl), vjust = -0.4, size = 3.8, color = "#111111") +
      scale_fill_manual(values = c(
        "Cura" = "#0F2550", "Óbito pelo agravo" = "#4A90D9",
        "Óbito por outras causas" = "#C9A84C", "Óbito em investigação" = "#4CAF82",
        "Ignorado" = "#95A5A6"
      )) +
      labs(x = "", y = "% do total selecionado") +
      tema_painel()
  })

  output$grafico_hosp <- renderPlot({
    df <- base_se() %>%
      count(HOSP_DESC, name = "n") %>%
      mutate(
        pct = 100 * n / sum(n),
        lbl = paste0(n, " (", sprintf("%.1f", pct), "%)")
      )

    validate(need(nrow(df) > 0, "Sem dados para o período/RA selecionados."))

    ggplot(df, aes(x = reorder(HOSP_DESC, -n), y = pct, fill = HOSP_DESC)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = lbl), vjust = -0.4, size = 3.8, color = "#111111") +
      scale_fill_manual(values = c("Sim" = "#0F2550", "Não" = "#C9A84C", "Ignorado" = "#95A5A6")) +
      labs(x = "", y = "% do total selecionado") +
      tema_painel()
  })
  output$grafico_criterio <- renderPlot({
    df <- dados_filtrados() %>%
      filter(CLASSI_FIN %in% c(10, 11, 12, "10", "11", "12")) %>%
      mutate(CRITERIO_DESC = case_when(
        CRITERIO %in% c(1, "1") ~ "Laboratorial",
        CRITERIO %in% c(2, "2") ~ "Clínico-epidemiológico",
        TRUE ~ "Em investigação / ignorado"
      )) %>%
      count(CRITERIO_DESC, name = "n") %>%
      mutate(pct = 100 * n / sum(n),
             lbl = paste0(n, " (", sprintf("%.1f", pct), "%)"))
    
    validate(need(nrow(df) > 0, "Sem casos confirmados para o filtro selecionado."))
    
    ggplot(df, aes(x = reorder(CRITERIO_DESC, -n), y = pct, fill = CRITERIO_DESC)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = lbl), vjust = -0.4, size = 3.8, color = "#111111") +
      scale_fill_manual(values = c("Laboratorial" = "#0F2550",
                                   "Clínico-epidemiológico" = "#C9A84C",
                                   "Em investigação / ignorado" = "#95A5A6")) +
      scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
      labs(x = "", y = "% dos casos confirmados") +
      tema_painel()
  })
  
  output$grafico_testagem <- renderPlot({
    d <- dados_filtrados()
    exames <- c("NS1" = "RESUL_NS1", "Sorologia IgM" = "RESUL_SORO", "RT-PCR" = "RESUL_PCR_")
    exames <- exames[exames %in% names(d)]
    validate(need(length(exames) > 0, "Campos de resultado de exame não encontrados na base."))
    
    df <- dplyr::bind_rows(lapply(names(exames), function(nm) {
      v <- as.character(d[[exames[[nm]]]])
      tibble::tibble(exame = nm, resultado = dplyr::case_when(
        v == "1" ~ "Positivo",
        v == "2" ~ "Negativo",
        v == "3" ~ "Inconclusivo",
        TRUE ~ "Não realizado / em branco"
      ))
    })) %>%
      count(exame, resultado, name = "n") %>%
      group_by(exame) %>%
      mutate(pct = 100 * n / sum(n)) %>%
      ungroup() %>%
      mutate(resultado = factor(resultado, levels = c("Positivo", "Negativo", "Inconclusivo",
                                                      "Não realizado / em branco")))
    
    validate(need(nrow(df) > 0, "Sem dados para o filtro selecionado."))
    
    ggplot(df, aes(x = exame, y = pct, fill = resultado)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = ifelse(pct >= 4, sprintf("%.0f%%", pct), "")),
                position = position_stack(vjust = 0.5), size = 3.6, color = "white") +
      scale_fill_manual(values = c("Positivo" = "#BF0413", "Negativo" = "#0F2550",
                                   "Inconclusivo" = "#C9A84C", "Não realizado / em branco" = "#95A5A6")) +
      labs(x = "", y = "% das notificações", fill = "") +
      tema_painel("bottom")
  })
  
  # ================= QUALIDADE DOS DADOS =================
  preenchido <- function(x, ignorado = character()) {
    v <- trimws(as.character(x))
    !is.na(v) & v != "" & !v %in% ignorado
  }
  
  completude <- reactive({
    d <- dados_filtrados()
    col <- function(nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
    tibble::tibble(
      GSAP = d$GSAP_REF,
      UBS  = d$UBS_REF,
      `Data de sintomas` = preenchido(col("DT_SIN_PRI")),
      `Raça/cor`         = preenchido(col("CS_RACA"), "9"),
      `Escolaridade`     = preenchido(col("CS_ESCOL_N"), "9"),
      `Bairro`           = preenchido(col("NM_BAIRRO")),
      `Logradouro`       = preenchido(col("NM_LOGRADO")),
      `Hospitalização`   = preenchido(col("HOSPITALIZ"), "9"),
      `Evolução`         = preenchido(col("EVOLUCAO"), "9")
    )
  })
  
  classe_comp <- function(p) {
    cut(p, c(-Inf, 50, 75, 90, Inf), right = FALSE,
        labels = c("Ruim (< 50%)", "Regular (50–74%)", "Bom (75–89%)", "Excelente (≥ 90%)"))
  }
  
  output$grafico_completude <- renderPlot({
    d <- completude()
    validate(need(nrow(d) > 0, "Sem dados para o filtro selecionado."))
    
    df <- d %>%
      select(-GSAP, -UBS) %>%
      summarise(across(everything(), ~ 100 * mean(.x))) %>%
      tidyr::pivot_longer(everything(), names_to = "campo", values_to = "pct") %>%
      mutate(classe = classe_comp(pct))
    
    ggplot(df, aes(x = reorder(campo, pct), y = pct, fill = classe)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = sprintf("%.1f%%", pct)), hjust = -0.1, size = 4, color = "#111111") +
      scale_fill_manual(values = c("Ruim (< 50%)" = "#BF0413", "Regular (50–74%)" = "#E2A33B",
                                   "Bom (75–89%)" = "#4A90D9", "Excelente (≥ 90%)" = "#1B7F3B"),
                        drop = FALSE) +
      scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
      coord_flip() +
      labs(x = "", y = "% de fichas com o campo preenchido", fill = "") +
      tema_painel("bottom")
  })
  
  output$tabela_completude <- renderDT({
    tbl <- completude() %>%
      group_by(GSAP, `UBS de referência` = UBS) %>%
      summarise(`Notificações` = n(),
                across(`Data de sintomas`:`Evolução`, ~ round(100 * mean(.x), 1)),
                .groups = "drop") %>%
      arrange(GSAP, `UBS de referência`)
    
    campos <- setdiff(names(tbl), c("GSAP", "UBS de referência", "Notificações"))
    
    datatable(tbl, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 15, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"))) %>%
      formatStyle(campos, backgroundColor = styleInterval(c(50, 75, 90),
                                                          c("#F8D7DA", "#FCE8C3", "#DCEBFA", "#D4EDDA")))
  }, server = FALSE)
  
  output$tabela_exames_unidade <- renderDT({
    d <- dados_filtrados() %>%
      filter(lubridate::as_date(DT_NOTIFIC) <= Sys.Date() - 15)
    col   <- function(nm) if (nm %in% names(d)) as.character(d[[nm]]) else rep(NA_character_, nrow(d))
    feito <- function(v) !is.na(v) & v %in% c("1", "2", "3")
    
    tbl <- d %>%
      mutate(
        CNES = str_pad(gsub("\\D", "", txt(ID_UNIDADE)), 7, pad = "0"),
        com_exame = feito(col("RESUL_NS1")) | feito(col("RESUL_SORO")) | feito(col("RESUL_PCR_"))
      ) %>%
      left_join(nomes_cnes, by = "CNES") %>%
      group_by(`Unidade notificadora` = coalesce(NOME_UNIDADE, paste("CNES", CNES))) %>%
      summarise(
        `Notificações` = n(),
        `Com exame` = sum(com_exame),
        `% com exame` = round(100 * mean(com_exame), 1),
        .groups = "drop"
      ) %>%
      arrange(`% com exame`, desc(`Notificações`))
    
    datatable(tbl, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 15, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"))) %>%
      formatStyle("% com exame",
                  backgroundColor = styleInterval(c(25, 50), c("#F8D7DA", "#FCE8C3", "#D4EDDA")),
                  fontWeight = "bold")
  }, server = FALSE)
  # ================= MAPA =================
  OUTRAS_NOTIFICADORAS <- tibble::tribble(
    ~CNES,     ~UBS,                                     ~GSAP,                  ~lat,                ~long,
    "0010502", "HRS - Hospital Regional de Sobradinho",  "Hospital / urgência",  -15.648055210723541, -47.792539198151324,
    "0010529", "HRPL - Hospital Regional de Planaltina", "Hospital / urgência",  -15.625299638327306, -47.65276654578645,
    "7592477", "UPA Sobradinho",                         "Hospital / urgência",  -15.639326484090804, -47.81965336112821,
    "0969877", "UPA Planaltina",                         "Hospital / urgência",  -15.610401135675291, -47.69054598566942,
    "9414754", "Policlínica de Sobradinho",              "Policlínica",          -15.648515568277439, -47.7921413592794,
    "9505709", "Policlínica de Planaltina",              "Policlínica",          -15.624360337380718, -47.65089001695101
  )
  
  output$mapa_calor <- renderLeaflet({
    d <- dados_filtrados() %>% filter(!CLASSI_FIN %in% c(5, "5"))
    
    if (identical(input$tipo_mapa, "Unidade notificadora")) {
      cnes_ubs <- if (is.null(ubs_cnes)) tibble::tibble(CNES = character(), UBS = character()) else ubs_cnes
      locais <- dplyr::bind_rows(
        cnes_ubs %>% inner_join(ubs %>% select(UBS, GSAP, lat, long), by = "UBS"),
        OUTRAS_NOTIFICADORAS
      ) %>% distinct(CNES, .keep_all = TRUE)
      
      pontos <- d %>%
        mutate(CNES = str_pad(gsub("\\D", "", txt(ID_UNIDADE)), 7, pad = "0")) %>%
        count(CNES, name = "casos") %>%
        inner_join(locais, by = "CNES")
    } else {
      pontos <- d %>%
        filter(UBS_REF != "Não localizada") %>%
        count(UBS = UBS_REF, name = "casos") %>%
        inner_join(ubs %>% select(UBS, GSAP, lat, long), by = "UBS")
    }
    
    pontos <- pontos %>% filter(!is.na(lat), !is.na(long))
    fora <- nrow(d) - sum(pontos$casos)
    
    validate(need(nrow(pontos) > 0, "Sem casos com localização para o filtro selecionado."))
    
    leaflet(pontos) %>%
      addTiles() %>%
      addHeatmap(lng = ~long, lat = ~lat, intensity = ~casos,
                 max = max(pontos$casos), radius = 35, blur = 30) %>%
      addCircleMarkers(lng = ~long, lat = ~lat,
                       radius = ~ 4 + 18 * sqrt(casos / max(casos)),
                       color = "#0D1F3C", weight = 1,
                       fillColor = "#C9A84C", fillOpacity = 0.7,
                       label = ~ paste0(UBS, ": ", casos, " casos prováveis"),
                       popup = ~ paste0("<b>", UBS, "</b><br>", GSAP,
                                        "<br>Casos prováveis: ", casos)) %>%
      addControl(html = paste0("<small>Casos fora do mapa (sem localização): <b>", fora, "</b></small>"),
                 position = "bottomleft")
  })
  # ================= PLANO DE AÇÃO =================
  ler_plano_seguro <- function(arq) {
    tryCatch(ler_plano_acao(arq), error = function(e) {
      warning("Não consegui ler a planilha do plano de ação: ", conditionMessage(e))
      ler_plano_acao(NA_character_)
    })
  }
  
  plano_dados <- reactive({
    input$plano_atualizar        # clicar no botão força uma nova leitura
    invalidateLater(60000)       # e o painel também confere sozinho a cada 1 minuto
    ler_plano_seguro(achar_arquivo(ARQ_PLANO, PASTAS_APOIO))
  })
  
  observeEvent(input$plano_atualizar, {
    showNotification("Plano de ação atualizado a partir da planilha.", type = "message", duration = 3)
  })
  
  plano_status <- reactive({
    p <- plano_dados()
    calcular_status_plano(p$acoes, p$estagio)
  })
  
  observe({
    a <- plano_status()
    req(!is.null(a))
    eixos <- sort(unique(na.omit(as.character(a$eixo))))
    atual <- isolate(input$plano_eixo)
    updateSelectInput(session, "plano_eixo", choices = c("Todos", eixos),
                      selected = if (!is.null(atual) && atual %in% eixos) atual else "Todos")
  })
  
  plano_filtrado <- reactive({
    a <- plano_status()
    validate(need(!is.null(a) && nrow(a) > 0,
                  paste0("Planilha ", ARQ_PLANO, " não encontrada na pasta do painel.")))
    if (!is.null(input$plano_estagio) && input$plano_estagio != "Todos") a <- a %>% filter(estagio == input$plano_estagio)
    if (!is.null(input$plano_eixo)    && input$plano_eixo    != "Todos") a <- a %>% filter(eixo == input$plano_eixo)
    if (!is.null(input$plano_status)  && input$plano_status  != "Todos") a <- a %>% filter(STATUS_PAINEL == input$plano_status)
    a
  })
  
  output$plano_banner <- renderUI({
    p <- plano_dados()
    est <- if (is.na(p$estagio)) "não definido" else p$estagio
    cor <- switch(substr(est, 1, 1),
                  "1" = "#1B7F3B", "2" = "#E2A33B", "3" = "#D97706", "4" = "#BF0413", "5" = "#73030D", "#4B5563")
    data_txt <- if (!is.na(p$data_decisao)) paste0("  —  decidido em ", format(p$data_decisao, "%d/%m/%Y")) else ""
    div(style = paste0("background:", cor, "; color:white; border-radius:12px; padding:12px 18px; margin-bottom:12px;"),
        tags$b(paste0("Estágio operacional atual: ", est)), data_txt,
        if (!is.na(p$obs) && nzchar(p$obs)) tags$div(style = "font-size:12px; opacity:.9; margin-top:4px;", p$obs))
  })
  
  output$plano_n_ativas     <- renderText({ sum(plano_filtrado()$ativa) })
  output$plano_n_iniciar    <- renderText({ sum(plano_filtrado()$STATUS_PAINEL == "A iniciar") })
  output$plano_n_andamento  <- renderText({ sum(plano_filtrado()$STATUS_PAINEL %in% c("Em andamento", "Em execução contínua")) })
  output$plano_n_concluidas <- renderText({ sum(plano_filtrado()$STATUS_PAINEL == "Concluída") })
  output$plano_n_atrasadas  <- renderText({ sum(plano_filtrado()$STATUS_PAINEL == "Atrasada") })
  
  CORES_STATUS <- c("Atrasada" = "#BF0413", "A iniciar" = "#E2A33B", "Em andamento" = "#4A90D9",
                    "Em execução contínua" = "#0F2550", "Concluída" = "#1B7F3B",
                    "Cancelada" = "#95A5A6", "Aguardando ativação" = "#D0D5DD")
  
  output$plano_grafico_eixo <- renderPlot({
    df <- plano_filtrado() %>% count(eixo, STATUS_PAINEL, name = "n")
    validate(need(nrow(df) > 0, "Nenhuma ação para os filtros selecionados."))
    
    ggplot(df, aes(x = reorder(eixo, n, sum), y = n, fill = STATUS_PAINEL)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = n), position = position_stack(vjust = 0.5), color = "white", size = 3.8) +
      scale_fill_manual(values = CORES_STATUS, drop = FALSE) +
      coord_flip() +
      labs(x = "", y = "Número de ações", fill = "") +
      tema_painel("bottom")
  })
  
  output$plano_tabela <- renderDT({
    mes <- function(d) ifelse(is.na(d), "?", format(d, "%m/%Y"))
    txt0 <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
    
    a <- plano_filtrado() %>%
      arrange(STATUS_PAINEL, nivel, id) %>%
      transmute(
        `Nº` = id,
        `Estágio` = txt0(estagio),
        Eixo = txt0(eixo),
        Indicador = txt0(indicador_vinculado),
        `O quê` = txt0(o_que_acao),
        Como = txt0(como_detalhamento),
        Quem = txt0(quem_responsavel),
        Onde = txt0(onde_local),
        Quando = ifelse(!is.na(prazo_inicio) | !is.na(prazo_fim),
                        paste(mes(prazo_inicio), "a", mes(prazo_fim)),
                        ifelse(txt0(prazo_tipo) == "", "Sem prazo definido", txt0(prazo_tipo))),
        `Por quê` = txt0(por_que_justificativa),
        Status = as.character(STATUS_PAINEL),
        `Atualizado em` = txt0(format(data_atualizacao, "%d/%m/%Y")),
        `Observações` = txt0(observacoes)
      )
    
    datatable(a, rownames = FALSE, extensions = "Buttons", filter = "top",
              options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                             pageLength = 10, scrollX = TRUE, autoWidth = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"))) %>%
      formatStyle("Status",
                  backgroundColor = styleEqual(names(CORES_STATUS), unname(CORES_STATUS)),
                  color = styleEqual("Aguardando ativação", "#111111", default = "white"),
                  fontWeight = "bold")
  }, server = FALSE)
  # ================= INDICADORES AGR 27 e 30 =================
  META_AGR <- 80   # referência (%) — ajuste para a meta pactuada na AGR, se for diferente
  
  ind_agr_base <- reactive({
    d <- dados_filtrados()
    if (is.null(input$ano) || input$ano == "Todos") {
      d <- d %>% filter(ANO_NOTIFICACAO == max(ANO_NOTIFICACAO, na.rm = TRUE))
    }
    d %>%
      mutate(
        dt_not = lubridate::as_date(DT_NOTIFIC),
        dt_dig = lubridate::as_date(DT_DIGITA),
        dt_enc = lubridate::as_date(DT_ENCERRA),
        mes = lubridate::floor_date(dt_not, "month"),
        dig_7 = !is.na(dt_dig) & as.numeric(dt_dig - dt_not) <= 7,
        elegivel_60 = dt_not <= Sys.Date() - 60,
        enc_60 = !is.na(dt_enc) & as.numeric(dt_enc - dt_not) <= 60
      ) %>%
      filter(!is.na(dt_not))
  })
  
  card_ind <- function(titulo, num, den, texto) {
    v <- if (den == 0) NA else 100 * num / den
    cor <- if (is.na(v)) "#4B5563" else if (v >= META_AGR) "#1B7F3B" else "#BF0413"
    div(class = "card",
        h5(titulo, style = "text-align:center; color:#C9A84C;"),
        h3(if (is.na(v)) "—" else paste0(sprintf("%.1f", v), "%"),
           style = paste0("text-align:center; color:", cor, ";")),
        tags$p(paste0(format(num, big.mark = "."), " de ", format(den, big.mark = "."), " ", texto),
               style = "text-align:center; color:#4B5563; font-size:12px; margin:0;"))
  }
  
  output$ind_agr_periodo <- renderText({
    ano_ref <- if (is.null(input$ano) || input$ano == "Todos") max(dados$ANO_NOTIFICACAO, na.rm = TRUE) else input$ano
    paste0("Ano de referência: ", ano_ref,
           "  |  Respeita os filtros de RA, GSAP e UBS  |  Linha tracejada = referência de ", META_AGR, "%")
  })
  
  output$ind27_card <- renderUI({
    d <- ind_agr_base()
    card_ind("Indicador 27 — Digitação em até 7 dias", sum(d$dig_7), nrow(d), "notificações")
  })
  
  output$ind30_card <- renderUI({
    d <- ind_agr_base() %>% filter(elegivel_60)
    card_ind("Indicador 30 — Encerramento em até 60 dias", sum(d$enc_60), nrow(d), "notificações com +60 dias")
  })
  
  output$ind_agr_mensal <- renderPlot({
    d <- ind_agr_base()
    df <- dplyr::bind_rows(
      d %>% group_by(mes) %>%
        summarise(pct = 100 * mean(dig_7), .groups = "drop") %>%
        mutate(indicador = "27 - Digitadas em até 7 dias"),
      d %>% filter(elegivel_60) %>% group_by(mes) %>%
        summarise(pct = 100 * mean(enc_60), .groups = "drop") %>%
        mutate(indicador = "30 - Encerradas em até 60 dias")
    )
    validate(need(nrow(df) > 0, "Sem notificações para o período selecionado."))
    
    ggplot(df, aes(x = mes, y = pct, color = indicador)) +
      geom_hline(yintercept = META_AGR, linetype = 2, color = "#4B5563") +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2.4) +
      scale_color_manual(values = c("27 - Digitadas em até 7 dias" = "#0F2550",
                                    "30 - Encerradas em até 60 dias" = "#C9A84C")) +
      scale_x_date(date_labels = "%b", date_breaks = "1 month") +
      scale_y_continuous(limits = c(0, 100)) +
      labs(x = "Mês da notificação", y = "%", color = "") +
      tema_painel("bottom")
  })
  # ================= BOLETIM =================
  gerar_boletim_agora <- function(arquivo_html) {
    p <- tryCatch(plano_dados(), error = function(e) NULL)
    a <- tryCatch(plano_status(), error = function(e) NULL)
    ind <- tryCatch(ind_op(), error = function(e) NULL)   # planilha de atendimentos (InfoSaúde)
    gerar_boletim_html(dados = dados, historico = historico, pop_norte = pop_norte,
                       plano_acoes = a, plano_info = p, indicadores = ind,
                       arquivo_html = arquivo_html, pasta_logos = "www")
  }
  
  output$baixar_boletim_html <- downloadHandler(
    filename = function() paste0("boletim_dengue_", format(Sys.Date(), "%Y%m%d"), ".html"),
    content = function(file) {
      withProgress(message = "Gerando o boletim...", value = 0.5, {
        gerar_boletim_agora(file)
      })
    }
  )
  
  output$baixar_boletim_pdf <- downloadHandler(
    filename = function() paste0("boletim_dengue_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
    content = function(file) {
      withProgress(message = "Gerando o boletim em PDF (pode levar alguns segundos)...", value = 0.3, {
        html_tmp <- tempfile(fileext = ".html")
        gerar_boletim_agora(html_tmp)
        incProgress(0.4)
        tryCatch(html_para_pdf(html_tmp, file),
                 error = function(e) {
                   showNotification(paste("Não consegui gerar o PDF:", conditionMessage(e),
                                          "— use o botão HTML e imprima como PDF (Ctrl+P)."),
                                    type = "error", duration = 15)
                   stop(e)
                 })
      })
    }
  )
  # ================= DIAGRAMA DE CONTROLE =================
  # Este bloco só roda quando MOSTRAR_DIAGRAMA = TRUE (a aba precisa existir na tela).
  EPIDEMICOS <- c(2019, 2020, 2022, 2023, 2024)

  hist10 <- reactive({
    validate(need(!is.null(historico) && nrow(historico) > 0,
                  paste0("Nenhum arquivo .dbf encontrado em '", PASTA_HISTORICO, "'.")))

    # O ano corrente vem da base diária (mais atualizada); os anos anteriores vêm do histórico
    atual <- dados %>%
      mutate(data_not = dplyr::coalesce(lubridate::as_date(DT_SIN_PRI), lubridate::as_date(DT_NOTIFIC)),
             ano = lubridate::epiyear(data_not), se = lubridate::epiweek(data_not)) %>%
      filter(!is.na(data_not), ano == max(ano, na.rm = TRUE), !CLASSI_FIN %in% c(5, "5")) %>%
      select(ano, se, NOME_BAIRRO)
    df_all <- dplyr::bind_rows(historico %>% filter(!ano %in% unique(atual$ano)), atual)
    ano_max <- max(df_all$ano, na.rm = TRUE)
    df_all %>% filter(ano %in% (ano_max - 9):ano_max)
  })

  hist10_filtrado <- reactive({
    df <- hist10()
    if (!is.null(input$ra) && input$ra != "Todas") df <- df %>% filter(NOME_BAIRRO == input$ra)
    df
  })

  semanal_por_ano <- reactive({
    hist10_filtrado() %>% count(ano, se, name = "casos")
  })

  baseline_semana <- reactive({
    df <- semanal_por_ano()
    validate(need(nrow(df) > 0, "Sem dados na janela de 10 anos para a RA selecionada."))

    ano_max <- max(df$ano, na.rm = TRUE)
    anos_base <- setdiff(unique(df$ano), c(EPIDEMICOS, ano_max))

    validate(need(length(anos_base) >= 3,
                  paste0("Poucos anos não epidêmicos para baseline. Anos disponíveis: ",
                         paste(sort(unique(df$ano)), collapse = ", "))))

    df %>%
      filter(ano %in% anos_base) %>%
      tidyr::complete(se = 1:53, ano, fill = list(casos = 0L)) %>%
      group_by(se) %>%
      summarise(
        mediana = stats::median(casos, na.rm = TRUE),
        q1 = stats::quantile(casos, 0.25, na.rm = TRUE),
        q3 = stats::quantile(casos, 0.75, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        iqr = q3 - q1,
        lsc = mediana + 1.5 * iqr,
        lic = pmax(0, mediana - 1.5 * iqr)
      )
  })

  serie_ano_corrente <- reactive({
    df <- semanal_por_ano()
    ano_max <- max(df$ano, na.rm = TRUE)
    df %>%
      filter(ano == ano_max) %>%
      tidyr::complete(se = 1:53, fill = list(casos = 0L)) %>%
      arrange(se) %>%
      mutate(semana = se)
  })

  output$ctrl_chart <- renderPlot({
    base <- baseline_semana()
    ano <- serie_ano_corrente()

    validate(
      need(nrow(base) > 0, "Baseline vazio."),
      need(nrow(ano) > 0, "Sem série do ano corrente.")
    )

    base_med <- base %>% mutate(serie = "Mediana")
    base_lsc <- base %>% mutate(serie = "LSC (Mediana + 1,5×IQR)")
    base_lic <- base %>% mutate(serie = "LIC (Mediana − 1,5×IQR)")
    base_q13 <- base %>% mutate(faixa = "Q1–Q3")
    serie_atual <- ano %>% mutate(serie = "Ano atual")

    ggplot() +
      geom_ribbon(data = base_q13, aes(x = se, ymin = q1, ymax = q3, fill = faixa), alpha = 0.15) +
      geom_line(data = base_med, aes(x = se, y = mediana, color = serie, linetype = serie), linewidth = 1.0) +
      geom_line(data = base_lsc, aes(x = se, y = lsc, color = serie, linetype = serie), linewidth = 0.9) +
      geom_line(data = base_lic, aes(x = se, y = lic, color = serie, linetype = serie), linewidth = 0.9) +
      geom_line(data = serie_atual, aes(x = semana, y = casos, color = serie, linetype = serie), linewidth = 1.2) +
      geom_point(data = serie_atual, aes(x = semana, y = casos, color = serie), size = 1.8, alpha = 0.85, show.legend = FALSE) +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(1, 53)) +
      scale_fill_manual(name = NULL, values = c("Q1–Q3" = "#6baed6")) +
      scale_color_manual(name = NULL, values = c(
        "Mediana" = "#1f78b4",
        "LSC (Mediana + 1,5×IQR)" = "#33a02c",
        "LIC (Mediana − 1,5×IQR)" = "#6a3d9a",
        "Ano atual" = "#d62728"
      )) +
      scale_linetype_manual(name = NULL, values = c(
        "Mediana" = "solid",
        "LSC (Mediana + 1,5×IQR)" = "dashed",
        "LIC (Mediana − 1,5×IQR)" = "dashed",
        "Ano atual" = "solid"
      )) +
      labs(
        x = "Semana Epidemiológica (SE)", y = "Casos",
        title = "Diagrama de Controle — Série histórica (últimos 10 anos)",
        subtitle = "Baseline sem anos epidêmicos (2019, 2020, 2022, 2023, 2024). Linhas: Mediana, LSC, LIC; Faixa: Q1–Q3; Ano atual em vermelho."
      ) +
      tema_painel("bottom") +
      theme(plot.subtitle = element_text(color = "#4B5563"),
            legend.box = "vertical",
            legend.text = element_text(size = 11))
  })
  # ================= INDICADORES OPERACIONAIS =================
  ind_op <- reactive({
    invalidateLater(60000)   # relê a planilha sozinho a cada 1 minuto
    arq <- achar_planilha_indicadores()
    validate(need(!is.na(arq), paste0("Planilha '", PADRAO_INDICADORES,
                                      "...xlsx' não encontrada na pasta do painel (coloque em dados_historicos).")))
    df <- tryCatch(ler_indicadores(arq), error = function(e) {
      warning("Não consegui ler a planilha de indicadores: ", conditionMessage(e)); NULL
    })
    validate(need(!is.null(df) && nrow(df) > 0,
                  "Não consegui ler a aba BANCO_CONSOLIDADO da planilha de indicadores."))
    calcular_estagios(df)
  })
  
  # Última semana com dados de atendimento
  ind_ultima <- reactive({
    ind_op() %>% slice_tail(n = 1)
  })
  
  observe({
    anos <- sort(unique(ind_op()$ano), decreasing = TRUE)
    atual <- isolate(input$ind_ano)
    updateSelectInput(session, "ind_ano", choices = anos,
                      selected = if (!is.null(atual) && atual %in% anos) atual else anos[1])
  })
  
  ind_ano_sel <- reactive({
    req(input$ind_ano)
    ind_op() %>% filter(ano == as.integer(input$ind_ano))
  })
  
  fmt_num <- function(v, dig = 1) formatC(v, format = "f", digits = dig, big.mark = ".", decimal.mark = ",")
  fmt_pct <- function(v, dig = 1) ifelse(is.na(v), "—", paste0(fmt_num(v, dig), "%"))
  
  output$ind_banner <- renderUI({
    u <- ind_ultima()
    est <- if (is.na(u$estagio)) "sem dado suficiente" else ESTAGIOS_OP[u$estagio]
    cor <- if (is.na(u$estagio)) "#4B5563" else unname(CORES_ESTAGIO[est])
    cor_txt <- if (!is.na(u$estagio) && u$estagio == 2) "#111111" else "white"
    p <- tryCatch(plano_dados(), error = function(e) NULL)
    vigente <- if (is.null(p) || is.na(p$estagio)) "não definido" else p$estagio
    div(style = paste0("background:", cor, "; color:", cor_txt,
                       "; border-radius:12px; padding:12px 18px; margin-bottom:12px;"),
        tags$b(paste0("Estágio indicado pelos indicadores na SE ", u$se, "/", u$ano, ": ", est)),
        tags$div(style = "font-size:13px; margin-top:4px;",
                 paste0("Semana de ", format(u$inicio_se, "%d/%m"), " a ", format(u$inicio_se + 6, "%d/%m/%Y"),
                        "  |  Estágio vigente no Plano de Ação (decisão do CTR-ARBO): ", vigente)))
  })
  
  card_estagio <- function(titulo, valor, est_num, rodape) {
    cor <- if (is.na(est_num)) "#4B5563" else unname(CORES_ESTAGIO[est_num])
    div(class = "card", style = paste0("border-top-color:", cor, ";"),
        h5(titulo, style = "text-align:center; color:#C9A84C;"),
        h3(valor, style = paste0("text-align:center; color:", cor, ";")),
        tags$p(rodape, style = "text-align:center; color:#4B5563; font-size:12px; margin:0;"))
  }
  
  output$ind1_card <- renderUI({
    u <- ind_ultima()
    card_estagio("Ind. 1 — Aumento nos atendimentos", fmt_pct(u$ind1), u$est_ind1,
                 paste0("4 últimas semanas × 4 anteriores  |  ",
                        if (is.na(u$est_ind1)) "sem estágio" else ESTAGIOS_OP[u$est_ind1]))
  })
  
  output$ind2_card <- renderUI({
    u <- ind_ultima()
    card_estagio("Ind. 2 — % de atendimentos de dengue", fmt_pct(u$ind2, 2), u$est_ind2,
                 paste0(fmt_num(u$atend, 0), " de ", fmt_num(u$total, 0), " atendimentos  |  ",
                        if (is.na(u$est_ind2)) "sem estágio" else ESTAGIOS_OP[u$est_ind2]))
  })
  
  output$ind_pcr_card <- renderUI({
    card_estagio("Positividade de PCR", "sem dado", NA, "Fonte do plano: GAL/Trakcare")
  })
  
  output$ind_sorotipo_card <- renderUI({
    card_estagio("Inversão de sorotipo", "sem dado", NA, "Fonte do plano: GAL/Trakcare")
  })
  
  output$ind_faixa_estagio <- renderPlot({
    df <- ind_ano_sel() %>%
      filter(!is.na(estagio)) %>%
      mutate(est = factor(ESTAGIOS_OP[estagio], levels = ESTAGIOS_OP))
    validate(need(nrow(df) > 0, "Sem semanas com estágio calculado neste ano."))
    
    ggplot(df, aes(x = se, y = 1, fill = est)) +
      geom_tile(color = "white", height = 0.9) +
      scale_fill_manual(values = CORES_ESTAGIO, drop = FALSE, name = NULL) +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(0.5, 53.5)) +
      labs(x = "Semana epidemiológica", y = NULL) +
      tema_painel("bottom") +
      theme(axis.text.y = element_blank(), panel.grid = element_blank(), axis.line = element_blank())
  })
  
  # Faixas coloridas de cada indicador, conforme o Quadro do Plano
  faixas_ind1 <- tibble::tibble(ymin = c(-Inf, 10, 50), ymax = c(10, 50, Inf),
                                est = factor(ESTAGIOS_OP[1:3], levels = ESTAGIOS_OP))
  faixas_ind2 <- tibble::tibble(ymin = c(-Inf, 1, 3, 5, 15), ymax = c(1, 3, 5, 15, Inf),
                                est = factor(ESTAGIOS_OP, levels = ESTAGIOS_OP))
  
  grafico_indicador <- function(df, var, faixas, titulo, rotulo_y, topo_minimo) {
    v <- df[[var]]
    validate(need(any(!is.na(v)), "Sem dados deste indicador no ano selecionado."))
    lim <- c(min(0, min(v, na.rm = TRUE) * 1.1), max(topo_minimo, max(v, na.rm = TRUE) * 1.15))
    
    ggplot(df, aes(x = se, y = .data[[var]])) +
      geom_rect(data = faixas, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = est),
                inherit.aes = FALSE, alpha = 0.18) +
      geom_hline(yintercept = 0, color = "#9CA3AF") +
      geom_line(color = "#0D1F3C", linewidth = 1.1, na.rm = TRUE) +
      geom_point(color = "#0D1F3C", size = 1.8, na.rm = TRUE) +
      scale_fill_manual(values = CORES_ESTAGIO, drop = FALSE, name = NULL) +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(1, 53)) +
      coord_cartesian(ylim = lim) +
      labs(title = titulo, x = "Semana epidemiológica", y = rotulo_y) +
      tema_painel("none")
  }
  
  output$ind1_grafico <- renderPlot({
    grafico_indicador(ind_ano_sel(), "ind1", faixas_ind1,
                      "Ind. 1 — Aumento nos atendimentos (%)", "% (4 sem. × 4 anteriores)", 60)
  })
  
  output$ind2_grafico <- renderPlot({
    grafico_indicador(ind_ano_sel(), "ind2", faixas_ind2,
                      "Ind. 2 — % de atendimentos de dengue", "% do total de atendimentos", 3.5)
  })
  
  output$ind_atend_casos <- renderPlot({
    ano_sel <- as.integer(req(input$ind_ano))
    a <- ind_ano_sel() %>% transmute(se, serie = "Atendimentos por dengue (InfoSaúde)", valor = atend)
    
    casos <- tryCatch(hist10(), error = function(e) NULL)
    if (!is.null(casos)) {
      cp <- casos %>% filter(ano == ano_sel) %>% count(se, name = "valor") %>%
        tidyr::complete(se = a$se, fill = list(valor = 0L)) %>%
        filter(se %in% a$se) %>%
        transmute(se, serie = "Casos prováveis (SINAN)", valor = as.numeric(valor))
      a <- dplyr::bind_rows(a, cp)
    }
    validate(need(nrow(a) > 0, "Sem dados para o ano selecionado."))
    
    ggplot(a, aes(x = se, y = valor, color = serie)) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 1.8) +
      scale_color_manual(values = c("Atendimentos por dengue (InfoSaúde)" = "#0D1F3C",
                                    "Casos prováveis (SINAN)" = "#C9A84C"), name = NULL) +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(1, 53)) +
      labs(x = "Semana epidemiológica", y = "Número") +
      tema_painel("bottom")
  })
  
  # ================= SÉRIE HISTÓRICA =================
  cores_anos <- function(anos) {
    anos <- sort(unique(anos))
    paleta <- c("#1A3A6B", "#C9A84C", "#2E8B57", "#7B3FA0", "#6B7280", "#0EA5E9")
    v <- rep(paleta, length.out = length(anos))
    v[length(anos)] <- "#d62728"            # ano mais recente em vermelho
    stats::setNames(v, anos)
  }
  
  serie_hist <- reactive({
    ano_hoje <- lubridate::epiyear(Sys.Date())
    se_hoje  <- lubridate::epiweek(Sys.Date())
    hist10_filtrado() %>%
      filter(ano >= ANO_INICIO_SERIE) %>%
      count(ano, se, name = "casos") %>%
      tidyr::complete(ano, se = 1:52, fill = list(casos = 0L)) %>%
      filter(!(ano == ano_hoje & se > se_hoje)) %>%   # não desenha semanas que ainda não aconteceram
      arrange(ano, se)
  })
  
  output$serie_titulo <- renderText({
    ra <- if (is.null(input$ra) || input$ra == "Todas") "Região de Saúde Norte" else input$ra
    paste0("Casos prováveis por semana epidemiológica, ", ANO_INICIO_SERIE, " em diante — ", ra)
  })
  
  output$serie_casos <- renderPlot({
    df <- serie_hist()
    validate(need(nrow(df) > 0, "Sem casos prováveis no período."))
    ggplot(df, aes(x = se, y = casos, color = factor(ano))) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 1.4) +
      scale_color_manual(values = cores_anos(df$ano), name = "Ano") +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(1, 53)) +
      labs(x = "Semana epidemiológica (início dos sintomas)", y = "Casos prováveis") +
      tema_painel("bottom")
  })
  
  output$serie_atend <- renderPlot({
    df <- ind_op() %>% filter(ano >= ANO_INICIO_SERIE)
    validate(need(nrow(df) > 0, "Sem atendimentos no período."))
    ggplot(df, aes(x = se, y = atend, color = factor(ano))) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 1.4) +
      scale_color_manual(values = cores_anos(df$ano), name = "Ano") +
      scale_x_continuous(breaks = seq(1, 53, by = 4), limits = c(1, 53)) +
      labs(x = "Semana epidemiológica", y = "Atendimentos por dengue") +
      tema_painel("bottom")
  })
  
  output$serie_tabela <- renderDT({
    pop <- if (!is.null(input$ra) && input$ra != "Todas") {
      sum(pop_norte$pop_2025[pop_norte$NOME_BAIRRO == input$ra])
    } else sum(pop_norte$pop_2025)
    
    tab <- serie_hist() %>%
      group_by(ano) %>%
      summarise(provaveis = sum(casos),
                pico = paste0("SE ", se[which.max(casos)], " (", fmt_num(max(casos), 0), ")"),
                .groups = "drop") %>%
      mutate(incid = fmt_num(provaveis / pop * 1e5, 1))
    
    ind <- tryCatch(ind_op(), error = function(e) NULL)
    if (!is.null(ind)) {
      resumo_ind <- ind %>%
        filter(ano >= ANO_INICIO_SERIE) %>%
        group_by(ano) %>%
        summarise(atend = sum(atend, na.rm = TRUE),
                  ind2_max = suppressWarnings(max(ind2, na.rm = TRUE)),
                  est_max = suppressWarnings(max(estagio, na.rm = TRUE)),
                  sem_alerta = sum(estagio >= 3, na.rm = TRUE),
                  .groups = "drop") %>%
        mutate(ind2_max = ifelse(is.finite(ind2_max), fmt_pct(ind2_max, 1), "—"),
               est_max = ifelse(is.finite(est_max), ESTAGIOS_OP[pmax(1, est_max)], "—"))
      tab <- tab %>% left_join(resumo_ind, by = "ano")
    }
    # Se a planilha de indicadores não for encontrada, essas colunas ficam com "—"
    for (col in c("atend", "ind2_max", "est_max", "sem_alerta")) if (!col %in% names(tab)) tab[[col]] <- NA
    
    tab <- tab %>%
      arrange(desc(ano)) %>%
      transmute(
        Ano = ano,
        `Casos prováveis` = fmt_num(provaveis, 0),
        `Incidência (por 100 mil hab.)` = incid,
        `SE de pico (casos)` = pico,
        `Atendimentos por dengue` = ifelse(is.na(atend), "—", fmt_num(atend, 0)),
        `Maior Ind. 2` = ifelse(is.na(ind2_max), "—", ind2_max),
        `Estágio mais alto indicado` = ifelse(is.na(est_max), "—", est_max),
        `Semanas em alerta ou acima` = ifelse(is.na(sem_alerta), "—", as.character(sem_alerta))
      )
    
    datatable(tab, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = c("copy", "csv", "excel"), ordering = FALSE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"))) %>%
      formatStyle("Estágio mais alto indicado",
                  backgroundColor = styleEqual(names(CORES_ESTAGIO), unname(CORES_ESTAGIO)),
                  color = styleEqual(c("2 - Mobilização", "—"), c("#111111", "#111111"), default = "white"),
                  fontWeight = "bold")
  }, server = FALSE)

  # ================= PENDÊNCIAS =================
  pendentes <- reactive({
    dados_filtrados() %>% filter(PENDENTE == "Pendente" & !is.na(DT_NOTIFIC))
  })

  output$tabela_pendentes <- renderDT({
    tbl <- pendentes() %>%
      mutate(
        `Dias desde notificação` = as.numeric(Sys.Date() - as_date(DT_NOTIFIC)),
        `Tempo de digitação` = as.numeric(as_date(DT_DIGITA) - as_date(DT_NOTIFIC)),
        `Classificação de digitação` = case_when(
          is.na(`Tempo de digitação`) ~ "Sem data de digitação",
          `Tempo de digitação` <= 7 ~ "Até 7 dias",
          TRUE ~ "Mais de 7 dias"
        ),
        Classificação = case_when(
          `Dias desde notificação` <= 30 ~ "Até 30 dias",
          `Dias desde notificação` <= 60 ~ "31 a 60 dias",
          `Dias desde notificação` <= 180 ~ "61 a 180 dias",
          TRUE ~ "Mais de 180 dias"
        )
      ) %>%
      select(
        `Número da notificação` = NU_NOTIFIC,
        `GSAP de referência` = GSAP_REF,
        `UBS de referência` = UBS_REF,
        `Endereço` = ENDERECO_RESID,
        `Vínculo` = VINCULO_UBS,
        `Data da notificação` = DT_NOTIFIC,
        `Data da digitação` = DT_DIGITA,
        STATUS_CASO, STATUS_NOTIFICACAO, DESFECHO_DENGUE, ENCAMINHAMENTO,
        `Tempo de digitação`, `Classificação de digitação`,
        `Dias desde notificação`, Classificação,
        `Última edição` = DATA_HORA, `Editado por` = EDITADO_POR
      )

    datatable(
      tbl,
      class = "compact stripe hover nowrap",
      selection = list(mode = "single", target = "row"),
      extensions = "Buttons",
      rownames = FALSE,
      options = list(
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel", "print"),
        pageLength = 10,
        scrollX = TRUE,
        scrollY = "55vh",        # altura fixa: a barra de rolar para o lado fica sempre visível
        scrollCollapse = TRUE,
        autoWidth = TRUE,
        language = list(url = "//cdn.datatables.net/plug-ins/1.13.4/i18n/pt-BR.json"),
        rowCallback = JS("
        function(row, data) {
          var classe = data[14];
          var cell = $('td', row).eq(14);
          if (classe == 'Até 30 dias') {
            cell.css({'background-color': '#f1eac8', 'font-weight': 'bold'});
          } else if (classe == '31 a 60 dias') {
            cell.css({'background-color': '#e9e29c', 'font-weight': 'bold'});
          } else if (classe == '61 a 180 dias') {
            cell.css({'background-color': '#f7c97a', 'font-weight': 'bold'});
          } else if (classe == 'Mais de 180 dias') {
            cell.css({'background-color': '#f28c8c', 'font-weight': 'bold'});
          }
        }
      ")
      )
    )
  }, server = FALSE)

  nu_edit <- reactiveVal(NULL)   # notificação aberta na janela de edição
  
  observeEvent(input$tabela_pendentes_rows_selected, {
    req(input$tabela_pendentes_rows_selected)
    linha <- pendentes()[input$tabela_pendentes_rows_selected, ]
    nu_edit(as.character(linha$NU_NOTIFIC))
    
    showModal(modalDialog(
      title = paste("Editar notificação", linha$NU_NOTIFIC),
      size = "l",
      textInput("ed_status_caso", "Status do caso", value = as.character(linha$STATUS_CASO)),
      textInput("ed_status_notif", "Status da notificação", value = as.character(linha$STATUS_NOTIFICACAO)),
      textInput("ed_desfecho", "Desfecho dengue", value = as.character(linha$DESFECHO_DENGUE)),
      textInput("ed_encaminhamento", "Encaminhamento", value = as.character(linha$ENCAMINHAMENTO)),
      selectizeInput("ed_gsap", "GSAP de referência",
                     choices = sort(unique(c(dados_rv$data$GSAP_REF, linha$GSAP_REF))),
                     selected = linha$GSAP_REF, options = list(create = TRUE)),
      selectizeInput("ed_ubs", "UBS de referência",
                     choices = sort(unique(c(dados_rv$data$UBS_REF, linha$UBS_REF))),
                     selected = linha$UBS_REF, options = list(create = TRUE)),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("salvar_edicao", "Salvar", class = "btn-primary")
      )
    ))
  })

  observeEvent(input$salvar_edicao, {
    nu <- nu_edit()
    req(nu)
    val <- function(x) if (is.null(x)) "" else as.character(x)
    
    nova <- data.frame(
      NU_NOTIFIC         = nu,
      STATUS_CASO        = val(input$ed_status_caso),
      STATUS_NOTIFICACAO = val(input$ed_status_notif),
      DESFECHO_DENGUE    = val(input$ed_desfecho),
      ENCAMINHAMENTO     = val(input$ed_encaminhamento),
      GSAP_REF           = val(input$ed_gsap),
      UBS_REF            = val(input$ed_ubs),
      EDITADO_POR        = Sys.getenv("USERNAME", Sys.getenv("USER", "não identificado")),
      DATA_HORA          = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
    
    existe <- file.exists(ARQ_EDICOES)
    salvou <- tryCatch({
      write.table(nova, ARQ_EDICOES, sep = ";", dec = ",", row.names = FALSE,
                  col.names = !existe, append = existe, fileEncoding = "UTF-8")
      TRUE
    }, error = function(e) FALSE)
    
    if (salvou) {
      dados_rv$data <- aplicar_edicoes(dados, ler_edicoes())
      showNotification("Edição salva para toda a equipe.", type = "message")
    } else {
      showNotification("Não consegui salvar. Se o arquivo edicoes_pendencias.csv estiver aberto no Excel, feche e tente de novo.",
                       type = "error", duration = 10)
    }
    removeModal()
  })
}

# ------------------------ RUN APP --------------------------------
shinyApp(ui, server)
