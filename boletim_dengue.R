# ===============================================================
# BOLETIM EPIDEMIOLÓGICO DE DENGUE – REGIÃO DE SAÚDE NORTE (DF)
# ===============================================================

BOLETIM_EQUIPE <- paste0(" Núcleo de Vigilância Epidemiológica e Imunização · Sala de Situação de Saúde- Região de Saúde Norte · Elaboração: Kamilla Araújo Leite (Sanitarista) · Residência Multiprofissional em ",
                         "Vigilância em Saúde (UnB) ·")
BOLETIM_EPIDEMICOS <- c(2019, 2020, 2022, 2023, 2024)   # mesma lista do diagrama de controle do painel

# ---------------- utilitários ----------------
.fmt  <- function(x, d = 0) ifelse(is.na(x), "—", formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
.pct  <- function(num, den, d = 1) if (is.na(den) || den == 0) NA_real_ else round(100 * num / den, d)
.esc  <- function(x) htmltools::htmlEscape(as.character(x))
.b64  <- function(arq) {
  if (is.na(arq) || !file.exists(arq)) return("")
  paste0("data:image/", tools::file_ext(arq), ";base64,",
         jsonlite::base64_enc(readBin(arq, "raw", file.info(arq)$size)))
}
.img  <- function(p, w = 7.4, h = 3.1) {
  f <- tempfile(fileext = ".png")
  ggplot2::ggsave(f, p, width = w, height = h, dpi = 200, bg = "white")
  paste0("<img src='", .b64(f), "' style='width:100%;display:block;'/>")
}
.tema <- function(leg = "none") {
  ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(color = "#E6EBF2"),
                   axis.text = ggplot2::element_text(color = "#35424A"),
                   legend.position = leg, legend.title = ggplot2::element_blank())
}
.tabela <- function(df, num_cols = integer()) {
  cab <- paste0("<tr>", paste0("<th>", .esc(names(df)), "</th>", collapse = ""), "</tr>")
  lin <- apply(df, 1, function(r) {
    cel <- vapply(seq_along(r), function(j) {
      al <- if (j %in% num_cols) " style='text-align:right;'" else ""
      paste0("<td", al, ">", .esc(r[[j]]), "</td>")
    }, character(1))
    paste0("<tr>", paste(cel, collapse = ""), "</tr>")
  })
  paste0("<table class='tab'>", cab, paste(lin, collapse = ""), "</table>")
}
.secao <- function(expr, titulo) {
  tryCatch(expr, error = function(e) paste0("<p class='b-det'>(", titulo, ": não foi possível gerar — ",
                                            .esc(conditionMessage(e)), ")</p>"))
}

# ---------------- função principal ----------------
gerar_boletim_html <- function(dados, historico = NULL, pop_norte, plano_acoes = NULL, plano_info = NULL,
                               indicadores = NULL, arquivo_html, pasta_logos = "www") {

  # Semana de referência = última semana epidemiológica completa (domingo a sábado)
  ult_ini <- lubridate::floor_date(Sys.Date(), "week", week_start = 7) - 7
  ult_fim <- ult_ini + 6
  ano_ref <- lubridate::epiyear(ult_ini)
  se_ref  <- lubridate::epiweek(ult_ini)

  base <- dados %>%
    dplyr::mutate(
      data_ref = dplyr::coalesce(lubridate::as_date(DT_SIN_PRI), lubridate::as_date(DT_NOTIFIC)),
      ano_se = lubridate::epiyear(data_ref),
      se = lubridate::epiweek(data_ref),
      provavel = !CLASSI_FIN %in% c(5, "5"),
      confirmado = CLASSI_FIN %in% c(10, 11, 12, "10", "11", "12"),
      grave = CLASSI_FIN %in% c(11, 12, "11", "12"),
      obito = EVOLUCAO %in% c(2, "2"),
      obito_inv = EVOLUCAO %in% c(4, "4")
    ) %>%
    dplyr::filter(!is.na(data_ref))

  atual    <- base %>% dplyr::filter(ano_se == ano_ref, se <= se_ref)
  anterior <- base %>% dplyr::filter(ano_se == ano_ref - 1, se <= se_ref)
  prov     <- atual %>% dplyr::filter(provavel)

  pop_total <- sum(pop_norte$pop_2025)
  n_prov <- nrow(prov); n_prov_ant <- sum(anterior$provavel)
  inc_reg <- if (pop_total > 0) n_prov / pop_total * 1e5 else NA
  var_ano <- .pct(n_prov - n_prov_ant, n_prov_ant)

  ult4 <- sum(prov$se > se_ref - 4); ant4 <- sum(prov$se > se_ref - 8 & prov$se <= se_ref - 4)
  var4 <- .pct(ult4 - ant4, ant4)
  tendencia <- if (is.na(var4)) "sem base de comparação" else if (var4 >= 10) "de AUMENTO" else if (var4 <= -10) "de QUEDA" else "de ESTABILIDADE"

  por_ra <- prov %>% dplyr::count(NOME_BAIRRO, name = "casos") %>%
    dplyr::right_join(pop_norte, by = "NOME_BAIRRO") %>%
    dplyr::mutate(casos = tidyr::replace_na(casos, 0L), inc = casos / pop_2025 * 1e5,
                  nivel = cut(inc, c(-Inf, 100, 300, Inf), right = FALSE, labels = c("Baixa", "Média", "Alta"))) %>%
    dplyr::left_join(prov %>% dplyr::group_by(NOME_BAIRRO) %>%
                       dplyr::summarise(graves = sum(grave), obitos = sum(obito), .groups = "drop"),
                     by = "NOME_BAIRRO") %>%
    dplyr::mutate(graves = tidyr::replace_na(graves, 0L), obitos = tidyr::replace_na(obitos, 0L)) %>%
    dplyr::arrange(dplyr::desc(inc))
  ra_top <- por_ra$NOME_BAIRRO[1]

  estagio <- if (!is.null(plano_info) && !is.na(plano_info$estagio)) plano_info$estagio else "não informado"
  emitido <- format(Sys.time(), "%d/%m/%Y, %H:%M")
  periodo <- paste0("SE 1 a ", se_ref, " de ", ano_ref, " (até ", format(ult_fim, "%d/%m/%Y"), ")")

  # ---------- logos ----------
  lg_nvepi <- .b64(file.path(pasta_logos, "logo_nvepi.png"))
  lg_sala  <- .b64(file.path(pasta_logos, "logo_sala_situacao.png"))
  lg_res   <- .b64(file.path(pasta_logos, "logo_residencia.png"))
  logos_rod <- paste0(
    if (nzchar(lg_nvepi)) paste0("<img src='", lg_nvepi, "'/>") else "",
    if (nzchar(lg_sala))  paste0("<img src='", lg_sala, "'/>")  else "",
    if (nzchar(lg_res))   paste0("<img src='", lg_res, "' style='height:17px;'/>") else "")

  cab <- function(n) paste0(
    "<div class='faixa'><i class='f1'></i><i class='f2'></i><i class='f3'></i></div>",
    "<div class='pg-cab'><div class='t'>Boletim Epidemiológico – Dengue</div>",
    "<div class='s'>Região de Saúde Norte – DF · ", periodo, "</div></div>")
  rod <- function(n) paste0("<div class='pg-rod'><div>", logos_rod, "</div>",
                            "<div>Sala de Situação de Saúde · NVEPI – DIRAPS Norte · Página | ", n, "</div></div>")

  # ---------- gráficos ----------
  fig_curva <- .secao({
    sem <- dplyr::bind_rows(
      atual %>% dplyr::filter(provavel) %>% dplyr::count(se, name = "n") %>% dplyr::mutate(ano = as.character(ano_ref)),
      base %>% dplyr::filter(provavel, ano_se == ano_ref - 1) %>% dplyr::count(se, name = "n") %>% dplyr::mutate(ano = as.character(ano_ref - 1))
    )
    p <- ggplot2::ggplot(sem, ggplot2::aes(se, n, color = ano)) +
      ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 1.2) +
      ggplot2::scale_color_manual(values = stats::setNames(c("#BF0413", "#95A5A6"), c(ano_ref, ano_ref - 1))) +
      ggplot2::scale_x_continuous(breaks = seq(1, 53, 4)) +
      ggplot2::labs(x = "Semana epidemiológica de início dos sintomas", y = "Casos prováveis") + .tema("top")
    .img(p)
  }, "Curva epidêmica")

  fig_diag <- .secao({
    if (is.null(historico) || !nrow(historico)) stop("série histórica não carregada")
    hist <- historico %>% dplyr::filter(ano != ano_ref, ano >= ano_ref - 10)
    anos_base <- setdiff(unique(hist$ano), BOLETIM_EPIDEMICOS)
    if (length(anos_base) < 3) stop("menos de 3 anos não epidêmicos na série")
    bl <- hist %>% dplyr::filter(ano %in% anos_base) %>% dplyr::count(ano, se, name = "casos") %>%
      tidyr::complete(se = 1:53, ano = anos_base, fill = list(casos = 0L)) %>%
      dplyr::group_by(se) %>%
      dplyr::summarise(med = stats::median(casos), q1 = stats::quantile(casos, .25), q3 = stats::quantile(casos, .75), .groups = "drop") %>%
      dplyr::mutate(lsc = med + 1.5 * (q3 - q1))
    cur <- atual %>% dplyr::filter(provavel) %>% dplyr::count(se, name = "casos") %>%
      tidyr::complete(se = 1:se_ref, fill = list(casos = 0L))
    p <- ggplot2::ggplot() +
      ggplot2::geom_ribbon(data = bl, ggplot2::aes(se, ymin = q1, ymax = q3), fill = "#6baed6", alpha = .25) +
      ggplot2::geom_line(data = bl, ggplot2::aes(se, med, color = "Mediana"), linewidth = .9) +
      ggplot2::geom_line(data = bl, ggplot2::aes(se, lsc, color = "Limite superior"), linetype = 2, linewidth = .8) +
      ggplot2::geom_line(data = cur, ggplot2::aes(se, casos, color = paste("Ano", ano_ref)), linewidth = 1.1) +
      ggplot2::scale_color_manual(values = stats::setNames(c("#1f78b4", "#33a02c", "#d62728"),
                                                           c("Mediana", "Limite superior", paste("Ano", ano_ref)))) +
      ggplot2::scale_x_continuous(breaks = seq(1, 53, 4)) +
      ggplot2::labs(x = "Semana epidemiológica", y = "Casos prováveis") + .tema("top")
    .img(p)
  }, "Diagrama de controle")

  fig_inc <- .secao({
    p <- ggplot2::ggplot(por_ra, ggplot2::aes(stats::reorder(NOME_BAIRRO, inc), inc, fill = nivel)) +
      ggplot2::geom_col(width = .65) +
      ggplot2::geom_text(ggplot2::aes(label = paste0(.fmt(inc, 1), " (", casos, ")")), hjust = -.1, size = 3.2) +
      ggplot2::geom_hline(yintercept = c(100, 300), linetype = 2, color = "#4B5563") +
      ggplot2::scale_fill_manual(values = c("Baixa" = "#4CAF82", "Média" = "#C9A84C", "Alta" = "#BF0413"), drop = FALSE) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .3))) +
      ggplot2::coord_flip() + ggplot2::labs(x = "", y = "Casos prováveis por 100 mil hab.") + .tema("top")
    .img(p, h = 2.6)
  }, "Incidência por RA")

  # ---------- tabelas ----------
  tab_ra <- .tabela(data.frame(
    "RA" = por_ra$NOME_BAIRRO, "Casos prováveis" = .fmt(por_ra$casos),
    "Incidência /100 mil" = .fmt(por_ra$inc, 1), "Classificação" = as.character(por_ra$nivel),
    "Alarme + grave" = .fmt(por_ra$graves), "Óbitos" = .fmt(por_ra$obitos), check.names = FALSE), 2:6)

  tab_gsap <- .secao({
    g <- prov %>% dplyr::count(GSAP_REF, name = "n") %>% dplyr::arrange(dplyr::desc(n))
    .tabela(data.frame("GSAP de referência" = g$GSAP_REF, "Casos prováveis" = .fmt(g$n),
                       "%" = .fmt(100 * g$n / sum(g$n), 1), check.names = FALSE), 2:3)
  }, "Casos por GSAP")

  tab_perfil <- .secao({
    sx <- prov %>% dplyr::mutate(sexo = dplyr::case_when(toupper(as.character(CS_SEXO)) %in% c("M", "1") ~ "Masculino",
                                                        toupper(as.character(CS_SEXO)) %in% c("F", "2") ~ "Feminino",
                                                        TRUE ~ "Ignorado")) %>% dplyr::count(sexo)
    fx <- prov %>% dplyr::filter(!is.na(IDADE_ANOS)) %>%
      dplyr::mutate(faixa = cut(IDADE_ANOS, c(-1, 0, 4, 9, 19, 39, 59, 79, Inf),
                                labels = c("< 1", "1–4", "5–9", "10–19", "20–39", "40–59", "60–79", "80+"))) %>%
      dplyr::group_by(faixa) %>% dplyr::summarise(n = dplyr::n(), graves = sum(grave), .groups = "drop")
    paste0("<div style='display:flex;gap:6mm;'><div style='flex:1;'>",
           .tabela(data.frame(Sexo = sx$sexo, Casos = .fmt(sx$n), "%" = .fmt(100 * sx$n / sum(sx$n), 1), check.names = FALSE), 2:3),
           "</div><div style='flex:1.4;'>",
           .tabela(data.frame("Faixa etária" = as.character(fx$faixa), Casos = .fmt(fx$n),
                              "% alarme + grave" = .fmt(100 * fx$graves / fx$n, 1), check.names = FALSE), 2:3),
           "</div></div>")
  }, "Perfil")

  tab_class <- .secao({
    cl <- atual %>% dplyr::mutate(c = dplyr::case_when(
      CLASSI_FIN %in% c(10, "10") ~ "Dengue", CLASSI_FIN %in% c(11, "11") ~ "Dengue com sinais de alarme",
      CLASSI_FIN %in% c(12, "12") ~ "Dengue grave", CLASSI_FIN %in% c(5, "5") ~ "Descartado",
      CLASSI_FIN %in% c(13, "13") ~ "Chikungunya", TRUE ~ "Em investigação")) %>% dplyr::count(c, sort = TRUE)
    st <- atual %>% dplyr::mutate(s = as.character(SOROTIPO)) %>% dplyr::filter(s %in% c("1", "2", "3", "4")) %>%
      dplyr::count(s) %>% dplyr::mutate(s = paste0("DENV-", s))
    soro_txt <- if (nrow(st)) paste0(st$s, ": ", st$n, collapse = " · ") else "nenhuma amostra sorotipada no período"
    paste0(.tabela(data.frame("Classificação final" = cl$c, "Notificações" = .fmt(cl$n), check.names = FALSE), 2),
           "<p class='b-det'><b>Sorotipos identificados no período:</b> ", .esc(soro_txt), "</p>")
  }, "Classificação")

  oport <- .secao({
    o <- atual %>% dplyr::mutate(dn = lubridate::as_date(DT_NOTIFIC), dd = lubridate::as_date(DT_DIGITA),
                                 de = lubridate::as_date(DT_ENCERRA))
    dig <- .pct(sum(!is.na(o$dd) & as.numeric(o$dd - o$dn) <= 7), sum(!is.na(o$dn)))
    el  <- o %>% dplyr::filter(!is.na(dn), dn <= Sys.Date() - 60)
    enc <- .pct(sum(!is.na(el$de) & as.numeric(el$de - el$dn) <= 60), nrow(el))
    pend60 <- sum(is.na(el$de))
    paste0("<table class='tab'><tr><th>Indicador</th><th>Resultado</th><th>Referência</th></tr>",
           "<tr><td>Notificações digitadas em até 7 dias (AGR 27)</td><td style='text-align:right;'>", .fmt(dig, 1), "%</td><td>80%</td></tr>",
           "<tr><td>Notificações encerradas em até 60 dias (AGR 30)</td><td style='text-align:right;'>", .fmt(enc, 1), "%</td><td>80%</td></tr>",
           "<tr><td>Notificações com mais de 60 dias ainda em aberto</td><td style='text-align:right;'>", .fmt(pend60), "</td><td>—</td></tr></table>")
  }, "Oportunidade")

  plano_html <- .secao({
    if (is.null(plano_acoes) || !nrow(plano_acoes)) stop("planilha do plano de ação não encontrada")
    st <- plano_acoes %>% dplyr::count(STATUS_PAINEL, .drop = FALSE)
    chips <- paste0(vapply(seq_len(nrow(st)), function(i) paste0("<span class='chip' style='background:#EEF1F4;'>",
                                                                  .esc(st$STATUS_PAINEL[i]), ": ", st$n[i], "</span>"), ""), collapse = "")
    atr <- plano_acoes %>% dplyr::filter(STATUS_PAINEL == "Atrasada") %>% utils::head(10)
    lista <- if (nrow(atr)) .tabela(data.frame("Ação" = paste0(atr$o_que_acao, " — ", atr$como_detalhamento),
                                               "Responsável" = atr$quem_responsavel,
                                               "Prazo final" = format(atr$prazo_fim, "%d/%m/%Y"), check.names = FALSE))
             else "<p>Nenhuma ação atrasada.</p>"
    paste0("<p>", chips, "</p><h4>Ações atrasadas</h4>", lista)
  }, "Plano de ação")
  # ---------- indicadores operacionais (semáforo do Plano de Contingência) ----------
  # 'indicadores' vem do painel (planilha do InfoSaúde já calculada). Usa a última semana com dados
  # até a semana de referência do boletim.
  ind_ref <- NULL
  if (!is.null(indicadores) && nrow(indicadores) > 0) {
    ind_ref <- indicadores %>%
      dplyr::filter(ano < ano_ref | (ano == ano_ref & se <= se_ref)) %>%
      dplyr::slice_tail(n = 1)
    if (!nrow(ind_ref)) ind_ref <- NULL
  }
  ESTAGIOS_OP <- c("1 - Inter-epidêmico", "2 - Mobilização", "3 - Alerta", "4 - Emergência", "5 - Crise")
  CORES_ESTAGIO <- c("1 - Inter-epidêmico" = "#2E8B57", "2 - Mobilização" = "#E2B007",
                     "3 - Alerta" = "#E07B00", "4 - Emergência" = "#C62828", "5 - Crise" = "#7B3FA0")
  # (mesmas listas do app.R — se mudar as cores lá, mude aqui também)
  .est_nome <- function(n) if (is.na(n)) "sem dado" else ESTAGIOS_OP[n]
  .est_cor  <- function(n) if (is.na(n)) "#6B7280" else unname(CORES_ESTAGIO[n])
  .pctx     <- function(v, d = 1) if (is.na(v)) "—" else paste0(.fmt(v, d), "%")
  semaforo_html <- .secao({
    if (is.null(ind_ref)) stop("planilha de atendimentos do InfoSaúde não encontrada")
    u <- ind_ref
    cor <- .est_cor(u$estagio)
    txt <- if (!is.na(u$estagio) && u$estagio == 2) "#111111" else "#ffffff"
    paste0(
      "<div style='background:", cor, ";color:", txt, ";border-radius:8px;padding:8px 12px;margin:8px 0 4px;'>",
      "<b>Estágio indicado pelos indicadores – SE ", u$se, "/", u$ano, ": ", .esc(.est_nome(u$estagio)), "</b>",
      "<div style='font-size:11.5px;margin-top:2px;'>",
      "Ind. 1 – aumento nos atendimentos (4 semanas × 4 anteriores): <b>", .pctx(u$ind1), "</b> (", .esc(.est_nome(u$est_ind1)), ")",
      " · Ind. 2 – atendimentos de dengue no total: <b>", .pctx(u$ind2, 2), "</b> (", .esc(.est_nome(u$est_ind2)), ")",
      "</div></div>",
      "<p class='b-det'>Apoio à decisão: a ativação do estágio operacional é decidida de forma colegiada no CTR-ARBO. ",
      "Positividade de PCR e inversão de sorotipo ainda não estão disponíveis no painel.</p>")
  }, "Indicadores operacionais")
  
  fig_ind2 <- .secao({
    if (is.null(ind_ref)) stop("planilha de atendimentos do InfoSaúde não encontrada")
    d <- indicadores %>% dplyr::filter(ano == ind_ref$ano, se <= ind_ref$se)
    faixas <- data.frame(ymin = c(-Inf, 1, 3, 5, 15), ymax = c(1, 3, 5, 15, Inf),
                         est = factor(ESTAGIOS_OP, levels = ESTAGIOS_OP))
    topo <- max(3.5, suppressWarnings(max(d$ind2, na.rm = TRUE)) * 1.15)
    p <- ggplot2::ggplot(d, ggplot2::aes(se, ind2)) +
      ggplot2::geom_rect(data = faixas, ggplot2::aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = est),
                         inherit.aes = FALSE, alpha = .2) +
      ggplot2::geom_line(color = "#0D1F3C", linewidth = 1, na.rm = TRUE) +
      ggplot2::geom_point(color = "#0D1F3C", size = 1.3, na.rm = TRUE) +
      ggplot2::scale_fill_manual(values = CORES_ESTAGIO, drop = FALSE) +
      ggplot2::scale_x_continuous(breaks = seq(1, 53, 4), limits = c(1, 53)) +
      ggplot2::coord_cartesian(ylim = c(0, topo)) +
      ggplot2::labs(x = "Semana epidemiológica", y = "% do total de atendimentos") + .tema("bottom")
    .img(p, h = 3.4)
  }, "Gráfico do Ind. 2")
  
  tab_ind <- .secao({
    if (is.null(ind_ref)) stop("planilha de atendimentos do InfoSaúde não encontrada")
    t8 <- indicadores %>%
      dplyr::filter(ano < ind_ref$ano | (ano == ind_ref$ano & se <= ind_ref$se)) %>%
      dplyr::slice_tail(n = 8) %>%
      dplyr::arrange(dplyr::desc(ano), dplyr::desc(se))
    .tabela(data.frame(
      "SE" = paste0(t8$se, "/", t8$ano),
      "Atendimentos por dengue" = .fmt(t8$atend),
      "Total de atendimentos" = .fmt(t8$total),
      "Ind. 1" = vapply(t8$ind1, .pctx, ""),
      "Ind. 2" = vapply(t8$ind2, .pctx, "", d = 2),
      "Estágio indicado" = vapply(t8$estagio, .est_nome, ""),
      check.names = FALSE), 2:5)
  }, "Tabela dos indicadores")
  # ---------- texto do resumo ----------
  resumo <- paste0(
    "<p>Até a semana epidemiológica ", se_ref, " de ", ano_ref, ", a Região de Saúde Norte registrou <b>",
    .fmt(n_prov), " casos prováveis de dengue</b>, com incidência acumulada de <b>", .fmt(inc_reg, 1),
    " casos por 100 mil habitantes</b>",
    if (!is.na(var_ano)) paste0(", ", if (var_ano >= 0) "aumento" else "redução", " de ", .fmt(abs(var_ano), 1),
                                "% em relação ao mesmo período de ", ano_ref - 1, " (", .fmt(n_prov_ant), " casos)") else "",
    ".</p>",
    "<p>Foram confirmados ", .fmt(sum(prov$confirmado)), " casos, dos quais <b>", .fmt(sum(prov$grave)),
    "</b> com sinais de alarme ou dengue grave. Há <b>", .fmt(sum(prov$obito)), " óbito(s) pelo agravo</b> e ",
    .fmt(sum(prov$obito_inv)), " em investigação.</p>",
    "<p>Nas 4 últimas semanas foram ", .fmt(ult4), " casos prováveis, contra ", .fmt(ant4),
    " nas 4 anteriores, o que indica tendência ", tendencia,
    if (!is.na(var4)) paste0(" (", if (var4 >= 0) "+" else "", .fmt(var4, 1), "%)") else "", ". ",
    "A maior incidência acumulada está em <b>", .esc(ra_top), "</b>.</p>",
    "<p>Estágio operacional vigente, definido pelo CT-ARBO regional: <b>", .esc(estagio), "</b>.</p>")

  kpis <- paste0("<table class='tab' style='text-align:center;'><tr>",
                 "<th>Casos prováveis</th><th>Incidência /100 mil</th><th>Confirmados</th><th>Alarme + grave</th><th>Óbitos</th><th>Óbitos em investigação</th></tr><tr>",
                 "<td><b style='font-size:18px;'>", .fmt(n_prov), "</b></td>",
                 "<td><b style='font-size:18px;'>", .fmt(inc_reg, 1), "</b></td>",
                 "<td><b style='font-size:18px;'>", .fmt(sum(prov$confirmado)), "</b></td>",
                 "<td><b style='font-size:18px;color:#BF0413;'>", .fmt(sum(prov$grave)), "</b></td>",
                 "<td><b style='font-size:18px;color:#73030D;'>", .fmt(sum(prov$obito)), "</b></td>",
                 "<td><b style='font-size:18px;'>", .fmt(sum(prov$obito_inv)), "</b></td></tr></table>")

  # ---------- montagem ----------
  css <- "
  body{margin:0;padding:16px 0;background:#E9EDF1;}
  .boletim{font-family:'Segoe UI',Arial,sans-serif;color:#1c2b3a;font-size:12.5px;line-height:1.5;}
  .boletim *{-webkit-print-color-adjust:exact;print-color-adjust:exact;box-sizing:border-box;}
  .pg{width:210mm;min-height:297mm;margin:0 auto 16px;padding:17mm 15mm 24mm;background:#fff;position:relative;
      box-shadow:0 2px 12px rgba(0,0,0,.15);page-break-after:always;break-after:page;}
  .faixa,.capa-barra{position:absolute;left:0;right:0;height:8px;display:flex;}
  .faixa{top:0;} .faixa i,.capa-barra i{flex:1;display:block;}
  .f1{background:#006633;} .f2{background:#ffffff;} .f3{background:#0D1F3C;}
  .pg-cab{text-align:center;margin-bottom:12px;} .pg-cab .t{font-size:21px;font-weight:800;}
  .pg-cab .s{font-size:11.5px;color:#5B655F;}
  .pg-rod{position:absolute;left:15mm;right:15mm;bottom:8mm;display:flex;justify-content:space-between;align-items:center;
          font-size:10.5px;color:#5B655F;border-top:1px solid #DDE2DB;padding-top:5px;}
  .pg-rod img{height:24px;margin-right:10px;vertical-align:middle;}
  h2{font-size:17px;font-weight:800;color:#0D1F3C;margin:8px 0;} h3{font-size:14px;font-weight:800;color:#0D1F3C;margin:12px 0 6px;}
  h4{font-size:13px;font-weight:800;margin:10px 0 4px;}
  .cols2{column-count:2;column-gap:8mm;text-align:justify;} .cols2 p{margin:0 0 7px;}
  .fig{margin:8px 0 12px;break-inside:avoid;} .cap{font-size:11px;color:#0D1F3C;font-style:italic;margin-top:3px;}
  table.tab{width:100%;border-collapse:collapse;font-size:11.5px;margin:4px 0 8px;}
  table.tab th{background:#EEF1F4;color:#0D1F3C;text-align:left;padding:5px 6px;border:1px solid #DDE2DB;}
  table.tab td{padding:5px 6px;border:1px solid #DDE2DB;vertical-align:top;}
  .b-det{font-size:10.5px;color:#5B655F;} .chip{display:inline-block;border-radius:10px;padding:1px 9px;font-weight:700;font-size:11px;margin:2px 4px 2px 0;}
  .capa{padding:0;overflow:hidden;color:#fff;background:linear-gradient(160deg,#0D1F3C 0%,#0F2550 45%,#0b4f7a 75%,#006633 100%);}
  .capa-circ{position:absolute;border-radius:50%;border:2px solid rgba(255,255,255,.10);}
  .c1{width:520px;height:520px;right:-180px;top:-140px;} .c2{width:380px;height:380px;right:-110px;top:-70px;border-color:rgba(201,168,76,.30);}
  .c3{width:640px;height:640px;left:-300px;bottom:-320px;}
  .capa-in{position:relative;padding:24mm 18mm;min-height:297mm;display:flex;flex-direction:column;}
  .capa-logos img{height:60px;background:#fff;border-radius:8px;padding:5px 10px;margin-right:10px;}
  .capa-tag{margin-top:30mm;font-size:13px;letter-spacing:.25em;text-transform:uppercase;color:#E2C06D;font-weight:700;}
  .capa-tit{font-size:48px;line-height:1.03;font-weight:900;text-transform:uppercase;margin-top:6px;}
  .capa-sub{font-size:15px;margin-top:10px;color:#DCE6F0;}
  .capa-box{margin-top:24mm;border:2px solid #fff;padding:10px 16px;font-size:16px;font-weight:600;}
  .capa-rod{margin-top:auto;font-size:12px;color:#C9D6E5;border-top:1px solid rgba(255,255,255,.25);padding-top:8px;}
  @media print{@page{size:A4;margin:0;} body{margin:0!important;background:#fff!important;padding:0;}
               .pg{margin:0;box-shadow:none;min-height:296.5mm;}}"

  capa <- paste0(
    "<div class='pg capa'><div class='capa-circ c1'></div><div class='capa-circ c2'></div><div class='capa-circ c3'></div>",
    "<div class='capa-in'><div class='capa-logos'>",
    if (nzchar(lg_nvepi)) paste0("<img src='", lg_nvepi, "'/>") else "",
    if (nzchar(lg_sala))  paste0("<img src='", lg_sala, "'/>") else "",
    if (nzchar(lg_res))   paste0("<img src='", lg_res, "'/>") else "",
    "</div><div class='capa-tag'>Sala de Situação de Saúde · Região de Saúde Norte – DF</div>",
    "<div class='capa-tit'>Boletim<br/>Epidemiológico<br/>Dengue</div>",
    "<div class='capa-sub'>Vigilância das arboviroses · NVEPI – DIRAPS Norte</div>",
    "<div class='capa-box'>Semana Epidemiológica ", se_ref, " / ", ano_ref, "<br/>",
    "<span style='font-weight:400;font-size:14px;'>Dados até ", format(ult_fim, "%d/%m/%Y"),
    " · emitido em ", emitido, "</span></div>",
    "<div class='capa-rod'>", .esc(BOLETIM_EQUIPE), "</div></div>",
    "<div class='capa-barra' style='bottom:0;'><i class='f1'></i><i class='f2'></i><i class='f3'></i></div></div>")

  pg1 <- paste0("<div class='pg'>", cab(1),
                "<h2>Resumo executivo</h2><div class='cols2'>", resumo, "</div>", kpis, semaforo_html,
                "<h3>Situação por Região Administrativa</h3>", tab_ra,
                "<p class='b-det'>Classificação da incidência acumulada (Ministério da Saúde): baixa &lt; 100; média 100–299; alta ≥ 300 casos por 100 mil hab. ",
                "População: projeção InfoSaúde 2026; Planaltina e Arapoanga distribuídas pela proporção da PDAD 2024 (IPEDF).</p>",
                rod(1), "</div>")

  pg2 <- paste0("<div class='pg'>", cab(2),
                "<h2>Situação epidemiológica</h2>",
                "<div class='fig'>", fig_curva, "<div class='cap'><b>Figura 1.</b> Casos prováveis de dengue por semana epidemiológica de início dos sintomas, ",
                ano_ref, " e ", ano_ref - 1, ". Região de Saúde Norte.</div></div>",
                "<div class='fig'>", fig_diag, "<div class='cap'><b>Figura 2.</b> Diagrama de controle: mediana e limite superior (mediana + 1,5 × IQR) ",
                "dos últimos 10 anos, sem os anos epidêmicos (", paste(BOLETIM_EPIDEMICOS, collapse = ", "), "), e casos prováveis de ", ano_ref, ".</div></div>",
                "<div class='fig'>", fig_inc, "<div class='cap'><b>Figura 3.</b> Incidência acumulada de casos prováveis por RA (casos por 100 mil hab.), ", ano_ref, ".</div></div>",
                rod(2), "</div>")
  
  pg_ind <- paste0("<div class='pg'>", cab(3),
                   "<h2>Estágio operacional: indicadores do Plano de Contingência</h2>",
                   semaforo_html,
                   "<div class='fig'>", fig_ind2, "<div class='cap'><b>Figura 4.</b> Percentual de atendimentos com CID ou CIAP de dengue ",
                   "no total de atendimentos, por semana epidemiológica, ", if (!is.null(ind_ref)) ind_ref$ano else ano_ref,
                   ". Faixas: estágios do Plano de Contingência. Fonte: InfoSaúde.</div></div>",
                   "<h3>Últimas 8 semanas</h3>", tab_ind,
                   "<h3>Critérios para definição do estágio operacional</h3>",
                   "<table class='tab' style='text-align:center;'><tr><th style='text-align:left;'>Indicador</th>",
                   "<th style='background:#2E8B57;color:#fff;'>1 Inter-epidêmico</th>",
                   "<th style='background:#E2B007;color:#111;'>2 Mobilização</th>",
                   "<th style='background:#E07B00;color:#fff;'>3 Alerta</th>",
                   "<th style='background:#C62828;color:#fff;'>4 Emergência</th>",
                   "<th style='background:#7B3FA0;color:#fff;'>5 Crise</th></tr>",
                   "<tr><td style='text-align:left;'>Aumento nos atendimentos com CID/CIAP de dengue (4 sem. × 4 anteriores)</td>",
                   "<td>&lt; 10%</td><td>≥ 10% e &lt; 50%</td><td>≥ 50%*</td><td>≥ 50%**</td><td>—</td></tr>",
                   "<tr><td style='text-align:left;'>% de atendimentos com CID/CIAP de dengue no total de atendimentos</td>",
                   "<td>&lt; 1%</td><td>≥ 1% e &lt; 3%</td><td>≥ 3% e &lt; 5%</td><td>≥ 5% e &lt; 15%</td><td>≥ 15%</td></tr>",
                   "<tr><td style='text-align:left;'>Positividade de PCR para dengue</td>",
                   "<td>&lt; 10%</td><td>≥ 10% e &lt; 50%</td><td>≥ 50%</td><td>—</td><td>—</td></tr>",
                   "<tr><td style='text-align:left;'>Inversão da predominância de sorotipo</td>",
                   "<td>Estabilidade nas últimas 4 semanas</td><td>Inversão por mais de 4 semanas</td><td>—</td><td>—</td><td>—</td></tr></table>",
                   "<p class='b-det'>* Desde que associado a positividade de PCR de ao menos 10% ou percentual de atendimentos de ao menos 1%. ",
                   "** Desde que associado a percentual de atendimentos com CID/CIAP de dengue ≥ 3%. ",
                   "A elevação de estágio é considerada quando qualquer indicador é atingido; para reverter, todos os indicadores devem estar ",
                   "no nível inferior. A ativação é decidida de forma colegiada no CTR-ARBO. Fonte: Plano de Contingência das Arboviroses – ",
                   "Região de Saúde Norte 2026/2027 (Quadro de critérios, SES/DF). Positividade de PCR e inversão de sorotipo ainda sem dados no painel.</p>",
                   rod(3), "</div>")
  pg3 <- paste0("<div class='pg'>", cab(4),
                "<h2>Perfil dos casos e qualidade da vigilância</h2>",
                "<h3>Sexo e faixa etária (casos prováveis)</h3>", tab_perfil,
                "<h3>Classificação final das notificações</h3>", tab_class,
                "<h3>Casos prováveis por GSAP de referência</h3>", tab_gsap,
                "<h3>Oportunidade da vigilância</h3>", oport,
                rod(4), "</div>")

  pg4 <- paste0("<div class='pg'>", cab(5),
                "<h2>Resposta: plano de ação das arboviroses</h2>",
                "<p>Estágio operacional vigente: <b>", .esc(estagio), "</b>",
                if (!is.null(plano_info) && !is.na(plano_info$data_decisao)) paste0(" (decisão do CT-ARBO em ", format(plano_info$data_decisao, "%d/%m/%Y"), ")") else "",
                ".</p>", plano_html,
                "<h3>Nota metodológica</h3><div class='cols2'>",
                "<p><b>Fonte:</b> SINAN Online (DENGON), notificações com residência na Região de Saúde Norte (Planaltina, Arapoanga, ",
                "Sobradinho, Sobradinho II e Fercal), extraídas em ", format(Sys.Date(), "%d/%m/%Y"), ". Dados sujeitos a alteração.</p>",
                "<p><b>Caso provável:</b> todo caso notificado, exceto os descartados. <b>Semana epidemiológica:</b> pela data de ",
                "início dos sintomas (domingo a sábado); na ausência, data de notificação.</p>",
                "<p>As últimas 2 a 3 semanas tendem a estar subestimadas por atraso na notificação e na digitação.</p>",
                "<p><b>Referências:</b> Brasil. Ministério da Saúde. Guia de Vigilância em Saúde, 6. ed., 2023. ",
                "Distrito Federal. SES-DF. Plano de Contingência para Respostas às Emergências em Saúde Pública por Dengue, ",
                "Chikungunya e Zika, 2024. Região de Saúde Norte. Plano de Contingência das Arboviroses 2026/2027.</p></div>",
                rod(5), "</div>")

  html <- paste0("<!DOCTYPE html><html lang='pt-BR'><head><meta charset='utf-8'/>",
                 "<title>Boletim Epidemiológico Dengue – SE ", se_ref, "/", ano_ref, "</title>",
                 "<style>", css, "</style></head><body><div class='boletim'>",
                 capa, pg1, pg2, pg_ind, pg3, pg4, "</div></body></html>")
  writeLines(enc2utf8(html), arquivo_html, useBytes = TRUE)
  invisible(arquivo_html)
}

# Converte o HTML em PDF com o Chrome/Edge do computador (pacote pagedown)
html_para_pdf <- function(arquivo_html, arquivo_pdf) {
  if (!requireNamespace("pagedown", quietly = TRUE)) {
    stop("Pacote 'pagedown' não instalado. Rode no Console: install.packages(\"pagedown\")")
  }
  pagedown::chrome_print(input = arquivo_html, output = arquivo_pdf, wait = 2, timeout = 120,
                         options = list(printBackground = TRUE, preferCSSPageSize = TRUE))
  invisible(arquivo_pdf)
}
