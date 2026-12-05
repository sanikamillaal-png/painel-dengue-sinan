# Painel de Monitoramento de Dengue — Região de Saúde Norte (DF)

Painel interativo em **R Shiny** para a vigilância da dengue a partir das bases do **SINAN** (Sistema de Informação de Agravos de Notificação). Foi desenvolvido na **Sala de Situação de Saúde da Região de Saúde Norte do Distrito Federal** (NVEPI/DIRAPS – SES-DF), no âmbito da Residência Multiprofissional em Vigilância em Saúde (UnB).

> ⚠️ **Este repositório não contém dados de pacientes.** As bases do SINAN (`.dbf`) têm dados pessoais e são protegidas pela LGPD (Lei nº 13.709/2018). Para usar o painel, cada equipe coloca as próprias bases na pasta `dados_historicos/` (ver [Como replicar](#como-replicar)).

---

## Para que serve

O painel transforma o arquivo exportado do SINAN em informação para a tomada de decisão, sem que a equipe precise montar tabelas à mão toda semana. Ele responde a perguntas do dia a dia da vigilância:

- Quantos casos prováveis, graves e óbitos temos? Em que semana epidemiológica?
- Que notificações estão **pendentes** de encerramento ou investigação?
- Em qual **UBS/GSAP** de referência está cada caso?
- A situação atual está **dentro do esperado** ou acima do canal endêmico?
- Em que **estágio do Plano de Contingência** estamos e como andam as ações?

## Magnitude

| Item | Valor |
|---|---|
| Código | cerca de 3.100 linhas de R (`app.R` com 2.634 linhas) |
| Abas | 13 |
| Série histórica suportada | 2007 até o ano atual (um `.dbf` do SINAN por ano) |
| Território | 5 Regiões Administrativas (Planaltina, Arapoanga, Sobradinho, Sobradinho II e Fercal), 36 UBS e seus GSAP |
| Saídas | Painel interativo, mapa, tabelas exportáveis e **boletim epidemiológico em PDF** |

## Abas do painel

| Aba | O que mostra |
|---|---|
| **Visão Geral** | Indicadores-resumo: notificações, casos prováveis, casos com sinais de alarme ou graves, óbitos e pendências |
| **Perfil Epidemiológico** | Distribuição por sexo, raça/cor, faixa etária, gestantes e gravidade por idade |
| **Desfechos** | Classificação final, critério de confirmação e evolução |
| **Pendências** | Lista das notificações em aberto, com registro de encaminhamentos feitos pela equipe |
| **Território (UBS/GSAP)** | Casos por UBS e GSAP de referência |
| **Incidência (Boxplot por mês)** | Distribuição mensal da incidência por 100 mil habitantes, por RA |
| **Sorotipo** | Sorotipos identificados (DENV-1 a DENV-4) |
| **Qualidade dos dados** | Completitude dos campos essenciais da ficha |
| **Mapa** | Mapa interativo (Leaflet) dos casos e das UBS |
| **Plano de Ação** | Ações do Plano de Contingência (5W2H) com status calculado automaticamente |
| **Indicadores operacionais** | Atendimentos por dengue (InfoSaúde) e indicadores de acionamento do plano |
| **Série histórica** | Casos prováveis por semana epidemiológica desde 2023 |
| **Diagrama de Controle** | Canal endêmico dos últimos 10 anos com o ano atual sobreposto |

## Como foi pensado (lógica)

```
 SINAN (.dbf / .zip)          Planilhas de apoio (.xlsx/.csv)
        │                                │
        ▼                                ▼
 1. Leitura + cache (.rds)     2. UBS, território, CNES, plano, indicadores
        │                                │
        └──────────────┬─────────────────┘
                       ▼
     3. Limpeza e classificação (casos prováveis, graves, óbitos)
                       ▼
     4. Territorialização (endereço → UBS → GSAP)
                       ▼
     5. Cálculos (incidência, canal endêmico, pendências, status do plano)
                       ▼
     6. Painel Shiny (13 abas)  +  Boletim em PDF
```

**1. Leitura com cache.** O painel lê todos os `.dbf` (ou `.zip`) da pasta `dados_historicos/`. Se o mesmo ano foi baixado mais de uma vez, ele mantém o download mais recente. O resultado processado fica em `cache/` (arquivo `.rds`). Na próxima abertura, os `.dbf` só são lidos de novo se algum arquivo tiver mudado (o painel compara nome, tamanho e data de cada arquivo). Isso deixa a abertura muito mais rápida.

**2. Configuração em um só lugar.** O topo do `app.R` tem um bloco `CONFIGURAÇÃO` com as pastas, os nomes das planilhas, o ano da incidência e a distância máxima para territorialização. Para adaptar a outra região, quase tudo se ajusta ali. As planilhas são procuradas **pelo nome** (inclusive em subpastas), sem caminho fixo de computador.

**3. Classificação dos casos.** O painel segue a codificação da ficha do SINAN e o Guia de Vigilância em Saúde (Brasil, 2023):

- **Caso provável:** toda notificação exceto as descartadas (`CLASSI_FIN = 5`).
- **Dengue com sinais de alarme ou grave:** `CLASSI_FIN = 11` ou `12`.
- **Óbito pelo agravo:** `EVOLUCAO = 2`. Óbitos em investigação (`EVOLUCAO = 4`) aparecem à parte.

**4. Territorialização.** Cada notificação é ligada a uma UBS de referência em duas etapas:

1. **Pelo endereço.** A planilha `territorio_ubs.xlsx` tem regras (expressões regulares) montadas a partir da planilha oficial de territorialização das equipes. As regras são testadas de cima para baixo e a primeira que bater define a UBS.
2. **Pela coordenada.** Se o endereço não bater com nenhuma regra, o painel usa a coordenada da residência registrada no SINAN (`ID_GEO1`/`ID_GEO2`). Ele escolhe a UBS mais próxima **da mesma RA**, até `DIST_MAX_KM` (5 km). A distância é calculada pela fórmula de Haversine.

**5. Cálculos.**

- **Incidência mensal por RA** = (casos prováveis no mês ÷ população estimada) × 100.000. População da Região Norte por projeção InfoSaúde/IPEDF. Planaltina e Arapoanga foram separadas pela proporção da PDAD 2024 (71,3% e 28,7%).
- **Diagrama de controle (canal endêmico)**, por semana epidemiológica, usando os anos anteriores como linha de base:
  - centro = **mediana**; faixa de normalidade = **Q1 a Q3**;
  - **LSC** = mediana + 1,5 × (Q3 − Q1); **LIC** = mediana − 1,5 × (Q3 − Q1), nunca abaixo de zero.
  - Os anos epidêmicos (2019, 2020, 2022, 2023 e 2024) são **retirados da linha de base** para não inflar o esperado.
  - Leitura: entre Q1 e Q3 = esperado; entre Q3 e LSC = alerta; acima do LSC por 2 ou mais semanas seguidas = situação epidêmica.
  - Método baseado em Bortman (1999) e no critério de valores extremos de Tukey (1977).
- **Status do Plano de Ação:** calculado automaticamente a partir do estágio atual do plano (Preparação → Crise) e dos prazos de cada ação. Ações com prazo vencido viram "Atrasada", ações de estágios ainda não ativados ficam "Aguardando ativação", e assim por diante.

**6. Boletim em PDF.** O arquivo `boletim_dengue.R` monta um boletim epidemiológico em HTML com os mesmos números do painel e converte em PDF usando o Chrome ou o Edge do computador (pacote `pagedown`).

## Estrutura do repositório

```
painel-dengue-sinan/
├── app.R                      # painel (UI + servidor)
├── boletim_dengue.R           # geração do boletim em PDF
├── identificar_anos_dbf.R     # utilitário: descobre o ano de cada .dbf baixado do SINAN
├── painel_dengue.Rproj
├── www/                       # logos
├── modelos/                   # planilhas de apoio (estrutura para preencher)
│   ├── ubs_gsap_coordenadas.xlsx
│   ├── territorio_ubs.xlsx
│   ├── plano_acao_arboviroses.xlsx
│   └── MODELO_BANCO_INDICADORES_DENGUE.xlsx
└── dados_historicos/          # (vazia) onde ficam os .dbf do SINAN — não vai para o GitHub
```

## Como replicar

1. **Instale o R e o RStudio** e, no Console, os pacotes:

   ```r
   install.packages(c("shiny","dplyr","ggplot2","bslib","DT","tidyr","stringr","lubridate",
                      "data.table","stringi","readxl","foreign","leaflet","leaflet.extras",
                      "shinydashboard","jsonlite","htmltools","pagedown"))
   ```

2. **Baixe as bases do SINAN** (dengue, arquivos `DENGON*.dbf`) e coloque na pasta `dados_historicos/`. Se não souber de que ano é cada arquivo, rode o `identificar_anos_dbf.R`.

3. **Adapte as planilhas da pasta `modelos/`** ao seu território: UBS e coordenadas, regras de endereço, plano de ação e, se tiver, os atendimentos semanais por dengue.

4. **Ajuste o bloco `CONFIGURAÇÃO`** no topo do `app.R`. Para outra região, troque também a tabela `pop_norte` (população por RA) e o vetor `RA_PAINEL`.

5. Abra o `painel_dengue.Rproj`, depois o `app.R`, e clique em **Run App**.

Apenas a base do SINAN é obrigatória. Sem as planilhas de apoio, o painel abre normalmente: as abas que dependem delas ficam vazias ou mostram "Não localizada".

## Referências

- BRASIL. Ministério da Saúde. *Guia de Vigilância em Saúde*. 6. ed. Brasília: MS, 2023.
- BRASIL. Ministério da Saúde. *Diretrizes nacionais para prevenção e controle de epidemias de dengue*. Brasília: MS, 2009.
- BORTMAN, M. Elaboración de corredores o canales endémicos mediante planillas de cálculo. *Rev Panam Salud Publica*, v. 5, n. 1, p. 1-8, 1999.
- TUKEY, J. W. *Exploratory Data Analysis*. Reading: Addison-Wesley, 1977.
- DISTRITO FEDERAL. SES-DF. *Plano de Contingência para Respostas às Emergências em Saúde Pública por Dengue, Chikungunya e Zika*. Brasília, 2024.

## Autoria

**Kamilla Araújo Leite** — Sanitarista, Residência Multiprofissional em Vigilância em Saúde (UnB/FS).
Sala de Situação de Saúde da Região de Saúde Norte — NVEPI/DIRAPS, SES-DF.

Uma primeira versão deste painel foi elaborada por:

- **Luiza Sousa da Silva** — Médica veterinária, especialista em Vigilância em Saúde (UnB/HUB)
- **Bianca Mayra de Moraes Alves Fragoso** — Enfermeira, especialista em Vigilância em Saúde (UnB/HUB)
