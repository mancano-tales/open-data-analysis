# ==============================================================================
# SCRIPT: 041H_Tese_Decil_Lines_Censo.R
#
# Versao TESE do 041C/041D: taxa de acesso ao ES (ens_sup, 18-24) por decil de
# renda domiciliar per capita + media nacional, 1992-2025, com IC 95% e
# diamantes de validacao censitaria (2000, 2010, 2022; 1991 fica fora do eixo).
# Rodar por idioma: FIG_IDIOMA=pt (padrao) ou FIG_IDIOMA=en.
#
# Diferencas vs 041C/041D:
#   - Splice de fonte alinhado a serie de referencia validada (Apendice B.4)
#     e ao 245D: PNAD Anual 1992-2015, PNADC 2016-2024 (041C/D usavam
#     2011/2012). Fonte unica por ano — sem dupla contagem no overlap.
#   - IC da PNAD Anual (1992-2015) e PNADC (2016+): escore de Wilson baseado na
#     variancia do desenho amostral complexo via survey::svydesign(ids=~upa,
#     strata=~estrato, weights=~peso, nest=TRUE) + svyby(..., svymean), com
#     n_eff = p(1 - p) / se^2 (e fallback explicito para n_kish em p = 0 ou 1).
#     Na PNAD Anual, estrato/upa vem do parquet harmonizado (V4617/V4618
#     oficiais em 2001-2015; UPA reconstruida em 1992-1999, validada em
#     240C_Tese_DEFF_PNAD_Anual.R). Substitui o DEFF fixo = 2.0 (issue #45).
#     O cache da PNADC NAO recebe filtro de rural Norte: a serie de referencia
#     retem o rural Norte na PNADC (codebook B.3; D03 vale so para PNAD
#     2004-2015). Com isso o merge das variaveis de desenho fecha exato.
#   - Linhas/pontos NAO atravessam anos sem pesquisa (2000, 2010 censitarios;
#     2020-21 excluidos por D11): segmentos quebrados por serie.
#   - Todas as 10 series coloridas com a paleta de decis do 245D
#     (RdBu[-6]: D1 = vermelho-escuro -> D10 = navy); nacional = verde Okabe.
#   - Governos: underline cinza + incumbente abreviado (padrao 245D), sem
#     caixas coloridas. Sem titulo/caption na imagem (WRITING-STYLE 13.1).
#   - DUAS variantes de geometria salvas em graphs/ para comparacao:
#       A = linhas quebradas + pontos + ribbons cinza
#       B = so pontos com IC colorido (pointrange, estilo dotplot 042C)
#     Promocao via finalizar_figura() apenas da escolhida (VARIANTE_FINAL).
#
# DECISOES: D02 (renda > 0), D03 (rural Norte PNAD 2004-2015), D08/D18 (decil
#           por ano x fonte, pre-computado no parquet), D11 (sem 2020-21),
#           D19 (ens_sup = acesso acumulado), D21-B/D26/D27 (Censo 1991 proxy).
# FONTES:   output/Microdados_Jovens_18_24_1992_2025.parquet
#           output/Censo_Pontos_Validacao_1991_2000_2010.parquet
#           5-data/pnadc_consolidado_2012_2025_interview1.rds (upa, estrato)
# VER TAMBEM: 041C/041D (rascunhos), 245D_Tese (composicao, mesma paleta),
#             042C_Tese (deltas por governo). ESTILO: utils/plot_theme.R
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(Hmisc)
  library(ggplot2)
  library(scales)
  library(here)
  library(survey)
  library(RColorBrewer)
  library(patchwork) # composicao com a faixa de governos (banner_governos)
})
source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())
options(scipen = 999, survey.lonely.psu = "adjust")

# ── CONFIGURACAO ──────────────────────────────────────────────────────────────
# Promocao para 6-images-tables/final/: NULL enquanto se compara; depois "A"
# (linhas + pontos) ou "B" (pointrange) para gerar o bundle da escolhida.
# Promovido 2026-09-03: diamantes do Censo 2022 incluidos (validado -- ver
# docs/audits/2026-09-03_Auditoria_Ingestao_Censo_2022.md e
# docs/harmonization_decisions.md D12).
VARIANTE_FINAL <- "A"

BASE_DIR <- here::here("data-raw", "harmonizing-br-data")
PARQUET_PNAD <- file.path(BASE_DIR, "output", "Microdados_Jovens_18_24_1992_2025.parquet")
PARQUET_CENSO <- file.path(BASE_DIR, "output", "Censo_Pontos_Validacao_1991_2022.parquet")
CACHED_PNADC <- here::here("data-raw", "pnadc_consolidado_2012_2025_interview1.rds")
if (!file.exists(CACHED_PNADC)) {
  stop("Cache PNADC nao encontrado em data-raw/. Rode antes: ",
       "shared-pipeline/pnadc/000_PNADC_Download_Consolidate.R", call. = FALSE)
}
SCRIPT_PATH <- here::here("posts", "decil-acesso-serie-historica", "plot.R")
# IDIOMA (2026-10-21, mesmo esquema do 097D): FIG_IDIOMA=pt (padrao) ou en.
# Muda o texto interno da figura, a legenda/nota e a pasta de promocao.
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
FIG_LABEL <- paste0("decil-acesso-serie-historica", if (IDIOMA == "pt") "-pt" else "")

ANO_SPLICE <- 2015L # PNAD Anual ate ANO_SPLICE; PNADC a partir de ANO_SPLICE+1
Z95 <- qnorm(0.975)

# ── PALETA — mesma codificacao de decis do 245D (RdBu[-6]) ───────────────────
# Divergente calibrada: D1 = vermelho-escuro (#67001F) -> D10 = navy (#053061).
# Healy (cap. 8): divergente quando os extremos tem identidade semantica
# distinta (baixa vs alta renda); consistencia de encoding com a figura de
# composicao por decil (245D) do mesmo capitulo.
LEVELS_SERIE <- c(paste0("D", 10:1), "National Average")

COR_SERIE <- c(
  setNames(RColorBrewer::brewer.pal(11, "RdBu")[-6], paste0("D", 1:10)),
  "National Average" = "#009E73" # verde Okabe
)

LBL_SERIE <- c(
  "D10" = "D10: top 10%", "D9" = "D9: 80–90%", "D8" = "D8: 70–80%",
  "D7" = "D7: 60–70%", "D6" = "D6: 50–60%", "D5" = "D5: 40–50%",
  "D4" = "D4: 30–40%", "D3" = "D3: 20–30%", "D2" = "D2: 10–20%",
  "D1" = "D1: bottom 10%", "National Average" = "National access rate"
)
if (IDIOMA == "pt") {
  LBL_SERIE[c("D10", "D1", "National Average")] <- c(
    "D10: 10% mais ricos", "D1: 10% mais pobres", "Taxa nacional de acesso"
  )
}
Y_LAB <- if (IDIOMA == "pt") "Taxa de acesso (%)" else "Access rate (%)"

# Tipo de linha de cada serie, usado tambem na legenda: ate 2026-10-21 o
# override.aes forcava "solid" em todas as chaves, e a taxa nacional aparecia
# continua na legenda mas tracejada no painel.
LTY_SERIE <- setNames(rep("solid", 11), LEVELS_SERIE)
LTY_SERIE["National Average"] <- "longdash"
# NOTA TERMINOLOGICA (decisao 2026-07-04): "National access rate", nao "Net
# enrollment rate" — a serie nacional e ens_sup (ja ingressou alguma vez,
# acesso acumulado, D19), nao matricula corrente. "Net enrollment rate" so
# caberia numa versao com ens_sup_a (cf. 041F).

# Hierarquia de espessura (variante A): extremos + nacional mais grossos
LWT_SERIE <- setNames(rep(0.5, 11), LEVELS_SERIE)
LWT_SERIE[c("D10", "D1")] <- 1.1
LWT_SERIE["National Average"] <- 1.3

# ── GOVERNOS — incumbente abreviado + underline (padrao 245D) ─────────────────
GOVERNOS <- data.frame(
  nome = c(
    "Itamar", "FHC I", "FHC II", "Lula I", "Lula II",
    "Dilma I", "Dilma II", "Temer", "Bolsonaro", "Lula III"
  ),
  # Numerais de mandato explicitos (2026-07-06): a versao anterior repetia
  # "FHC"/"Lula" sem distinguir I de II -- a 8pt/retrato ha folga para o
  # numeral por extenso em todos os periodos, exceto Dilma II (curto,
  # 2015-2016.5), que mantem a abreviacao "D. II".
  label_gov = c(
    "Itamar", "FHC I", "FHC II", "Lula I", "Lula II", "Dilma I",
    "D. II", "Temer", "Bolsonaro", "Lula III"
  ),
  ini = c(1992L, 1995L, 1999L, 2003L, 2007L, 2011L, 2015L, 2016L, 2019L, 2023L),
  fim = c(1994L, 1998L, 2002L, 2006L, 2010L, 2014L, 2016L, 2018L, 2022L, 2026L),
  stringsAsFactors = FALSE
)
GOVERNOS$xband_min <- GOVERNOS$ini - 0.5
GOVERNOS$xband_max <- GOVERNOS$fim + 0.5
GOVERNOS$xband_max[GOVERNOS$nome == "Dilma II"] <- 2016.5
GOVERNOS$xband_min[GOVERNOS$nome == "Temer"] <- 2016.5
gov_trans <- c(1994.5, 1998.5, 2002.5, 2006.5, 2010.5, 2014.5, 2016.5, 2018.5, 2022.5)

# ── IC de Wilson baseado na variancia do desenho amostral complexo ─────────────
# Para 0 < p < 1 e se > 0, usa n_eff = p(1 - p) / se^2 (tamanho efetivo exato
# implicito pela linearizacao de Taylor sob estrato + UPA, sem assumir DEFF).
# Para celulas de fronteira (p == 0, p == 1 ou se <= 0), aplica fallback
# explicito para n_kish = (sum w)^2 / sum w^2, evitando [0, 0] ou NaN.
wilson_desenho <- function(p, se, n_kish, z = Z95) {
  n_eff <- ifelse(p > 0 & p < 1 & se > 0, (p * (1 - p)) / (se^2), n_kish)
  n_eff <- pmax(n_eff, 1)
  denom <- 1 + z^2 / n_eff
  centro <- (p + z^2 / (2 * n_eff)) / denom
  meia <- (z / denom) * sqrt(p * (1 - p) / n_eff + z^2 / (4 * n_eff^2))
  list(lower = pmax(centro - meia, 0) * 100, upper = pmin(centro + meia, 1) * 100)
}

estimar_ano_desenho <- function(df_yr, yr) {
  des <- svydesign(
    ids = ~upa, strata = ~estrato, weights = ~peso,
    data = df_yr, nest = TRUE
  )
  p_dec <- svyby(~ens_sup, ~decil_num, des, svymean, na.rm = TRUE)
  p_nac <- svymean(~ens_sup, des, na.rm = TRUE)
  kish_dec <- df_yr |>
    group_by(decil_num) |>
    summarise(n_kish = sum(peso)^2 / sum(peso^2), .groups = "drop")
  n_kish_nac <- sum(df_yr$peso)^2 / sum(df_yr$peso^2)
  dec_df <- data.frame(
    ano = yr,
    decil_num = as.integer(as.character(p_dec$decil_num)),
    p = as.numeric(p_dec$ens_sup),
    se = as.numeric(p_dec$se)
  ) |>
    left_join(kish_dec, by = "decil_num")
  ic_dec <- wilson_desenho(dec_df$p, dec_df$se, dec_df$n_kish)
  p_n <- as.numeric(p_nac)
  se_n <- as.numeric(SE(p_nac))
  ic_nac <- wilson_desenho(p_n, se_n, n_kish_nac)
  list(
    dec = data.frame(
      ano = dec_df$ano, decil_num = dec_df$decil_num,
      prop = dec_df$p * 100, lower = ic_dec$lower, upper = ic_dec$upper
    ),
    nac = data.frame(
      ano = yr, prop = p_n * 100, lower = ic_nac$lower, upper = ic_nac$upper
    )
  )
}

# ==============================================================================
# 1. PNAD ANUAL (1992-2015) — desenho complexo (estrato e UPA do parquet)
# ==============================================================================
cat("Carregando parquet (jovens 18-24)...\n")
pnad_all <- arrow::read_parquet(
  PARQUET_PNAD,
  col_select = c(
    "ano", "fonte", "idade", "peso", "renda_dom_pcta",
    "ens_sup", "decil", "estrato", "upa"
  )
) |>
  filter(
    # Fonte unica por ano (overlap 2012-2015 nas duas fontes, codebook B.3):
    # PNAD Anual ate 2015, PNADC de 2016 em diante — splice da serie de
    # referencia validada no Apendice B.4 e da figura-irma 245D.
    !(fonte == "PNAD Contínua" & ano <= ANO_SPLICE),
    !is.na(decil), !is.na(ens_sup), !is.na(peso), peso > 0
  ) |>
  mutate(decil_num = as.integer(decil))

pnad_anual <- pnad_all |> filter(fonte == "PNAD Anual")
pnad_cont <- pnad_all |> filter(fonte == "PNAD Contínua") |> select(-estrato, -upa)
if (any(is.na(pnad_anual$upa)) || any(is.na(pnad_anual$estrato))) {
  stop("PNAD Anual contem NAs em estrato/upa no parquet harmonizado.")
}
cat(sprintf(
  "  PNAD Anual: %d anos | PNADC: %d anos\n",
  length(unique(pnad_anual$ano)), length(unique(pnad_cont$ano))
))

cat("Processando PNAD Anual (desenho complexo + Wilson)...\n")
anual_results <- lapply(sort(unique(pnad_anual$ano)), function(yr) {
  estimar_ano_desenho(filter(pnad_anual, ano == yr), yr)
})
df_dec_anual <- bind_rows(lapply(anual_results, `[[`, "dec"))
df_nac_anual <- bind_rows(lapply(anual_results, `[[`, "nac"))

# ==============================================================================
# 2. PNADC (2016-2024) — desenho complexo exato (upa, estrato)
# ==============================================================================
cat("Carregando cache PNADC (variaveis de desenho)...\n")
if (!file.exists(CACHED_PNADC)) stop("Cache PNADC nao encontrado: ", CACHED_PNADC)
raw_pnadc <- readRDS(CACHED_PNADC)
names(raw_pnadc) <- tolower(names(raw_pnadc))

# NAO excluir rural Norte do cache: a serie de referencia retem o rural Norte
# na PNADC (codebook B.3); D03 aplica-se apenas a PNAD Anual 2004-2015 e ja
# esta embutida no parquet. Excluir aqui (como fazia o 041D) quebra o merge.
raw_pnadc_f <- raw_pnadc |>
  filter(
    !is.na(peso), peso > 0, !is.na(renda_dom_pcta), renda_dom_pcta > 0,
    idade >= 18L, idade <= 24L, !is.na(ens_sup),
    ano > ANO_SPLICE
  )

cat("Merge das variaveis de desenho (chave + indexador de ocorrencia)...\n")
pnad_cont_p <- pnad_cont |>
  group_by(ano, idade, peso, renda_dom_pcta, ens_sup) |>
  mutate(occ = row_number()) |>
  ungroup()
raw_pnadc_p <- raw_pnadc_f |>
  select(ano, idade, peso, renda_dom_pcta, ens_sup, estrato, upa) |>
  group_by(ano, idade, peso, renda_dom_pcta, ens_sup) |>
  mutate(occ = row_number()) |>
  ungroup()

pnadc_d <- inner_join(pnad_cont_p, raw_pnadc_p,
  by = c("ano", "idade", "peso", "renda_dom_pcta", "ens_sup", "occ")
) |>
  select(-occ)

# Merge parcial silencioso enviesaria os SEs — abortar, nao avisar
if (nrow(pnadc_d) != nrow(pnad_cont)) {
  stop(sprintf(
    "Mismatch no merge das variaveis de desenho: esperado %d, obtido %d.",
    nrow(pnad_cont), nrow(pnadc_d)
  ))
}
cat(sprintf(
  "  Merge exato: %s linhas\n",
  format(nrow(pnadc_d), big.mark = ".", decimal.mark = ",")
))

cat("Calculando SE com desenho complexo + Wilson por ano (PNADC)...\n")
pnadc_results <- lapply(sort(unique(pnadc_d$ano)), function(yr) {
  estimar_ano_desenho(filter(pnadc_d, ano == yr), yr)
})
df_dec_pnadc <- bind_rows(lapply(pnadc_results, `[[`, "dec"))
df_nac_pnadc <- bind_rows(lapply(pnadc_results, `[[`, "nac"))

# ==============================================================================
# 3. CONSOLIDAR + SEGMENTOS (quebra nos anos sem pesquisa)
# ==============================================================================
df_dec <- bind_rows(
  df_dec_anual |> select(ano, decil_num, prop, lower, upper),
  df_dec_pnadc
) |>
  mutate(serie = factor(paste0("D", decil_num), levels = LEVELS_SERIE))

df_nac <- bind_rows(
  df_nac_anual |> select(ano, prop, lower, upper),
  df_nac_pnadc
) |>
  mutate(serie = factor("National Average", levels = LEVELS_SERIE))

# Segmento: dentro de cada serie, novo grupo a cada salto > 1 ano.
# Nenhuma linha ou ribbon deve atravessar 2000, 2010 ou 2020-21.
add_seg <- function(df) {
  df |>
    group_by(serie) |>
    arrange(ano, .by_group = TRUE) |>
    mutate(seg = cumsum(c(1L, as.integer(diff(ano) > 1L)))) |>
    ungroup()
}
df_dec <- add_seg(df_dec)
df_nac <- add_seg(df_nac)

anos_disp <- sort(unique(df_dec$ano))
max_ano <- max(anos_disp)
cat(sprintf(
  "Anos com dados: %d a %d (%d anos; gaps: %s)\n",
  min(anos_disp), max_ano, length(anos_disp),
  paste(setdiff(seq(min(anos_disp), max_ano), anos_disp), collapse = ", ")
))

# Sanidade vs benchmarks da serie de referencia (ens_sup 18-24)
chk <- df_dec |> filter(ano == 2024L, decil_num %in% c(1L, 10L))
cat(sprintf(
  "Sanidade 2024: D1 = %.1f%% (ref ~9.6) | D10 = %.1f%% (ref ~72.7) | Nac = %.1f%% (ref ~28.5)\n",
  chk$prop[chk$decil_num == 1L], chk$prop[chk$decil_num == 10L],
  df_nac$prop[df_nac$ano == 2024L]
))
cat("IC Wilson baseado no desenho, D1 anos 1990 (estritamente > 0 quando p > 0):\n")
print(df_dec |> filter(decil_num == 1L, ano <= 1999L) |>
  transmute(ano,
    prop = round(prop, 2), lower = round(lower, 2),
    upper = round(upper, 2)
  ), n = Inf)

# Filtrar GOVERNOS ao intervalo de dados
GOVERNOS <- GOVERNOS[GOVERNOS$ini <= max_ano, ]
GOVERNOS$xband_max[nrow(GOVERNOS)] <- pmin(
  GOVERNOS$xband_max[nrow(GOVERNOS)],
  max_ano + 0.5
)
gov_trans <- gov_trans[gov_trans <= max_ano + 0.5]

# ==============================================================================
# 4. PONTOS DE VALIDACAO CENSITARIA
# ==============================================================================
cat("Carregando pontos censitarios...\n")
# O parquet traz tambem 1991 (so decis, D26/D27), fora do periodo mostrado.
# Antes o ggplot descartava esses pontos em silencio pelo limite do eixo;
# agora o recorte e explicito.
censo_all <- arrow::read_parquet(PARQUET_CENSO) |>
  filter(ano >= min(anos_disp), ano <= max_ano)
stopifnot(setequal(unique(censo_all$ano), c(2000L, 2010L, 2022L)))
censo_dec <- censo_all |>
  filter(decil > 0L) |>
  mutate(serie = factor(paste0("D", as.integer(decil)), levels = LEVELS_SERIE))
censo_nac <- censo_all |>
  filter(decil == 0L) |>
  mutate(serie = factor("National Average", levels = LEVELS_SERIE))

# ==============================================================================
# 5. ELEMENTOS COMUNS AS DUAS VARIANTES
# ==============================================================================
camadas_comuns <- function() {
  list(
    # FAIXA DE GOVERNOS: saiu daqui em 2026-08-09. Antes era desenhada DENTRO
    # do painel (geom_segment em y=103, geom_text em y=106, com o ylim
    # esticado ate 108 para abrir espaco). Agora vem de banner_governos() do
    # plot_theme.R — o mesmo codigo da 097D —, composto POR CIMA com patchwork.
    # Dois defeitos morrem com isso: as verticais tracejadas nao alcancam mais
    # os rotulos (a faixa esta fora do painel), e os tracos deixam de se
    # encostar (o banner recua 0.08 ano de cada lado, em vez de ir de
    # ini-0.5 a fim+0.5, que fazia segmentos vizinhos colidirem e produzia a
    # linha quase-continua com falhas de antialiasing que o autor apontou).
    # As verticais de transicao seguem no painel, agora sem nada para cortar E
    # ancoradas nos MESMOS anos das fronteiras do banner. Antes vinham do vetor
    # `gov_trans` local, em meios-anos (1994.5, 1998.5, ...), enquanto o banner
    # usa anos inteiros: a linha caia meio ano ao lado da emenda entre os
    # mandatos em vez de sobre ela. Apontado pelo autor em 2026-08-09.
    linhas_transicao_gov(),
    # Diamantes censitarios (1991, 2000, 2010) — 2000/2010 preenchem os gaps
    geom_point(
      data = censo_dec,
      aes(x = ano, y = prop, fill = serie),
      shape = 23, colour = "white", size = 2.4, stroke = 0.55
    ),
    geom_point(
      data = censo_nac,
      aes(x = ano, y = prop, fill = serie),
      shape = 23, colour = "white", size = 4.2, stroke = 0.9
    ),
    scale_colour_manual(
      values = COR_SERIE, labels = LBL_SERIE, name = NULL,
      guide = guide_legend(
        # Em PT os rotulos dos extremos sao mais longos e a fila de 6 itens
        # estourava a largura (2026-10-21): 3 filas de 4.
        nrow = if (IDIOMA == "pt") 3 else 2, byrow = TRUE, order = 1,
        override.aes = list(
          linewidth = 1.1,
          linetype = unname(LTY_SERIE)
        )
      )
    ),
    scale_fill_manual(values = COR_SERIE, guide = "none"),
    # Grade de anos padronizada (WRITING-STYLE.md Sec 13.8) em vez da grade
    # manual seq(1992, 2024, 4) usada ate 2026-07-06
    scale_x_anos_tese(
      anos = anos_disp,
      expand = expansion(add = c(1.0, 0.8))
    ),
    scale_y_continuous(
      breaks = seq(0, 100, 10),
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0.01, 0.01))
    ),
    # ylim volta a 0-100: o headroom ate 108 existia so para caber a faixa de
    # governos dentro do painel, e a faixa agora e um grafico separado.
    coord_cartesian(ylim = c(0, 100), clip = "off"),
    labs(x = NULL, y = Y_LAB),
    theme(
      # LEGENDA ABAIXO DO PAINEL (decisao do autor, 2026-08-03).
      #
      # Historico: ate aqui a legenda ficava DENTRO do painel, no canto
      # superior esquerdo, sob o argumento de que aquele quadrante era espaco
      # em branco (so o D10 passa de ~45% antes de 2000) e de que uma legenda
      # externa a direita custaria ~18% da largura util. Os dois pontos eram
      # verdadeiros em 2026-07-06, mas a premissa do "espaco em branco" nao
      # era: a caixa cobria o trecho 1992-1999 da serie D9 (41-51%) e o
      # diamante censitario de 2000 do D9, ou seja, escondia dado, nao fundo.
      # O alpha = 0.75 do fundo atenuava, mas nao resolvia.
      #
      # Solucao adotada: legenda horizontal em DUAS LINHAS sob o eixo x. Nao
      # custa largura nenhuma (ao contrario da legenda a direita, que era o
      # motivo original de coloca-la dentro) e libera 100% do painel. O custo
      # e vertical (~0,5in), compensado com folga pelo aumento de ALTURA na
      # chamada de promocao, de modo que a area de plotagem cresce em vez de
      # encolher.
      legend.position        = "bottom",
      legend.justification   = "center",
      legend.background      = element_blank(),
      legend.box.margin      = margin(t = -2, r = 0, b = 0, l = 0),
      legend.margin          = margin(2, 2, 0, 2),
      # 7pt / chave 0.42cm: a 7.5pt e 0.50cm os seis itens da primeira fila
      # estouravam por alguns milimetros a largura do texto e o "D5: 40-50%"
      # saia cortado na borda direita.
      legend.text            = element_text(size = 7, family = THESIS_FONT),
      legend.key.height      = unit(0.28, "cm"),
      legend.key.width       = unit(if (IDIOMA == "pt") 0.8 else 0.42, "cm"), # 0.8: o tracejado da taxa nacional aparece na chave
      legend.key             = element_blank(),
      legend.spacing.x       = unit(0.05, "cm"),
      axis.text.x            = element_text(angle = 45, hjust = 1, size = 8),
      panel.grid.major.x     = element_blank(),
      plot.margin            = margin(8, 8, 4, 8)
    )
  )
}

# ==============================================================================
# 6. VARIANTE A — linhas quebradas + pontos + ribbons cinza
# ==============================================================================
p_A <- ggplot() +
  # Ribbons de IC: cinza translucido uniforme (10 ribbons coloridos sobre-
  # postos viram poluicao; o cinza comunica incerteza sem competir com a cor)
  geom_ribbon(
    data = df_dec,
    aes(
      x = ano, ymin = lower, ymax = upper,
      group = interaction(serie, seg)
    ),
    fill = "grey82", alpha = 0.4, inherit.aes = FALSE
  ) +
  geom_ribbon(
    data = df_nac,
    aes(
      x = ano, ymin = lower, ymax = upper,
      group = interaction(serie, seg)
    ),
    fill = "grey82", alpha = 0.4, inherit.aes = FALSE
  ) +
  # Linhas quebradas nos gaps + ponto em cada ano observado
  geom_line(
    data = df_dec,
    aes(
      x = ano, y = prop, colour = serie, linewidth = serie,
      group = interaction(serie, seg)
    )
  ) +
  geom_line(
    data = df_nac,
    aes(
      x = ano, y = prop, colour = serie, linewidth = serie,
      group = interaction(serie, seg)
    ),
    linetype = "longdash"
  ) +
  geom_point(
    data = df_dec,
    aes(x = ano, y = prop, colour = serie),
    size = 0.7, show.legend = FALSE
  ) +
  geom_point(
    data = df_nac,
    aes(x = ano, y = prop, colour = serie),
    size = 0.9, show.legend = FALSE
  ) +
  scale_linewidth_manual(values = LWT_SERIE, guide = "none") +
  camadas_comuns()

# ==============================================================================
# 7. VARIANTE B — so pontos com IC colorido (estilo dotplot 042C)
# ==============================================================================
p_B <- ggplot() +
  geom_pointrange(
    data = df_dec,
    aes(
      x = ano, y = prop, ymin = lower, ymax = upper,
      colour = serie
    ),
    size = 0.16, linewidth = 0.45
  ) +
  geom_pointrange(
    data = df_nac,
    aes(
      x = ano, y = prop, ymin = lower, ymax = upper,
      colour = serie
    ),
    size = 0.22, linewidth = 0.55
  ) +
  camadas_comuns()

# ==============================================================================
# 8. SALVAR RASCUNHOS (graphs/) — comparacao A vs B
# ==============================================================================
# Decisao 2026-07-03: geometria de LINHAS (A) escolhida; B mantida no codigo
# como referencia, sem salvar. Formato RETRATO (decisao do autor 2026-07-06:
# nenhuma pagina paisagem no meio da tese) -- testado contra paisagem antes
# dessa decisao; corrigido o tamanho de fonte da faixa de governos e da
# legenda para a coluna de texto normal (ver comentarios em camadas_comuns()).
GERAR_B <- FALSE
cat("\nSalvando rascunho (A, retrato)...\n")
# Altura: com a legenda movida para baixo do painel (2026-08-03), a figura
# cresce ~0,6in para que a AREA DE PLOTAGEM fique maior do que era com a
# legenda por dentro — o objetivo da mudanca era ganhar painel, nao trocar
# oclusao por encolhimento.
ALTURA_FIG_2_1 <- 4.45

# Composicao com a faixa de governos por cima (padrao 097D, 2026-08-09). A
# escala x precisa ser a MESMA nos dois para que as colunas fiquem alinhadas —
# o patchwork casa as larguras dos paineis, nao os dominios.
escala_x_gov <- scale_x_anos_tese(
  anos = anos_disp,
  expand = expansion(add = c(1.0, 0.8))
)
p_banner <- banner_governos(fim_dados = max_ano, scale_x = escala_x_gov)
p_A <- p_banner / p_A + patchwork::plot_layout(heights = c(1, 11))

salvar_grafico(p_A,
  prefixo = paste0("041H_Tese_Decil_Lines_Censo_A_linhas_retrato_", IDIOMA),
  largura = LARGURA_TEXTO, altura = ALTURA_FIG_2_1, unidades = "in",
  formato = "pdf"
)
if (GERAR_B) {
  salvar_grafico(p_B,
    prefixo = "041H_Tese_Decil_Lines_Censo_B_pontos",
    largura = LARGURA_TEXTO, altura = ALTURA_ALTA, formato = "pdf"
  )
}

# ==============================================================================
# 9. PROMOCAO (apenas a variante escolhida; VARIANTE_FINAL = "A" ou "B")
# ==============================================================================
if (!is.null(VARIANTE_FINAL)) {
  stopifnot(VARIANTE_FINAL %in% c("A", "B"))
  p_final <- if (VARIANTE_FINAL == "A") p_A else p_B

  frase_geometria <- if (VARIANTE_FINAL == "A") {
    "Lines are interrupted in years without a comparable survey (1994, 2000, 2010, 2020--2021). "
  } else {
    "Shown as points with 95\\% confidence bars; years without a survey carry no point. "
  }

  # Fignote enxuta (WRITING-STYLE.md Sec 13.7, politica 2026-07-06): o
  # detalhe de decisoes de harmonizacao (D02, D03, D08, D11, D18, D19, D26,
  # D27) e dos metodos de IC migrou para a entrada da figura em
  # "Extended Figure Notes" (apendice), linkada via `apendice=` abaixo.
  nota_en <- paste0(
    "Each series is the share of 18--24-year-olds who have ever entered ",
    "tertiary education, by decile of per-capita household income and for ",
    "the population as a whole (green line). ", frase_geometria,
    "Shaded bands: design-based Wilson 95\\% CIs (strata and PSUs; ",
    "reconstructed PSUs in 1992--1999). Diamonds: census validation points."
  )
  nota_pt <- paste0(
    "Cada série é a proporção de jovens de 18 a 24 anos que já ingressaram ",
    "alguma vez na educação terciária, por decil de renda domiciliar per ",
    "capita; a linha verde tracejada é a taxa de toda a faixa etária. ",
    "Os trechos em branco são os anos sem PNAD na série: 1994 (a pesquisa não ",
    "foi realizada), 2000 e 2010 (anos de Censo Demográfico, sem PNAD) e ",
    "2020--2021 (PNAD Contínua do período da pandemia, excluída da série). ",
    "Os losangos são as mesmas taxas calculadas com a amostra dos Censos ",
    "Demográficos de 2000, 2010 e 2022, uma fonte independente da PNAD que ",
    "cobre dois desses vazios e serve de validação da série; o losango maior ",
    "é a taxa nacional. Faixas cinza: intervalos de confiança de 95\\% de ",
    "escore de Wilson calculados com a variância do desenho amostral complexo ",
    "(estratos e unidades primárias de amostragem) em ambas as pesquisas ",
    "(na PNAD Anual de 1992--1999, com unidades primárias reconstruídas a ",
    "partir do setor censitário e do município; de 2001 em diante, com as ",
    "variáveis oficiais do IBGE)."
  )
  nota <- if (IDIOMA == "pt") nota_pt else nota_en

  finalizar_figura(
    idioma = IDIOMA,
    plot = p_final,
    fig_label = FIG_LABEL,
    fig_cap = if (IDIOMA == "pt") {
      paste0(
        "Taxa de acesso à educação terciária por decil de renda, Brasil, 1992–",
        max_ano, "."
      )
    } else {
      paste0(
        "Tertiary education access rate by income decile, Brazil, 1992–",
        max_ano, "."
      )
    },
    nota = nota,
    apendice = "sec-fignote-decil-acesso-serie-historica",
    # fignote e bloco {=latex}: crase nao vira \texttt, por isso o \\texttt explicito
    fonte = if (IDIOMA == "pt") {
      paste0(
        "IBGE --- PNAD (1992--2015) e PNAD Contínua (2016--", max_ano,
        "), série harmonizada; Censos Demográficos de 2000, 2010 e 2022 ",
        "(via \\texttt{censobr})"
      )
    } else {
      paste0(
        "IBGE — PNAD (1992–2015) and PNAD Contínua (2016–",
        max_ano, "), harmonized series; Demographic Censuses 2000, 2010 ",
        "and 2022 (via \\texttt{censobr})"
      )
    },
    script_path = SCRIPT_PATH,
    largura = LARGURA_TEXTO,
    altura = ALTURA_FIG_2_1,
    unidades = "in"
  )
} else {
  cat(
    "\nVARIANTE_FINAL = NULL: rascunhos A e B salvos em graphs/;",
    "definir \"A\" ou \"B\" e rodar novamente para promover.\n"
  )
}

cat("\n═════ Script 041H_Tese_Decil_Lines_Censo concluido ═════\n")
