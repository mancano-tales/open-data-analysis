# ==============================================================================
# 050_Plot_Nicho_100pct_SEDAP.R
#
# Reproducao 100% SEDAP+ da figura de nicho de matriculas (Setor x Turno x Via de Acesso)
# para a serie historica COMPLETA de 15 anos (2010--2024).
#
# Elimina 100% qualquer dependencia dos microdados abertos antigos, consumindo
# diretamente o dataset derivado extraido via API do SEDAP+ (INEP/RNP):
#   5-data/INEP/derived/nicho_agregado_sedap_2010_2024.csv
#
# ==============================================================================

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(readr)
  library(scales)
  library(colorspace)
  library(patchwork)
})

source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())

# 1. Carregar Dados 100% SEDAP+ (2010–2024) -------------------------------------
csv_sedap <- here::here("data-raw", "INEP", "derived", "nicho_agregado_sedap_2010_2024.csv")

if (!file.exists(csv_sedap)) {
  stop("O arquivo 'nicho_agregado_sedap_2010_2024.csv' nao foi encontrado em data-raw/INEP/derived/. Rode antes shared-pipeline/sedap/020_Extrair_Nicho_2020_2024.R (Tier B: exige SEDAP_TOKEN).", call. = FALSE)
}

df_raw <- read_csv(csv_sedap, show_col_types = FALSE)

# Padronizar nomes de colunas e categorias
df_clean <- df_raw %>%
  rename(
    ANO = ano,
    Setor = setor,
    Grupo_Turno = turno,
    Subsidio_Tipo = via,
    QT_MATRICULAS = QT_MATRICULAS
  ) %>%
  filter(Setor %in% c("Publico", "Público", "Privado")) %>%
  mutate(
    Setor = ifelse(Setor %in% c("Publico", "Público"), "Público", "Privado"),
    Grupo_Turno = factor(Grupo_Turno, levels = c("Day", "Evening", "Distance"))
  )

prefixo <- "050_Plot_Nicho_100pct_SEDAP"

# 2. Grade HCL de 15 cores (Idêntica ao sistema de design 028) ------------------
base_hcl <- tibble::tribble(
  ~SetorSubsidio,    ~h0,  ~c0, ~l0,
  "Público|Open",    215,   32,  80,
  "Público|Cotas",   268,   70,  42,
  "Privado|Open",    100,   30,  84,
  "Privado|FIES",     35,   78,  62,
  "Privado|ProUni",  330,   78,  38
)

gerar_cor <- function(h0, c0, l0, turno) {
  dplyr::case_when(
    turno == "Day" ~ colorspace::hex(
      colorspace::polarLUV(L = pmin(l0 + (100 - l0) * 0.45, 95), C = c0 * 0.70, H = h0 + 22),
      fixup = TRUE
    ),
    turno == "Evening" ~ colorspace::hex(colorspace::polarLUV(L = l0, C = c0, H = h0), fixup = TRUE),
    turno == "Distance" ~ colorspace::hex(
      colorspace::polarLUV(L = pmax(l0 - l0 * 0.45, 15), C = pmin(c0 * 1.15, 95), H = h0 - 22),
      fixup = TRUE
    )
  )
}

grade_cores <- tidyr::expand_grid(base_hcl, Turno = c("Day", "Evening", "Distance")) %>%
  rowwise() %>%
  mutate(cor = gerar_cor(h0, c0, l0, Turno)) %>%
  ungroup() %>%
  mutate(
    Setor    = sub("\\|.*", "", SetorSubsidio),
    Subsidio = sub(".*\\|", "", SetorSubsidio),
    Perfil   = paste(SetorSubsidio, Turno, sep = "|")
  )

cores_15 <- setNames(grade_cores$cor, grade_cores$Perfil)

texto_contraste <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  lum <- 0.2126 * rgb[1, ] + 0.7152 * rgb[2, ] + 0.0722 * rgb[3, ]
  ifelse(lum > 0.55, "#222222", "white")
}
cor_texto_15 <- setNames(texto_contraste(grade_cores$cor), grade_cores$Perfil)

niveis_perfil <- c(
  "Público|Open|Day", "Público|Open|Evening", "Público|Open|Distance",
  "Público|Cotas|Day", "Público|Cotas|Evening", "Público|Cotas|Distance",
  "Privado|Open|Day", "Privado|Open|Evening", "Privado|Open|Distance",
  "Privado|FIES|Day", "Privado|FIES|Evening", "Privado|FIES|Distance",
  "Privado|ProUni|Day", "Privado|ProUni|Evening", "Privado|ProUni|Distance"
)

# IDIOMA (2026-10-21, mesmo esquema do 097D): FIG_IDIOMA=pt (padrao) ou en.
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
TXT <- list(
  pt = list(setor = c("Público" = "Pública", "Privado" = "Privada"),
            sub = c("Open" = "Ampla conc.", "Cotas" = "Cotas"),
            turno = c("Distance" = "A distância", "Evening" = "Noturno", "Day" = "Diurno"),
            x = "Ano", y_prop = "Composição das matrículas (%)",
            y_abs = "Total de matrículas (milhões)", suf = "", dec = ","), # sem sufixo: " mi" vazava das barras; a nota ja diz "em milhoes"
  en = list(setor = c("Público" = "Public", "Privado" = "Private"),
            sub = c("Cotas" = "Quotas"),
            turno = c("Distance" = "Distance", "Evening" = "Evening", "Day" = "Day"),
            x = "Year", y_prop = "Composition of enrollments (%)",
            y_abs = "Total enrollments (millions)", suf = " M", dec = ".")
)[[IDIOMA]]
fmt_n <- function(x, d) formatC(x, format = "f", digits = d, decimal.mark = TXT$dec)

# 3. Agregação e Rótulos --------------------------------------------------------
df_plot <- df_clean %>%
  mutate(Perfil = paste(Setor, Subsidio_Tipo, Grupo_Turno, sep = "|")) %>%
  group_by(ANO, Perfil) %>%
  summarise(Matriculas = sum(QT_MATRICULAS, na.rm = TRUE), .groups = "drop") %>%
  group_by(ANO) %>%
  mutate(
    Total_Ano  = sum(Matriculas),
    Share      = Matriculas / Total_Ano * 100,
    Label_Prop = if_else(Share >= 2.5, paste0(fmt_n(Share, 1), "%"), ""),
    Label_Abs  = if_else(Share >= 2.5, paste0(fmt_n(Matriculas / 1e6, 2), TXT$suf), "")
  ) %>%
  ungroup() %>%
  mutate(Perfil = factor(Perfil, levels = niveis_perfil))

# 4. Legenda em Mapa de Calor HCL -----------------------------------------------
grade_cores$Setor <- factor(grade_cores$Setor, levels = c("Público", "Privado"))
grade_cores$Subsidio <- factor(grade_cores$Subsidio, levels = c("Open", "Cotas", "FIES", "ProUni"))
grade_cores$Turno <- factor(grade_cores$Turno, levels = c("Distance", "Evening", "Day"))

p_legenda <- ggplot(grade_cores, aes(x = Subsidio, y = Turno, fill = cor)) +
  geom_tile(colour = "white", linewidth = 1.1, width = 0.94, height = 0.9) +
  # Paisagem (2026-10-21): legenda a direita do grafico, com Publica em cima e
  # Privada embaixo (antes lado a lado, sob o grafico).
  facet_wrap(~Setor, ncol = 1, scales = "free_x",
    labeller = as_labeller(TXT$setor)
  ) +
  scale_fill_identity() +
  scale_x_discrete(labels = TXT$sub) +
  scale_y_discrete(labels = TXT$turno) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9, base_family = THESIS_FONT) +
  theme(
    strip.text        = element_text(face = "bold", size = 10, margin = margin(b = 2)),
    strip.background  = element_blank(),
    panel.grid        = element_blank(),
    axis.text.x       = element_text(size = 8.5, angle = 40, hjust = 1), # na legenda lateral os nomes se sobrepunham
    axis.text.y       = element_text(size = 8.5),
    panel.spacing.x   = unit(0.7, "lines"),
    plot.margin       = margin(2, 8, 0, 8)
  )

# 5. Gráfico Principal (Série Completa 2010--2024) -----------------------------
anos_completos <- scale_x_continuous(breaks = min(df_plot$ANO):max(df_plot$ANO))

# A) Proporção (%)
p_prop <- ggplot(df_plot, aes(x = ANO, y = Matriculas, fill = Perfil, group = Perfil)) +
  geom_col(position = "fill", width = 0.92, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = Label_Prop, colour = Perfil),
    position = position_fill(vjust = 0.5), size = 2.8, fontface = "bold", show.legend = FALSE
  ) +
  scale_fill_manual(values = cores_15) +
  scale_colour_manual(values = cor_texto_15) +
  scale_y_continuous(labels = scales::label_percent(decimal.mark = TXT$dec)) +
  anos_completos +
  labs(x = TXT$x, y = TXT$y_prop) +
  theme(legend.position = "none", panel.grid.major.x = element_blank())

# B) Valores Absolutos (milhões)
p_abs <- ggplot(df_plot, aes(x = ANO, y = Matriculas, fill = Perfil, group = Perfil)) +
  geom_col(width = 0.92, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = Label_Abs, colour = Perfil),
    position = position_stack(vjust = 0.5), size = 2.8, fontface = "bold", show.legend = FALSE
  ) +
  scale_fill_manual(values = cores_15) +
  scale_colour_manual(values = cor_texto_15) +
  scale_y_continuous(labels = scales::label_number(scale = 1e-6, suffix = TXT$suf,
                                                   decimal.mark = TXT$dec)) +
  anos_completos +
  labs(x = TXT$x, y = TXT$y_abs) +
  theme(legend.position = "none", panel.grid.major.x = element_blank())

p_fig_prop <- p_prop + p_legenda + patchwork::plot_layout(widths = c(5.6, 1.4))
p_fig_abs <- p_abs + p_legenda + patchwork::plot_layout(widths = c(5.6, 1.4))

# 6. Salvando Rascunhos e Promoção Final ---------------------------------------
# Pagina paisagem propria (2026-10-21, pedido do autor): barras mais largas e
# numeros maiores; 13 cm de altura deixam espaco para legenda + fignote na
# mesma pagina girada (mesma conta do 245D).
ALTURA_FIG <- 12

for (fmt in c("png", "pdf")) {
  salvar_grafico(p_fig_prop, paste0(prefixo, "_A_Proporcao_", IDIOMA),
    largura = LARGURA_PAISAGEM, altura = ALTURA_FIG, unidades = "cm", formato = fmt
  )
  salvar_grafico(p_fig_abs, paste0(prefixo, "_B_Absoluto_", IDIOMA),
    largura = LARGURA_PAISAGEM, altura = ALTURA_FIG, unidades = "cm", formato = fmt
  )
}

# Promoção canônica para 6-images-tables/final/
finalizar_figura(
  idioma = IDIOMA,
  plot = p_fig_abs,
  fig_label = paste0("matriculas-turno-via-acesso", if (IDIOMA == "pt") "-pt" else ""),
  fig_cap = if (IDIOMA == "pt") "Matrículas por setor, via de acesso e turno, Brasil, 2010–2024." else
    "Enrollment by sector, access route and time of day, Brazil, 2010–2024.",
  fonte = if (IDIOMA == "pt") "INEP --- Censo da Educação Superior, microdados individuais via SEDAP+ (2010--2024)" else
    "INEP --- Censo da Educação Superior, student-level microdata via SEDAP+ (2010--2024)",
  # Fignote enxuta (WRITING-STYLE.md Sec 13.7; texto do autor no capitulo 0202,
  # 2026-09-16): sem a explicacao do esquema de cores, que e desenho da figura,
  # e sem "not a census tally"; o detalhe do SEDAP+ fica no apendice.
  nota = if (IDIOMA == "pt") paste(
    "Cada coluna empilha a matrícula do ano por setor, via de acesso e turno.",
    "Rótulos em milhões, omitidos nas células com menos de 2,5\\% do total do ano.",
    "O SEDAP+ suprime células com poucos indivíduos, o que subestima as menores categorias",
    "e deixa os totais cerca de 1\\% abaixo dos publicados. As razões usadas no texto coincidem",
    "com os microdados publicados de 2010--2019, com diferença de até 0,1 ponto percentual."
  ) else paste(
    "Each column stacks the year's enrollment by sector (public or private), access route",
    "(open admission, reserved seats, FIES, ProUni) and time of day (daytime, evening, distance).",
    "Labels in millions; cells below 2.5\\% of the year's total are left unlabeled. Counts come",
    "from the student-level records of the Higher Education Census queried through SEDAP+, which",
    "suppresses cells holding few individuals: the smallest categories are understated and column",
    "totals fall about 1\\% below the published figures; the ratios the argument rests on match the",
    "published microdata for 2010--2019 to within 0.1 percentage point."
  ),
  apendice = "sec-fignote-matriculas-turno-via-acesso",
  script_path = here::here("posts", "matriculas-turno-via-acesso", "plot.R"),
  largura = LARGURA_PAISAGEM, altura = ALTURA_FIG, unidades = "cm"
)

cat("Figura 050 (100% SEDAP+, 2010-2024) gerada com sucesso e gravada em output/figures/\n")
