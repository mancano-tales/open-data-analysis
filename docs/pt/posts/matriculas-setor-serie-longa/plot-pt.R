# ==============================================================================
# posts/matriculas-setor-serie-longa/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# matriculas-setor-serie-longa-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/matriculas-setor-serie-longa-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "matriculas-setor-serie-longa", "plot.R"),
  figuras = list(
    `matriculas-setor-serie-longa` = list(
      caption = "Matrículas na graduação por setor e matrículas no ensino médio, Brasil, 1933–2024.",
      nota = "Matrícula total na graduação, presencial e a distância, seus componentes público e privado (desde 1973, primeiro ano de uma série contínua por setor) e matrícula no ensino médio em todas as idades (até 2010); painel A em escala linear, painel B em escala logarítmica. Fontes por período e lacunas preenchidas no \\hyperref[sec-fignote-matriculas-setor-serie-longa]{Apêndice~\\ref*{sec-fignote-matriculas-setor-serie-longa}}. Fonte: IBGE, Estatísticas do Século XX; Maduro Júnior (2007); Kang, Paese e Felix (2021); INEP --- Sinopse e Censo da Educação Superior; compilado no pacote educabr2."
    )
  ),
  script_path = here::here("posts", "matriculas-setor-serie-longa", "plot-pt.R")
)
