# ==============================================================================
# posts/taxas-liquida-bruta-graduacao/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# taxas-liquida-bruta-graduacao-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/taxas-liquida-bruta-graduacao-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "taxas-liquida-bruta-graduacao", "plot.R"),
  figuras = list(
    `taxas-liquida-bruta-graduacao` = list(
      caption = "Taxas líquida e bruta de matrícula na graduação, Brasil, 1992–2025.",
      nota = "Taxa líquida: proporção de jovens de 18 a 24 anos que frequentam um curso de graduação. Taxa bruta: estudantes de graduação de qualquer idade como proporção da população de 18 a 24 anos. Pós-graduação excluída; população total, inclusive pessoas com renda não declarada. Faixas sombreadas: intervalos de confiança de 95\\%. PNAD até 2015, PNAD Cont\\'{\\i}nua desde 2016; a área rural da região Norte, não amostrada pela PNAD antes de 2004, fica fora da PNAD e é mantida na PNAD Cont\\'{\\i}nua. 2020--2021 não exibidos. 2025 é o primeiro ano da nova amostra mestra da PNAD Cont\\'{\\i}nua, implantada a partir do terceiro trimestre. Os rótulos no topo indicam os mandatos presidenciais. Fonte: IBGE --- PNAD (1992--2015) e PNAD Contínua (2016--2025)."
    )
  ),
  script_path = here::here("posts", "taxas-liquida-bruta-graduacao", "plot-pt.R")
)
