# ==============================================================================
# 041O_Serie_Padrao.R
#
# Selecao da serie de taxas liquida/bruta usada na figura e na tabela do 041O.
# source()-ado por 041O_Plot_Taxas_Liquida_Bruta_1992_2025.R e
# 041O_Tabela_Taxas_Mandatos.R, para que os dois leiam exatamente as mesmas
# linhas do CSV do extrator.
#
# Convencoes do projeto (decisoes do autor, 2026-10-10):
#   - Fonte unica por ano, como no 041H/041I/097D: PNAD Anual ate 2015,
#     PNADC desde 2016.
#   - Geografia da D03 vigente: PNAD Anual sem o rural Norte (imports 020/050);
#     PNADC com o rural Norte (035, EXCLUIR_RURAL_NORTE = FALSE). No CSV, a
#     PNAD Anual so existe como "harmonizada" e a PNADC entra como "nacional".
#   - Universo: toda a populacao, inclusive quem nao declarou renda (decisao
#     do autor, 2026-10-10; em 2001-2015 via import 024).
# ==============================================================================

ANO_SPLICE_041O <- 2015L

serie_padrao_041O <- function(tab, indicadores = c("liquida_grad", "bruta_grad")) {
  sel <- tab$indicador %in% indicadores &
    ((tab$fonte == "PNAD Anual" & tab$ano <= ANO_SPLICE_041O &
        tab$geografia == "harmonizada" & tab$universo == "todos") |
     (tab$fonte == "PNAD Continua" & tab$ano > ANO_SPLICE_041O &
        tab$geografia == "nacional" & tab$universo == "todos"))
  out <- tab[sel, ]
  stopifnot(!anyDuplicated(out[, c("ano", "indicador")]))
  out[order(out$indicador, out$ano), ]
}
