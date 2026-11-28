# ==============================================================================
# posts/portas-renda-coortes-empilhado/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# portas-renda-coortes-empilhado-in-matricula-pt/2026-10-26_1241_gerar_figuras_residuais_pt.R.
# Saida: output/figures/portas-renda-coortes-empilhado-in-matricula-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "portas-renda-coortes-empilhado", "plot.R"),
  figuras = list(
    `portas-renda-coortes-empilhado-in-matricula` = list(
      caption = "Composição do ingresso na educação terciária por via de acesso e decil de renda familiar per capita, contando apenas matrículas ativas na data do censo, Brasil, coortes de concluintes do ensino médio de 2013 e 2020.",
      nota = "Definição anterior de ingresso, mantida para comparação: apenas registros de matrícula indicados como ativos ou concluídos na data do censo (\\texttt{IN\\_MATRICULA} = 1) são contados; assim, quem ingressou e abandonou, trancou ou transferiu o curso no ano de entrada é contado como não ingressante. Nos demais aspectos, a figura é idêntica à do capítulo; os segmentos mostram a via utilizada, de modo que a altura da barra é a probabilidade total de ingresso do decil, e a porcentagem impressa em cada segmento é a participação da via entre os ingressantes do decil (segmentos abaixo de 4.5 pontos não recebem rótulo). ProUni e FIES aparecem separadamente; quando a mesma pessoa tem os dois indicadores no período, o ProUni prevalece por convenção. Os decis são de renda familiar per capita, obtida pela divisão do ponto médio da faixa de renda familiar declarada no ENEM pelo ponto médio do grupo declarado de tamanho domiciliar; o denominador abrange todas as pessoas do decil, inclusive quem nunca ingressou. As contagens são exatas salvo pela supressão de células pequenas na plataforma; por isso, não são desenhadas faixas de confiança. Tudo é condicionado à realização do ENEM no ano de conclusão. Células suprimidas: 0.49\\% em 2013 e 2.0\\% em 2020. \\hyperref[sec-fignote-portas-renda-coortes-in-matricula]{Apêndice~\\ref*{sec-fignote-portas-renda-coortes-in-matricula}}. Fonte: INEP --- Censo Escolar, ENEM e Censo da Educação Superior, vinculados pelo CPF mascarado via SEDAP+."
    )
  ),
  script_path = here::here("posts", "portas-renda-coortes-empilhado", "plot-pt.R")
)
