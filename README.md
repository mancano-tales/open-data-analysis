# Open Data Analysis

Catálogo aberto de análises de dados sobre educação superior, mercado de
trabalho e desigualdade no Brasil. Cada post é uma figura publicada,
acompanhada do pipeline completo que a produz — do dado bruto até o gráfico
final. O objetivo é reprodutibilidade de ponta a ponta: qualquer pessoa deve
conseguir baixar os dados públicos, rodar os scripts na ordem indicada, e
obter a mesma figura.

Este repositório também serve como pacote de replicação para a dissertação
de mestrado do autor (educação superior e estratificação social no Brasil).
Um subconjunto das análises aqui publicadas é citado diretamente no texto da
dissertação; esse subconjunto será congelado numa tag/release Git antes da
defesa, para que a versão citada permaneça estável mesmo que o repositório
continue crescendo depois.

## Estrutura

```
open-data-analysis/
├── shared-pipeline/     # scripts upstream compartilhados por várias figuras
│   ├── pnadc/           # download, harmonização e splicing de PNAD/PNAD Contínua
│   ├── censo/           # pontos de validação via Censo Demográfico
│   ├── eleicoes/        # votos do TSE e renda setorial do Censo 2022 via censobr/geobr
│   ├── censup/          # download e organização de microdados do Censo da Educação Superior
│   ├── sedap/           # cliente e extração via SEDAP+ (INEP, dado restrito)
│   └── ipca/            # série de mensalidades via IPCA/SIDRA
├── posts/
│   └── <fig-label>/
│       ├── index.qmd    # página do post (frontmatter + pipeline + reprodutibilidade)
│       ├── plot.R       # script canônico que gera a figura
│       └── thumbnail.png  # versão publicada da figura
├── data-raw/            # (gitignored) dado bruto/intermediário escrito por shared-pipeline/
└── output/              # (gitignored) figuras geradas ao rodar um plot.R
```

## Como rodar

1. Instale os pacotes R usados pelos scripts — entre os mais comuns:
   `tidyverse`, `arrow`, `here`, `survey`, `PNADcIBGE`, `censobr`, `sidrar`,
   `ipeadatar`, `httr2`, `archive`, `data.table`, `ggh4x`, `patchwork`, `geobr`, `sf`. Cada
   script declara seus próprios `library()` no topo — instale conforme os
   erros de pacote ausente aparecerem.
2. Abra o projeto pela raiz (`here::here()` apontando para esta pasta). A raiz
   é marcada por um arquivo `.here` vazio, reconhecido pelo pacote `here` —
   vale também para quem baixa o ZIP do GitHub em vez de clonar (sem `.git`).
   Todos os caminhos são relativos à raiz: os scripts de `shared-pipeline/`
   criam `data-raw/` e escrevem os dados brutos e intermediários ali; os
   `plot.R` leem de `data-raw/` e gravam a figura em
   `output/figures/<fig-label>/`. Nenhum script depende de caminho fora do
   repositório; se um `plot.R` não encontra seu dado, ele para com a mensagem
   de qual script de `shared-pipeline/` rodar antes.

   **Cache eleitoral no SSD externo.** Na máquina do autor,
   `data-raw/eleicoes-renda/historico/` (cerca de 76 GB de arquivos do TSE)
   é uma junção para o SSD externo, declarada em [`.data-source`](.data-source),
   com inventário (`README.md` e `MANIFEST.tsv`) no destino. Quem clona o
   repositório baixa esses arquivos do TSE pelos scripts. Antes de reconstruir
   tudo, confira o espaço livre: os dados eleitorais completos passam de 70 GB.
3. Rode os scripts upstream **na ordem listada na seção "Pipeline" do post**
   que você quer reproduzir (cada post lista a cadeia completa, do download ao
   dado intermediário, e o que cada script grava). Para reconstruir de uma vez
   todos os dados públicos (Tier A), rode
   `shared-pipeline/build_public_data.R`.
4. Só então rode o `plot.R` do post em `posts/<fig-label>/`. Compare o PNG
   gerado em `output/figures/<fig-label>/` com o `thumbnail.png` do post — é a
   versão publicada.

Rodar a cadeia PNAD/PNADC completa baixa alguns GB de microdados do IBGE e
leva horas; o script `000` sozinho leva 30–90 minutos. Os caches em
`data-raw/` evitam repetir downloads.

## Tiers de reprodutibilidade

Cada post é classificado num tier que descreve o grau de acesso necessário
para reproduzi-lo do zero:

| Tier | Significado |
|---|---|
| **A** | Usa apenas dados públicos, acessíveis via pacote/API sem necessidade de credencial (PNADcIBGE, censobr, sidrar, ipeadatar). Rodar os scripts de `shared-pipeline/` na ordem numérica reconstrói os dados intermediários. |
| **A (cross-repo)** | Depende do pacote R público `educabr2` (`remotes::install_github("mancano-tales/educabr2")`), que já embute os dados necessários — nada para baixar manualmente. |
| **B** | Depende de dado restrito do INEP acessível via credencial SEDAP+ (variável de ambiente `SEDAP_TOKEN`). Sem uma credencial aprovada pelo INEP, os scripts em `shared-pipeline/sedap/` não rodam — a lógica fica disponível para auditoria, mas a reprodução completa exige solicitar acesso. |
| **B (agregado redistribuído)** | A extração exige credencial SEDAP+ (INEP) ou os microdados de acesso controlado do Censo 2022 (IBGE), mas as tabelas agregadas que a figura lê (contagens por célula ou estatísticas municipais, sem registro individual) são redistribuídas na pasta `data/` do post, de modo que o `plot.R` roda sem credencial. Hoje: `replicacao-senkevics2024-coortes`, `replicacao-senkevics2024-hiato-coortes`, `replicacao-senkevics2024-todos-decis`, `portas-renda-coortes-empilhado`, `portas-renda-coortes-ead` e `renda-rural-municipio-2022`. |

## Projeto vivo

Este catálogo cresce ao longo do tempo com novas análises — não é um
snapshot estático de uma única dissertação. Novos posts são adicionados
conforme novas figuras são produzidas. Um post é removido quando a figura é
**superada** por uma versão mais recente da mesma análise (por exemplo, as
variações de renda por mandato em termos relativos e absolutos, de julho de
2026, foram substituídas pela versão anualizada, que exclui o mandato Itamar
e inclui Lula III); o histórico fica no Git. Quando vale preservar a URL, o
post é **descontinuado** em vez de removido: recebe `draft: true` (o site usa
`draft-mode: unlinked`, então a página continua no ar mas sai da listagem, da
busca e do sitemap), a categoria `Deprecated` e um aviso no topo apontando a
análise que o substitui — hoje, `delta-matriculados-decil-governo` e
`concentracao-rede-antes-depois-cotas`. Posts também podem ser
reclassificados de tier se uma fonte de dado mudar de status de acesso.

## Como citar

Cada post traz uma seção "How to Cite" / "Como Citar" em APA 7ª edição, com
a referência da dissertação, a referência da figura específica (com a URL da
página) e entradas BibTeX com chave única por figura
(`Mancano2026_<fig-label>`). Até a defesa, cite a URL da página e a data de
acesso; depois, uma tag do Git e um DOI no Zenodo serão linkados aqui.

## Site bilíngue

O catálogo é publicado em dois idiomas a partir do mesmo repositório, via perfis do Quarto:

A publicação requer Quarto e Node.js 22 ou mais recente, além do R usado nas análises.

- **Inglês** (padrão): `quarto render --profile en` (ou simplesmente `quarto render`) publica em `docs/`.
- **Português**: `quarto render --profile pt` publica em `docs/pt/`.

Os dois perfis (`_quarto-en.yml`, `_quarto-pt.yml`) herdam a configuração comum de `_quarto.yml` e definem as páginas de cada idioma, o título/descrição do site, `lang`, `output-dir` e o link de troca de idioma na navbar. As listas positivas de páginas incluem também os dois painéis do explorador e deixam de fora os resultados locais de `output/`.

Renderize os dois perfis com `--no-clean` para preservar a saída do outro idioma.
O hook `tools/finalize-site.cjs` sincroniza os scripts para download e os CSVs dos
posts recentes, restaura os JavaScripts do explorador em português e executa o
publicador gzip com poda protegida por backup no Git. As fontes JSON do
explorador precisam estar commitadas antes da poda; uma extração ainda não
preservada faz a publicação parar, em vez de apagar dados sem backup.

Antes de publicar, rode `node tools/check-site.cjs` e
`node posts/explorador-eleitoral/test-publication.cjs`. O workflow
`site-validation` também verifica as interações do explorador e os agregados de
coortes, sem credenciais ou downloads de microdados. Uma falha nesses checks
precisa ser corrigida mesmo quando o deploy do GitHub Pages aparece verde.

Na análise anual das portas de entrada, extrator e gráfico usam
`POPULACAO=inscritos` por padrão. O snapshot redistribuído identifica a população
em `data/populacao.csv`; o gráfico recusa uma extração parcial ou de população
divergente. `POPULACAO=presentes` é uma análise de sensibilidade com saída em
`output/figures/portas-renda-coortes-anuais/presentes/`, sem substituir a figura
publicada dos inscritos.

Os posts em português vivem em `posts-pt/<fig-label>/index.qmd` e referenciam os mesmos `plot.R` e `thumbnail.png` já publicados em `posts/<fig-label>/` — os arquivos de script e imagem **não são duplicados**, apenas linkados com caminho relativo (`../../posts/<fig-label>/...`). Para atualizar uma figura, basta editar o script/imagem uma única vez em `posts/<fig-label>/`; os dois posts (EN e PT) passam a apontar para a versão atualizada automaticamente. Ao criar uma nova figura em `posts/`, replique a página em `posts-pt/` traduzindo Overview/Metodologia e ajustando os caminhos relativos.

## Licença

MIT — ver [`LICENSE`](LICENSE).
