# ==============================================================================
# UTILITARIO: desenho_pnad_anual.R
#
# Variaveis de desenho amostral (estrato e UPA) da PNAD Anual, lidas do arquivo
# de DOMICILIOS e levadas as pessoas pela chave do domicilio. Usado por
# shared-pipeline/pnadc/020 (2001-2015) e 050 (1992-1999).
#
# O que os layouts oficiais do IBGE trazem (conferido em 2026-11-08 em cada
# INPUT/SAS de domicilio do cache data-raw/pnad_anual_raw):
#   2001-2015: V4617 (STRAT) e V4618 (PSU, numerada dentro do estrato)
#   1998-1999: V4602 (estrato, 2 digitos dentro da UF) e um campo "UPA" que o
#              dicionario (Dicdom98.doc) descreve como "Delimitacao do Municipio";
#              nao ha PSU
#   1992-1997: so V4602; nao ha PSU
#   Todos os anos: V4605 (probabilidade do municipio) e V0102 (numero de
#   controle; 1992-1993 o layout o chama de CONTROL)
#
# Reconstrucao (colunas *_rec), aplicada a TODOS os anos:
#   estrato_rec = estrato do IBGE (UF x V4602 nos anos 1990; V4602 em 2001+,
#                 cujos 2 primeiros digitos ja sao a UF)
#   upa_rec     = setor (V0102) se o municipio e autorrepresentativo (V4605 = 1);
#                 senao o municipio, identificado por estrato x V4605
# Validacao (2026-11-08): em 2001 e 2015 upa_rec reproduz exatamente a particao
# oficial V4617 x V4618 (5.120 e 6.353 UPAs, 0 divergencias); em 2008 e mais
# grossa (7.578 contra 8.058; nenhuma UPA oficial atravessa duas reconstruidas).
# Em 1998-1999, estrato x V4605 coincide com estrato x campo UPA em todo
# municipio nao autorrepresentativo.
#
# Colunas devolvidas, uma linha por domicilio:
#   chave_dom, estrato, upa, desenho_amostral ("oficial" = V4617/V4618;
#   "reconstruido" = *_rec), estrato_rec, upa_rec
# ==============================================================================

ler_layout_sas <- function(sas_file, vars) {
  linhas <- readLines(sas_file, encoding = "latin1", warn = FALSE)
  linhas <- iconv(linhas, from = "latin1", to = "ASCII", sub = "")
  linhas <- stringr::str_squish(linhas)
  out <- list()
  for (v in vars) {
    idx <- grep(paste0("^(INPUT )?@\\s*[0-9]+\\s+", v, "\\s"), linhas, ignore.case = TRUE)
    if (length(idx) == 0) next
    l <- linhas[idx[1]]
    ini <- as.integer(stringr::str_extract(l, "(?<=@)\\s*[0-9]+"))
    resto <- sub(paste0("^.*?@\\s*[0-9]+\\s+", v, "\\s+"), "", l, ignore.case = TRUE)
    larg <- as.integer(stringr::str_extract(resto, "[0-9]+"))
    out[[v]] <- data.frame(var = v, start = ini, end = ini + larg - 1L)
  }
  do.call(rbind, out)
}

# usar_uf = TRUE nos anos 1990 (V0102 de 6 digitos sem a UF);
# FALSE em 2001+ (V0102 de 8 digitos comeca pela UF; o domicilio nao tem UF).
ler_desenho_dom <- function(dom_file, layout_file, usar_uf) {
  pos <- ler_layout_sas(layout_file, c("UF", "CONTROL", "V0102", "V0103", "V4602",
                                       "V4605", "V4617", "V4618", "STRAT", "PSU"))
  if (!usar_uf) pos <- pos[pos$var != "UF", ]
  # INPUT DOM2001 chama V4617/V4618 de STRAT/PSU ("@00162 STRAT 7. /* V4617 ...")
  pos$var[pos$var == "STRAT"] <- "V4617"
  pos$var[pos$var == "PSU"] <- "V4618"
  pos <- pos[!duplicated(pos$var), ]
  faltam <- setdiff(c("V0103", "V4602", "V4605", if (usar_uf) "UF"), pos$var)
  if (!any(c("V0102", "CONTROL") %in% pos$var)) faltam <- c(faltam, "V0102/CONTROL")
  if (length(faltam) > 0) stop("Layout de domicilio sem: ", paste(faltam, collapse = ", "))
  d <- readr::read_fwf(dom_file,
                       readr::fwf_positions(pos$start, pos$end, toupper(pos$var)),
                       col_types = readr::cols(.default = readr::col_character()),
                       progress = FALSE)
  if ("CONTROL" %in% names(d)) d$V0102 <- d$CONTROL
  uf_ <- if (usar_uf) d$UF else ""
  d$chave_dom <- paste0(uf_, d$V0102, d$V0103)
  if (anyDuplicated(d$chave_dom)) stop("Chave de domicilio duplicada em ", dom_file)

  prob <- suppressWarnings(as.numeric(d$V4605))
  autorep <- !is.na(prob) & prob >= 0.9999999
  d$estrato_rec <- if (usar_uf) paste0(d$UF, "-", d$V4602) else d$V4602
  d$upa_rec <- ifelse(is.na(prob), NA_character_,
                      ifelse(autorep, paste0(d$estrato_rec, "-S", d$V0102),
                             paste0(d$estrato_rec, "-M", d$V4605)))
  if (all(c("V4617", "V4618") %in% names(d))) {
    d$estrato <- d$V4617
    d$upa <- paste0(d$V4617, "-", d$V4618)
    d$desenho_amostral <- "oficial"
  } else {
    d$estrato <- d$estrato_rec
    d$upa <- d$upa_rec
    d$desenho_amostral <- "reconstruido"
  }
  d[, c("chave_dom", "estrato", "upa", "desenho_amostral", "estrato_rec", "upa_rec")]
}

# Liga as pessoas ao desenho do domicilio sem mudar ordem nem numero de linhas.
anexar_desenho <- function(df, desenho, usar_uf) {
  uf_ <- if (usar_uf) df$UF else ""
  controle <- if ("V0102" %in% names(df)) df$V0102 else df$CONTROL
  chave <- paste0(uf_, controle, df$V0103)
  i <- match(chave, desenho$chave_dom)
  n_sem <- sum(is.na(i))
  if (n_sem > 0) stop(sprintf("%d pessoa(s) sem domicilio correspondente", n_sem))
  dplyr::bind_cols(df, desenho[i, c("estrato", "upa", "desenho_amostral",
                                    "estrato_rec", "upa_rec")])
}
