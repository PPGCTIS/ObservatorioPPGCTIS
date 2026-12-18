# Funções puras de limpeza de texto, usadas pelos leitores de PDF e XML.

squish <- function(x) {
  x <- gsub("[[:space:] ]+", " ", x)
  trimws(x)
}

# Junta linhas de um item, desfazendo hifenização de quebra de linha
# ("running-" + "related" -> "running-related", sem espaço).
juntar_linhas <- function(linhas) {
  linhas <- trimws(linhas)
  linhas <- linhas[nzchar(linhas)]
  if (length(linhas) == 0) return("")
  out <- linhas[1]
  for (l in linhas[-1]) {
    sep <- if (grepl("-$", out) && grepl("^[[:lower:]]", l)) "" else " "
    out <- paste0(out, sep, l)
  }
  squish(out)
}

normalizar_titulo <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  x <- gsub("[^a-z0-9 ]", " ", x)
  squish(x)
}

extrair_doi <- function(x) {
  x <- gsub("(10\\.[0-9]{4,9}/\\S*-)\\s+(\\S)", "\\1\\2", x)
  m <- regmatches(x, regexpr("10\\.[0-9]{4,9}/[^]\\[[:space:]]+", x, perl = TRUE))
  out <- rep(NA_character_, length(x))
  out[grepl("10\\.[0-9]{4,9}/", x)] <- sub("[.,;]$", "", m)
  out
}

extrair_url <- function(x) {
  m <- regexpr("https?://[^[:space:]\\]]+", x)
  out <- rep(NA_character_, length(x))
  out[m > 0] <- regmatches(x, m)
  out
}

# Último ano plausível (1950..2099) que aparece no texto.
extrair_ano <- function(x) {
  vapply(x, function(s) {
    anos <- regmatches(s, gregexpr("(?<![0-9])(19[5-9][0-9]|20[0-9]{2})(?![0-9])", s, perl = TRUE))[[1]]
    if (length(anos) == 0) NA_integer_ else as.integer(anos[length(anos)])
  }, integer(1), USE.NAMES = FALSE)
}

# Separa "AUTORES. Título..." no ponto que encerra o último autor.
# Heurística: autores são separados por "; "; o bloco termina no primeiro
# ". " após o último ";" que não seja seguido de uma inicial ("J. ").
# Se houver "..", ele marca o fim com prioridade (inicial + ponto final).
separar_autores <- function(texto, nomes_citacao = character()) {
  # 1) Nome de citação colado ao título, sem separador ("Felipe J. J. ReisMonitora")
  for (n in nomes_citacao[order(-nchar(nomes_citacao))]) {
    if (nzchar(n) && startsWith(texto, n) &&
        grepl("^[[:upper:]][[:lower:]]", substring(texto, nchar(n) + 1))) {
      return(list(autores = n, resto = squish(substring(texto, nchar(n) + 1)), ok = FALSE))
    }
  }
  # 2) Inicial colada ao título ("MOSELEY, L.Cartilha") -> "MOSELEY, L. Cartilha"
  texto <- sub("([ ,]\\p{Lu}\\.)(\\p{Lu}\\p{Ll})", "\\1 \\2", texto, perl = TRUE)
  ult_pv <- max(c(0, gregexpr(";", texto, fixed = TRUE)[[1]]))
  # Só considera ';' que estão no começo da referência (antes do 1o "..", se houver)
  pos_dd <- regexpr("\\.\\. ", texto)
  if (pos_dd > 0 && ult_pv > pos_dd) {
    pvs <- gregexpr(";", texto, fixed = TRUE)[[1]]
    pvs <- pvs[pvs < pos_dd]
    ult_pv <- if (length(pvs)) max(pvs) else 0
  }
  resto <- substring(texto, ult_pv + 1)
  # 3) Último autor é um nome de citação conhecido ("...; Felipe J. J. Reis. Título")
  resto_l <- sub("^\\s+", "", resto)
  desloc <- ult_pv + nchar(resto) - nchar(resto_l)
  for (n in nomes_citacao[order(-nchar(nomes_citacao))]) {
    if (nzchar(n) && startsWith(resto_l, n) &&
        grepl("^\\.{0,2}\\s", substring(resto_l, nchar(n) + 1))) {
      fim <- desloc + nchar(n)
      return(list(autores = squish(sub("\\.+$", "", substr(texto, 1, fim))),
                  resto = squish(sub("^\\.+", "", substring(texto, fim + 1))), ok = TRUE))
    }
  }
  # ".." só fecha os autores se depois dele vier o título; na página pública
  # "Título.. 2023. ..." o ".." fecha o título e o que segue é o ano.
  so_ano_depois <- pos_dd > 0 &&
    grepl("^\\s*(19|20)\\d{2}([.,;]|\\s*$)", substring(texto, pos_dd + 2))
  if (pos_dd > 0 && pos_dd > ult_pv && (pos_dd - ult_pv) < 80 && !so_ano_depois) {
    fim <- pos_dd
  } else {
    cands <- gregexpr("\\. (?![A-Z]\\.)", resto, perl = TRUE)[[1]]
    fim <- if (cands[1] > 0) ult_pv + cands[1] - 1 else -1
  }
  if (fim > 0 && fim < 900) {
    return(list(autores = squish(substr(texto, 1, fim)),
                resto = squish(substring(texto, fim + 2)), ok = TRUE))
  }
  list(autores = NA_character_, resto = texto, ok = FALSE)
}
