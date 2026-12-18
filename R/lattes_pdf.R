# Leitor do Currículo Lattes em PDF.
#
# Suporta o PDF gerado pela opção "Imprimir currículo" da Plataforma Lattes
# (página pkg_impcv.trata impressa pelo navegador). Não é o formato mais
# confiável: o layout depende do navegador e dos filtros escolhidos na
# impressão. Prefira o XML (R/lattes_xml.R) quando disponível; os dois
# leitores devolvem o mesmo esquema (ver esquema_lattes()).

# ---- Cabeçalhos conhecidos ---------------------------------------------------

blocos_lattes <- c(
  "Identificação", "Endereço", "Idiomas", "Prêmios e títulos",
  "Formação acadêmica/titulação", "Pós-doutorado", "Formação complementar",
  "Atuação profissional", "Linhas de pesquisa", "Projetos",
  "Revisor de periódico", "Membro de corpo editorial",
  "Membro de comitê de assessoramento", "Revisor de projeto de fomento",
  "Áreas de atuação", "Producão", "Produção", "Inovação",
  "Educação e Popularização de C&T", "Orientações e Supervisões",
  "Eventos", "Bancas", "Totais de produção",
  "Outras informações relevantes"
)

grupos_lattes <- c(
  "Produção bibliográfica", "Produção técnica", "Produção artística/cultural",
  "Orientações e supervisões concluídas", "Orientações e supervisões em andamento",
  "Participação em banca de trabalhos de conclusão",
  "Participação em banca de comissões julgadoras",
  "Orientações e supervisões"
)

linha_cabecalho_pagina <- function(l) {
  grepl("^\\s*\\d{2}/\\d{2}/\\d{4}, \\d{2}:\\d{2}\\s+Curr", l) |
    grepl("^\\s*https?://\\S*cnpq\\.br/\\S*\\s+\\d+/\\d+\\s*$", l) |
    grepl("^\\s*(Imprimir|currículo)\\s*$", l)
}

#' Lê o texto do PDF (uma linha por elemento, sem cabeçalhos de página).
ler_linhas_pdf <- function(path) {
  if (!requireNamespace("pdftools", quietly = TRUE)) stop("Instale o pacote 'pdftools'.")
  paginas <- pdftools::pdf_text(path)
  linhas <- unlist(strsplit(paginas, "\n", fixed = TRUE), use.names = FALSE)
  linhas <- enc2utf8(linhas)
  linhas[!linha_cabecalho_pagina(linhas)]
}

# ---- Segmentação em blocos/grupos/seções ------------------------------------

#' Anota cada linha com bloco (nível 1), grupo (nível 2) e seção (nível 3).
segmentar_linhas <- function(linhas) {
  n <- length(linhas)
  bloco <- grupo <- secao <- character(n)
  b <- g <- s <- ""
  indent <- attr(regexpr("^ *", linhas), "match.length")
  txt <- trimws(linhas)
  for (i in seq_len(n)) {
    t <- txt[i]
    cand <- nzchar(t) && indent[i] <= 17 &&
      !grepl("^\\d{1,3}\\.?\\s", t) && !grepl("^(\\d{2}/)?\\d{4}", t) &&
      !grepl("[:.;,]$", t) && !grepl("https?://", t) && nchar(t) <= 95 &&
      (b != "Totais de produção" || t == "Outras informações relevantes")
    if (cand && t %in% blocos_lattes) {
      if (t != b) { b <- t; g <- ""; s <- "" }
      if (b == "Producão") b <- "Produção"
    } else if (cand && t %in% grupos_lattes) {
      g <- t; s <- ""
    } else if (cand && b %in% c("Produção", "Inovação", "Educação e Popularização de C&T",
                                "Orientações e Supervisões", "Eventos", "Bancas")) {
      s <- t
    } else if (t == "Totais de produção") {
      b <- t; g <- ""; s <- ""
    }
    bloco[i] <- b; grupo[i] <- g; secao[i] <- s
  }
  data.frame(linha = seq_len(n), indent = indent, texto = txt,
             bloco = bloco, grupo = grupo, secao = secao, stringsAsFactors = FALSE)
}

#' Agrupa linhas numeradas ("12.  TEXTO...") em itens, dentro de cada seção.
extrair_itens_numerados <- function(seg) {
  seg <- seg[nzchar(seg$secao), , drop = FALSE]
  if (nrow(seg) == 0) return(data.frame())
  inicio <- grepl("^\\d{1,3}\\.\\s+\\S", seg$texto)
  chave <- paste(seg$bloco, seg$grupo, seg$secao, sep = "\u001f")
  # um item novo começa em linha numerada ou quando a seção muda
  novo <- inicio | c(TRUE, chave[-1] != chave[-length(chave)])
  id <- cumsum(novo)
  partes <- split(seq_len(nrow(seg)), id)
  itens <- lapply(partes, function(ix) {
    if (!inicio[ix[1]]) return(NULL)            # texto solto entre cabeçalhos
    tx <- seg$texto[ix]
    tx <- tx[!(tx %in% c(seg$secao[ix[1]]))]
    num <- as.integer(sub("^(\\d{1,3})\\..*", "\\1", tx[1]))
    tx[1] <- sub("^\\d{1,3}\\.\\s+", "", tx[1])
    data.frame(bloco = seg$bloco[ix[1]], grupo = seg$grupo[ix[1]],
               secao = seg$secao[ix[1]], numero = num,
               texto = juntar_linhas(tx), stringsAsFactors = FALSE)
  })
  do.call(rbind, Filter(Negate(is.null), itens))
}

# Separa "texto principal" de "Referências adicionais: ..." e limpa citações.
separar_referencias <- function(texto) {
  pos <- regexpr("Referências adicionais:", texto, fixed = TRUE)
  principal <- ifelse(pos > 0, substr(texto, 1, pos - 1), texto)
  refs <- ifelse(pos > 0, substring(texto, pos + nchar("Referências adicionais:")), "")
  limpar <- function(x) squish(gsub("Citações:[0-9 |]*", "", x))
  list(principal = limpar(principal), refs = limpar(refs))
}

# ---- Parsers por tipo de item ------------------------------------------------

parse_referencia <- function(texto, nomes_citacao = character()) {
  sr <- separar_referencias(texto)
  p <- sr$principal
  natureza <- NA_character_
  # A página pública do Lattes fecha a natureza com ponto: "... 2023. (Congresso)."
  m <- regmatches(p, regexpr("\\(([^()]+)\\)\\.?\\s*$", p))
  if (length(m)) natureza <- gsub("^\\(|\\)\\.?$", "", trimws(m))
  sem_nat <- if (!is.na(natureza)) squish(sub("\\(([^()]+)\\)\\.?\\s*$", "", p)) else p
  # Redes sociais/sites na página pública: "Título. 2021; Tema: X." (o ";" confundiria os autores)
  sem_nat <- sub(";\\s*Tema:.*$", "", sem_nat)
  sa <- separar_autores(sem_nat, nomes_citacao)
  resto <- sa$resto
  veiculo <- NA_character_
  titulo <- resto
  # Periódico: "Título. Revista. , v.30, p.1, 2026."  -> último ". " antes de ", v."
  pv <- regexpr("(,\\s*|\\.\\s+)(v\\.|n\\.|p\\.)\\s*[[:alnum:]]", resto)
  if (grepl(" In: ", resto, fixed = TRUE)) {
    # Capítulo / anais: "Título In: Livro ou Evento, ed.1. Cidade: Editora, 2025"
    titulo <- sub(" In: .*$", "", resto)
    veiculo <- sub("^.*? In: ", "", resto)
    # "In: Fulano. (Org.). Nome do livro. 1ed. ..." -> o veículo é o livro, não o organizador
    veiculo <- sub("^.{0,200}?\\((Orgs?|Eds?|Coords?)\\.?\\)\\.?\\s*", "", veiculo)
    veiculo <- sub("(, ed\\.|\\. ).*$", "", veiculo)
  } else if (pv > 0) {
    # Periódico: "Título. Revista. , v.30, p.1, 2026." -> último ". " antes de "v."
    antes <- sub("[.,[:space:]]+$", "", substr(resto, 1, pv - 1))
    pts <- gregexpr("\\. ", antes)[[1]]
    if (pts[1] > 0) {
      k <- max(pts)
      titulo <- substr(antes, 1, k - 1)
      veiculo <- substring(antes, k + 2)
    } else titulo <- antes
  } else {
    titulo <- sub("[.[:space:]]*,\\s*(19|20)\\d{2}(\\..*)?$", "", resto)
    # Página pública: "Título. 2023." / "Título. 2021; Tema: ..." / "Título. 2020, Brasil. Patente: ..."
    titulo <- sub("\\.+\\s+(19|20)\\d{2}(\\s*[.;,].*)?$", "", titulo)
  }
  # Página pública: o último autor termina em " . " ("ZAITSEV, V. . Título")
  titulo <- sub("^[.;,[:space:]]+", "", titulo)
  # Organizadores: "ROCHA, J. A. (Org.) . Título" -> "(Org.)" volta para os autores
  autores <- sa$autores
  rx_org <- "^\\((Orgs?|Eds?|Coords?)\\.?\\)\\s*\\.?\\s*"
  if (grepl(rx_org, titulo)) {
    autores <- squish(paste(autores, regmatches(titulo, regexpr("^\\([^()]*\\)", titulo))))
    titulo <- sub(rx_org, "", titulo)
  }
  titulo <- sub("[.[:space:]]+$", "", titulo)
  data.frame(
    autores = autores, titulo = squish(sub("[.]$", "", titulo)),
    veiculo = squish(veiculo), ano = extrair_ano(p),
    natureza = natureza, doi = extrair_doi(texto), url = extrair_url(sr$refs),
    idioma = sub("^\\s*([^.]+)\\..*$", "\\1", sr$refs),
    revisar = !sa$ok, stringsAsFactors = FALSE
  )
}

parse_orientacao <- function(texto) {
  sr <- separar_referencias(texto)
  p <- sr$principal
  rx <- "^(.+?)\\.+\\s+(.*?)\\.*\\s+((?:19|20)\\d{2})\\.\\s+(.+)$"
  ok <- grepl(rx, p, perl = TRUE)
  aluno <- ifelse(ok, sub(rx, "\\1", p, perl = TRUE), NA)
  titulo <- ifelse(ok, sub(rx, "\\2", p, perl = TRUE), NA)
  ano <- ifelse(ok, as.integer(sub(rx, "\\3", p, perl = TRUE)), extrair_ano(p))
  cauda <- ifelse(ok, sub(rx, "\\4", p, perl = TRUE), p)
  financ <- ifelse(grepl("Inst\\. financiadora:", cauda),
                   squish(sub("^.*Inst\\. financiadora:\\s*", "", cauda)), NA)
  cauda <- sub("\\.\\s*Inst\\. financiadora:.*$", "", cauda)
  curso <- ifelse(grepl("\\(([^()]+)\\)", cauda), sub("^[^(]*\\(([^()]+)\\).*$", "\\1", cauda), NA)
  inst <- ifelse(grepl(" - ", cauda), sub("^.*? - ", "", cauda), NA)
  data.frame(aluno = squish(aluno), titulo = squish(titulo), ano = ano,
             curso = curso, instituicao = squish(sub("\\.$", "", inst)),
             financiadora = financ, revisar = !ok, stringsAsFactors = FALSE)
}

parse_banca <- function(texto) {
  sr <- separar_referencias(texto)
  p <- sr$principal
  rx <- "^(.*?)\\.?\\s*Participação em banca de (.+?)\\.\\s+(.+),\\s*((?:19|20)\\d{2})\\.\\s*(.*)$"
  # Página pública: "... Participação em banca de ALUNO. Título. 2024. Dissertação (Mestrado em X) - Instituição."
  # (às vezes sem espaço entre o nome e o título: "de Fulana Silva.Título")
  rx_web <- "^(.*?)\\.?\\s*Participação em banca de (.+?)\\.(?:\\s+|(?=[\\p{Lu}\"“]))(.+?)\\.?\\s+((?:19|20)\\d{2})\\.\\s*(.*)$"
  ok_pdf <- grepl(rx, p, perl = TRUE)
  ok_web <- !ok_pdf & grepl(rx_web, p, perl = TRUE)
  ok <- ok_pdf | ok_web
  r <- ifelse(ok_web, rx_web, rx)
  parte <- function(k) ifelse(ok, mapply(function(x, re) sub(re, k, x, perl = TRUE), p, r, USE.NAMES = FALSE), NA)
  cauda <- ifelse(ok, parte("\\5"), "")
  # PDF: "(Curso) Instituição"; página pública: "Dissertação (Mestrado em Curso) - Instituição"
  curso <- ifelse(grepl("^\\(", cauda), sub("^\\(([^()]+)\\).*$", "\\1", cauda), NA)
  par_web <- regmatches(cauda, regexpr("\\(([^()]|\\([^()]*\\))+\\)", cauda))
  curso_web <- rep(NA_character_, length(cauda))
  tem_par <- regexpr("\\(([^()]|\\([^()]*\\))+\\)", cauda) > 0
  curso_web[tem_par] <- sub("^[[:alpha:]/]+\\s+em\\s+", "", gsub("^\\(|\\)$", "", par_web))
  curso <- ifelse(ok_web, curso_web, curso)
  inst <- ifelse(ok_web, ifelse(grepl(" - ", cauda), sub("^.*?\\) - ", "", cauda), ""),
                 sub("^\\([^()]*\\)\\s*", "", cauda))
  inst <- squish(sub("\\.$", "", inst))
  titulo <- ifelse(ok, squish(parte("\\3")), squish(sub(",\\s*(19|20)\\d{2}\\..*$", "", p)))
  membros <- ifelse(ok, squish(parte("\\1")), NA)
  aluno <- ifelse(ok, squish(parte("\\2")), NA)
  ano <- ifelse(ok, as.integer(parte("\\4")), extrair_ano(p))
  # Comissão julgadora na página pública: "AUTORES. Título. 2024. Instituição."
  rx_com <- "^(.+?)\\.*\\s+((?:19|20)\\d{2})\\.\\s*(.*)$"
  com <- which(!ok & grepl("\\.\\s+(19|20)\\d{2}\\.(\\s|$)", p))
  for (i in com) {
    sa <- separar_autores(p[i])
    if (!sa$ok || !grepl(rx_com, sa$resto, perl = TRUE)) next
    membros[i] <- sa$autores
    titulo[i] <- squish(sub("[.[:space:]]+$", "", sub(rx_com, "\\1", sa$resto, perl = TRUE)))
    i_inst <- squish(sub("\\.$", "", sub(rx_com, "\\3", sa$resto, perl = TRUE)))
    inst[i] <- i_inst
    ano[i] <- as.integer(sub(rx_com, "\\2", sa$resto, perl = TRUE))
    ok[i] <- TRUE
  }
  data.frame(
    membros = membros,
    aluno = aluno, titulo = titulo, ano = ano,
    curso = curso, instituicao = ifelse(nzchar(inst), inst, NA),
    revisar = !ok, stringsAsFactors = FALSE)
}

# ---- Blocos não numerados -----------------------------------------------------

parse_identificacao <- function(linhas) {
  tx <- trimws(linhas)
  nome <- tx[which(nzchar(tx))[1]]
  id <- sub(".*lattes\\.cnpq\\.br/(\\d{16}).*", "\\1", grep("lattes\\.cnpq\\.br/\\d{16}", tx, value = TRUE)[1])
  atu <- sub(".*em (\\d{2}/\\d{2}/\\d{4}).*", "\\1", grep("Última atualização do currículo", tx, value = TRUE)[1])
  i0 <- grep("Última atualização do currículo", tx)[1]
  i1 <- which(tx == "Identificação")[1]
  resumo <- if (!is.na(i0) && !is.na(i1)) juntar_linhas(tx[(i0 + 1):(i1 - 1)]) else NA
  resumo <- squish(sub("\\(Texto informado pelo autor\\)", "", resumo))
  # "Nome em citações bibliográficas" (até 4 linhas de continuação)
  j <- grep("^Nome em\\s", tx)[1]
  citas <- character()
  if (!is.na(j)) {
    bloco <- tx[j:min(j + 10, length(tx))]
    fim <- which(!nzchar(bloco))[1]
    bloco <- bloco[seq_len(if (is.na(fim)) length(bloco) else fim - 1)]
    bloco <- sub("^(Nome em|citações|bibliográficas)\\s+", "", bloco)
    citas <- squish(strsplit(paste(bloco, collapse = ""), ";", fixed = TRUE)[[1]])
  }
  list(
    docente = data.frame(lattes_id = id, nome = nome,
                         atualizacao = as.Date(atu, "%d/%m/%Y"),
                         resumo = resumo, stringsAsFactors = FALSE),
    nomes_citacao = unique(citas[nzchar(citas)])
  )
}

# Blocos que começam por "AAAA - AAAA|Atual   Texto" (projetos, formação).
blocos_por_periodo <- function(tx) {
  rx <- "^(\\d{4})\\s*-\\s*(\\d{4}|Atual)\\s{2,}(.+)$"
  ini <- grep(rx, tx)
  if (!length(ini)) return(list())
  fim <- c(ini[-1] - 1, length(tx))
  Map(function(a, b) {
    list(inicio = as.integer(sub(rx, "\\1", tx[a])),
         fim = suppressWarnings(as.integer(sub(rx, "\\2", tx[a]))),
         linhas = c(sub(rx, "\\3", tx[a]), tx[seq_len(b - a) + a]))
  }, ini, fim)
}

campo <- function(texto, nome, proximos) {
  rx <- paste0(nome, ":\\s*(.*?)\\s*(", paste0(proximos, ":", collapse = "|"), "|$)")
  m <- regmatches(texto, regexec(rx, texto, perl = TRUE))[[1]]
  if (length(m) < 2 || !nzchar(m[2])) NA_character_ else squish(m[2])
}

parse_projetos <- function(seg) {
  tx <- seg$texto[seg$bloco == "Projetos"]
  tx <- tx[!tx %in% c("Projetos", "Projetos de", "pesquisa", "desenvolvimento",
                      "tecnológico", "Projeto de", "extensão", "Projetos de pesquisa")]
  rotulos <- c("Descrição", "Situação", "Natureza", "Alunos envolvidos",
               "Integrantes", "Financiador\\(es\\)", "Número de produções C, ?T ?& ?A",
               "Número de orientações")
  bl <- blocos_por_periodo(tx)
  out <- lapply(bl, function(b) {
    t <- juntar_linhas(b$linhas)
    pos <- regexpr(paste0("(", paste(rotulos, collapse = "|"), "):"), t)
    titulo <- if (pos > 0) substr(t, 1, pos - 1) else t
    data.frame(
      inicio = b$inicio, fim = b$fim, titulo = squish(titulo),
      descricao = campo(t, "Descrição", rotulos[-1]),
      situacao = campo(t, "Situação", rotulos[-2]),
      natureza = campo(t, "Natureza", rotulos[-3]),
      integrantes = gsub("\\s*;\\s*;\\s*", "; ", campo(t, "Integrantes", rotulos[-5])),
      financiadores = campo(t, "Financiador\\(es\\)", rotulos[-6]),
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  # "Projetos" aparece de novo dentro de "Inovação": remove duplicatas
  out[!duplicated(paste(out$inicio, normalizar_titulo(out$titulo))), , drop = FALSE]
}

parse_formacao <- function(seg) {
  tx <- seg$texto[seg$bloco == "Formação acadêmica/titulação"]
  bl <- blocos_por_periodo(tx[tx != "Formação acadêmica/titulação"])
  do.call(rbind, lapply(bl, function(b) {
    t <- juntar_linhas(b$linhas)
    nivel <- sub("^(\\S+).*$", "\\1", t)
    data.frame(inicio = b$inicio, fim = b$fim, nivel = nivel,
               curso = squish(sub("\\..*$", "", t)),
               instituicao = squish(sub("^[^.]*\\.\\s*([^,]+,[^,]+).*$", "\\1", t)),
               stringsAsFactors = FALSE)
  }))
}

parse_premios <- function(seg) {
  tx <- seg$texto[seg$bloco == "Prêmios e títulos"]
  rx <- "^((?:19|20)\\d{2})\\s{2,}(.+)$"
  ini <- grep(rx, tx, perl = TRUE)
  if (!length(ini)) return(data.frame(ano = integer(), descricao = character()))
  fim <- c(ini[-1] - 1, length(tx))
  do.call(rbind, Map(function(a, b) {
    data.frame(ano = as.integer(sub(rx, "\\1", tx[a], perl = TRUE)),
               descricao = juntar_linhas(c(sub(rx, "\\2", tx[a], perl = TRUE), tx[seq_len(b - a) + a])),
               stringsAsFactors = FALSE)
  }, ini, fim))
}

parse_linhas_pesquisa <- function(seg) {
  tx <- seg$texto[seg$bloco == "Linhas de pesquisa"]
  ini <- grep("^\\d{1,3}\\.\\s+\\S", tx)
  if (!length(ini)) return(data.frame(linha = character(), objetivos = character()))
  fim <- c(ini[-1] - 1, length(tx))
  do.call(rbind, Map(function(a, b) {
    t <- juntar_linhas(c(sub("^\\d+\\.\\s+", "", tx[a]), tx[seq_len(b - a) + a]))
    data.frame(linha = squish(sub("\\s*Objetivos:.*$", "", t)),
               objetivos = if (grepl("Objetivos:", t)) squish(sub("^.*Objetivos:\\s*", "", sub("\\s*Áreas do conhecimento:.*$", "", t))) else NA,
               stringsAsFactors = FALSE)
  }, ini, fim))
}

# Bloco "Citações": totais por base (Web of Science, SCOPUS, Google Scholar...).
parse_citacoes <- function(linhas) {
  tx <- trimws(linhas)
  i <- grep("^Total de trabalhos:", tx)
  if (!length(i)) return(data.frame(base = character(), trabalhos = integer(), citacoes = integer(), fator_h = integer()))
  num <- function(rx, t) suppressWarnings(as.integer(sub(paste0(".*", rx, "\\s*(\\d+).*"), "\\1", ifelse(grepl(rx, t), t, NA))))
  base <- vapply(i, function(k) { j <- rev(which(nzchar(tx[seq_len(k - 1)])))[1]; tx[j] }, "")
  data.frame(base = base, trabalhos = num("Total de trabalhos:", tx[i]),
             citacoes = num("Total de citações:", tx[i]), fator_h = num("Fator H:", tx[i]),
             stringsAsFactors = FALSE)
}

# ---- Blocos que o template original não cobre -------------------------------

linhas_do_bloco <- function(seg, bloco) {
  tx <- seg$texto[seg$bloco == bloco]
  tx[tx != bloco]
}

# "Revisor de periódico" / "Membro de corpo editorial": "2019 - Atual   NOME"
parse_vinculo_periodico <- function(seg, bloco) {
  tx <- linhas_do_bloco(seg, bloco)
  rx <- "^(\\d{4})\\s*-\\s*(\\d{4}|Atual)\\s{2,}(.+)$"
  tx <- grep(rx, tx, value = TRUE)
  data.frame(inicio = as.integer(sub(rx, "\\1", tx)),
             fim = suppressWarnings(as.integer(sub(rx, "\\2", tx))),
             periodico = squish(sub(rx, "\\3", tx)), stringsAsFactors = FALSE)
}

# "Membro de comitê de assessoramento" / "Revisor de projeto de fomento":
# "2018 - 2024   Agência de fomento: INEP"
parse_vinculo_fomento <- function(seg, bloco) {
  df <- parse_vinculo_periodico(seg, bloco)
  names(df)[names(df) == "periodico"] <- "agencia"
  df$agencia <- squish(sub("^Agência de fomento:\\s*", "", df$agencia))
  df
}

parse_areas_atuacao <- function(seg) {
  tx <- linhas_do_bloco(seg, "Áreas de atuação")
  ini <- grep("^\\d{1,2}\\.\\s+", tx)
  if (!length(ini)) return(data.frame(area = character()))
  fim <- c(ini[-1] - 1, length(tx))
  data.frame(area = unlist(Map(function(a, b) juntar_linhas(c(sub("^\\d+\\.\\s+", "", tx[a]), tx[seq_len(b - a) + a])), ini, fim)),
             stringsAsFactors = FALSE)
}

parse_idiomas <- function(seg) {
  tx <- linhas_do_bloco(seg, "Idiomas")
  rx <- "^(\\S+)\\s{2,}(.+)$"
  tx <- grep(rx, tx, value = TRUE)
  data.frame(idioma = sub(rx, "\\1", tx), proficiencia = squish(gsub(" ,", ",", sub(rx, "\\2", tx))),
             stringsAsFactors = FALSE)
}

parse_formacao_complementar <- function(seg) {
  tx <- linhas_do_bloco(seg, "Formação complementar")
  rx <- "^(\\d{4})(?:\\s*-\\s*(\\d{4}|Atual))?\\s{2,}(.+)$"
  ini <- grep(rx, tx, perl = TRUE)
  if (!length(ini)) return(data.frame(ano = integer(), curso = character(), instituicao = character()))
  fim <- c(ini[-1] - 1, length(tx))
  do.call(rbind, Map(function(a, b) {
    t <- juntar_linhas(c(sub(rx, "\\3", tx[a], perl = TRUE), tx[seq_len(b - a) + a]))
    f <- sub(rx, "\\2", tx[a], perl = TRUE)
    data.frame(ano = as.integer(if (nzchar(f) && f != "Atual") f else sub(rx, "\\1", tx[a], perl = TRUE)),
               curso = squish(sub("[.[:space:]]+$", "", sub("\\.\\s(?!.*\\.\\s).*$", "", t, perl = TRUE))),
               instituicao = squish(sub("^.*\\.\\s", "", t)), stringsAsFactors = FALSE)
  }, ini, fim))
}

# "Atuação profissional": cabeçalho "2Instituto X - SIGLA" seguido de vínculos.
parse_atuacao <- function(seg) {
  tx <- linhas_do_bloco(seg, "Atuação profissional")
  inst <- ""; out <- list(); atual <- NULL
  rx_v <- "^(\\d{4})\\s*-\\s*(\\d{4}|Atual)\\s+Vínculo:\\s*(.+)$"
  fecha <- function() if (!is.null(atual)) out[[length(out) + 1]] <<- atual
  for (l in tx) {
    if (grepl("^\\d{1,2}[^0-9 /].+ - \\S+$", l)) {
      fecha(); atual <- NULL; inst <- sub("^\\d{1,2}", "", l)
    } else if (grepl(rx_v, l)) {
      fecha()
      atual <- list(instituicao = inst, inicio = as.integer(sub(rx_v, "\\1", l)),
                    fim = suppressWarnings(as.integer(sub(rx_v, "\\2", l))), texto = sub(rx_v, "\\3", l))
    } else if (!is.null(atual) && nzchar(l) && !grepl("^(Atividades|Outras informações:)", l)) {
      if (grepl("^(\\d{2}/)?\\d{4}", l)) { fecha(); atual <- NULL } else atual$texto <- paste(atual$texto, l)
    } else if (!nzchar(l) && !is.null(atual)) { fecha(); atual <- NULL }
  }
  fecha()
  if (!length(out)) return(data.frame(instituicao = character()))
  df <- do.call(rbind, lapply(out, as.data.frame, stringsAsFactors = FALSE))
  df$vinculo <- squish(sub("\\s*,.*$", "", df$texto))
  df$enquadramento <- vapply(df$texto, function(t) campo(t, "Enquadramento funcional", c("Carga horária", "Regime")), "")
  df$enquadramento <- sub("\\s*,$", "", df$enquadramento)
  df$texto <- NULL
  df
}

parse_outras_informacoes <- function(seg) {
  tx <- linhas_do_bloco(seg, "Outras informações relevantes")
  tx <- sub("^\\d+\\s{2,}", "", tx)
  tx <- tx[nzchar(tx) & !grepl("^(Este arquivo|informações inseridas|Página gerada)", tx)]
  data.frame(informacao = squish(tx), stringsAsFactors = FALSE)
}

parse_totais <- function(seg) {
  tx <- seg$texto[seg$bloco == "Totais de produção"]
  rx <- "^(.+?)\\s{2,}(\\d+)$"
  tx <- grep(rx, tx, value = TRUE)
  data.frame(item = sub(rx, "\\1", tx), n = as.integer(sub(rx, "\\2", tx)),
             stringsAsFactors = FALSE)
}

# Inventário: todas as seções encontradas no PDF, com nº de linhas/itens.
# Serve para descobrir seções que o site ainda não mostra.
cobertura_secoes <- function(seg, itens) {
  s <- seg[nzchar(seg$bloco) & nzchar(seg$texto), ]
  chave <- ifelse(nzchar(s$secao), paste(s$bloco, s$grupo, s$secao, sep = " > "), s$bloco)
  chave <- gsub(" >  > ", " > ", chave)
  cont <- as.data.frame(table(secao = chave), stringsAsFactors = FALSE)
  names(cont)[2] <- "linhas"
  ik <- gsub(" >  > ", " > ", paste(itens$bloco, itens$grupo, itens$secao, sep = " > "))
  cont$itens <- as.integer(table(factor(ik, levels = cont$secao)))
  cont
}

# ---- Função principal --------------------------------------------------------

#' Lê um Currículo Lattes em PDF e devolve a lista padrão (esquema_lattes()).
ler_lattes_pdf <- function(path) {
  linhas <- ler_linhas_pdf(path)
  seg <- segmentar_linhas(linhas)
  ident <- parse_identificacao(linhas)
  lid <- ident$docente$lattes_id
  itens <- extrair_itens_numerados(seg)
  if (is.null(itens) || !nrow(itens)) stop("Nenhum item numerado encontrado: o PDF é a impressão do Lattes?")

  # Diagnóstico: numeração 1..n de cada seção precisa estar completa.
  chave <- paste(itens$bloco, itens$grupo, itens$secao, sep = " > ")
  diag <- do.call(rbind, lapply(split(itens$numero, chave), function(v)
    data.frame(esperado = max(v), extraido = length(unique(v)))))
  diag$secao <- rownames(diag); rownames(diag) <- NULL

  is_prod <- itens$bloco %in% c("Produção", "Inovação", "Educação e Popularização de C&T") |
    (itens$bloco == "Eventos" & grepl("Organização", itens$secao))
  is_ori <- itens$bloco == "Orientações e Supervisões"
  is_ban <- itens$bloco == "Bancas"
  is_evt <- itens$bloco == "Eventos"

  cbind_safe <- function(a, b) if (nrow(a)) cbind(a, b) else a
  prod <- itens[is_prod, ]
  prod <- cbind_safe(prod, do.call(rbind, lapply(prod$texto, parse_referencia, ident$nomes_citacao)))
  ori <- itens[is_ori, ]
  ori <- cbind_safe(ori, do.call(rbind, lapply(ori$texto, parse_orientacao)))
  ban <- itens[is_ban, ]
  ban <- cbind_safe(ban, do.call(rbind, lapply(ban$texto, parse_banca)))
  evt <- itens[is_evt & !grepl("Organização", itens$secao), ]
  if (nrow(evt)) evt$ano <- extrair_ano(evt$texto)

  add_id <- function(df) { if (!is.null(df) && nrow(df)) df$lattes_id <- lid; df }
  out <- list(
    docente = transform(ident$docente, fonte = "pdf", arquivo = basename(path)),
    nomes_citacao = data.frame(lattes_id = lid, nome = ident$nomes_citacao),
    formacao = add_id(parse_formacao(seg)),
    premios = add_id(parse_premios(seg)),
    linhas_pesquisa = add_id(parse_linhas_pesquisa(seg)),
    projetos = add_id(parse_projetos(seg)),
    producao = add_id(prod),
    orientacoes = add_id(ori),
    bancas = add_id(ban),
    eventos = add_id(evt),
    totais = add_id(parse_totais(seg)),
    citacoes = add_id(parse_citacoes(linhas)),
    revisor_periodico = add_id(parse_vinculo_periodico(seg, "Revisor de periódico")),
    corpo_editorial = add_id(parse_vinculo_periodico(seg, "Membro de corpo editorial")),
    comite_assessoramento = add_id(parse_vinculo_fomento(seg, "Membro de comitê de assessoramento")),
    revisor_fomento = add_id(parse_vinculo_fomento(seg, "Revisor de projeto de fomento")),
    areas_atuacao = add_id(parse_areas_atuacao(seg)),
    idiomas = add_id(parse_idiomas(seg)),
    formacao_complementar = add_id(parse_formacao_complementar(seg)),
    atuacao = add_id(parse_atuacao(seg)),
    outras_informacoes = add_id(parse_outras_informacoes(seg)),
    cobertura = add_id(cobertura_secoes(seg, itens)),
    diagnostico = add_id(diag)
  )
  validar_esquema(out)
}
