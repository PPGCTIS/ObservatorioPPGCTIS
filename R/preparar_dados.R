# Lê os currículos e prepara todas as tabelas usadas pelo site.
# Função pura em relação ao site: recebe a config, devolve uma lista.

preparar_dados <- function(cfg) {
  dados <- ler_pasta_lattes(cfg$pastas$curriculos)
  nomes <- stats::setNames(dados$docente$nome, dados$docente$lattes_id)
  com_docente <- function(df) { if (!is.null(df) && nrow(df)) df$docente <- unname(nomes[df$lattes_id]); df }
  for (t in setdiff(names(dados), c("docente", "arquivos", "nomes_citacao"))) dados[[t]] <- com_docente(dados[[t]])

  # Completude (usa a produção ANTES do filtro de período e da deduplicação)
  dados$completude <- com_docente(verificar_completude(dados))
  dados$status <- status_curriculos(dados, cfg$periodo$inicio %||% 1900, cfg$dias_cv_desatualizado)

  # ---- Produção ----
  prod <- dados$producao
  names(prod)[names(prod) == "grupo"] <- "grupo_lattes"
  prod$aba <- classificar_producao(prod$secao, prod$natureza)
  prod$divulgacao <- prod$bloco == "Educação e Popularização de C&T"
  prod <- merge(prod, abas_producao, by = "aba", all.x = TRUE)
  # marca divulgação antes de deduplicar (o mesmo item aparece em 2 blocos)
  chave_div <- paste(prod$ano, normalizar_titulo(prod$titulo))
  div <- unique(chave_div[prod$divulgacao])
  # a cópia em "Educação e Popularização" só fica se o item não existir em
  # outro bloco (no .txt copiado a seção dela pode vir trocada)
  prod <- prod[!(prod$divulgacao & chave_div %in% chave_div[!prod$divulgacao]), ]
  prod <- deduplicar_producao(prod)
  prod$divulgacao <- paste(prod$ano, normalizar_titulo(prod$titulo)) %in% div
  p <- cfg$periodo
  if (!is.null(p$inicio)) prod <- prod[is.na(prod$ano) | prod$ano >= p$inicio, ]
  if (!is.null(p$fim))    prod <- prod[is.na(prod$ano) | prod$ano <= p$fim, ]
  dados$producao <- prod[order(-prod$ano, prod$titulo), ]

  # ---- Projetos ----
  if (!is.null(dados$projetos) && nrow(dados$projetos))
    dados$projetos$natureza <- normalizar_natureza_projeto(dados$projetos$natureza)

  # ---- Orientações ----
  ori <- dados$orientacoes
  if (nrow(ori)) {
    ori <- cbind(ori, classificar_orientacao(ori$secao))
    ori$situacao <- ifelse(grepl("andamento", ori$grupo), "em andamento", "concluída")
    na_inst <- grepl(cfg$programa$filtro_instituicao, ori$instituicao, perl = TRUE)
    ori$do_programa <- grepl(cfg$programa$filtro_curso, ori$curso, perl = TRUE) |
      (!is.null(cfg$programa$filtro_curso_curto) & na_inst &
         grepl(cfg$programa$filtro_curso_curto %||% "^$", ori$curso, perl = TRUE)) |
      (ori$nivel == "pos_doutorado" & na_inst)
    ori$do_programa[is.na(ori$do_programa)] <- FALSE
    dados$orientacoes <- ori
  }
  if (nrow(dados$bancas)) {
    dados$bancas$tipo <- ifelse(grepl("comissões julgadoras", dados$bancas$grupo), "comissao", "trabalho")
  }
  dados$cobertura <- anotar_cobertura(dados$cobertura)
  dados$gerado_em <- Sys.time()
  dados$config <- cfg
  dados
}

`%||%` <- function(a, b) if (is.null(a)) b else a

exportar_csv <- function(dados, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  csv <- function(df, cols, arq) {
    if (is.null(df) || !nrow(df)) return(invisible())
    cols <- intersect(cols, names(df))
    utils::write.csv(df[cols], file.path(dir, arq), row.names = FALSE, fileEncoding = "UTF-8", na = "")
  }
  csv(dados$docente, c("lattes_id", "nome", "atualizacao", "fonte"), "docentes.csv")
  csv(dados$producao, c("grupo", "rotulo", "ano", "titulo", "autores", "veiculo", "doi", "url", "docentes_programa", "secao", "revisar"), "producao.csv")
  csv(dados$orientacoes, c("docente", "situacao", "nivel", "papel", "aluno", "titulo", "ano", "curso", "instituicao", "financiadora", "do_programa"), "orientacoes.csv")
  csv(dados$bancas, c("docente", "tipo", "secao", "aluno", "titulo", "ano", "curso", "instituicao"), "bancas.csv")
  csv(dados$projetos, c("docente", "inicio", "fim", "titulo", "natureza", "situacao", "financiadores", "integrantes"), "projetos.csv")
  csv(dados$status, c("nome", "lattes_id", "atualizacao", "status", "faltando"), "status_curriculos.csv")
  list.files(dir, pattern = "\\.csv$")
}
