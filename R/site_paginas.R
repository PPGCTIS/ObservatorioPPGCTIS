# Estrutura do site: páginas, seções e de onde vem cada dado.
# Para incluir/remover uma seção, edite definir_paginas().

slug <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", x))
}

secao <- function(titulo, render, novo = FALSE) list(titulo = titulo, id = slug(titulo), render = render, novo = novo)

# ---- Construtores de seção: cada um devolve function(dados) -> list(conteudo, n, tabela)

r_tabela <- function(df, colunas, rotulos, fonte_txt, vazio_txt = "Nenhum registro nos currículos lidos.", nota = NULL) {
  if (is.null(df) || !nrow(df)) return(list(conteudo = div(class = "vazio", icone("inbox"), " ", vazio_txt), n = 0))
  list(conteudo = tagList(nota, tabela(df, colunas, rotulos), fonte(fonte_txt)), n = nrow(df), tabela = TRUE)
}

sec_producao <- function(aba) function(dados) {
  p <- dados$producao[dados$producao$aba == aba, , drop = FALSE]
  if (nrow(p)) {
    p$doi_link <- link_doi(p$doi)
    p$titulo_fmt <- ifelse(p$revisar, paste(p$titulo, badge("revisar", "warning")), p$titulo)
  }
  r_tabela(p, c("ano", "titulo_fmt", "autores", "veiculo", "doi_link", "docentes_programa"),
           c("Ano", "Título", "Autores", "Veículo", "DOI", "Docente(s) do programa"),
           sprintf("Currículo Lattes dos docentes, %s–%s. Selo \"revisar\": autor e título separados por heurística.",
                   dados$config$periodo$inicio, dados$config$periodo$fim))
}

sec_manual <- function(id, origem) function(dados) {
  arq <- file.path(dados$config$pastas$manual, paste0(id, ".csv"))
  if (file.exists(arq)) {
    df <- utils::read.csv(arq, encoding = "UTF-8", check.names = FALSE)
    if (nrow(df)) return(list(conteudo = tagList(
      DT::datatable(df, rownames = FALSE, class = "table table-sm", options = list(dom = "t", pageLength = 100, language = idioma_dt)),
      fonte(paste(origem, "(preenchimento manual)."))), n = nrow(df), tabela = TRUE))
  }
  list(conteudo = aviso(sprintf("O Lattes não tem esta informação. Origem esperada: <b>%s</b>. Para preencher, crie <code>%s</code>.", origem, arq),
                        "light", "pen-to-square"), n = NA)
}

sec_orientacoes <- function(nivel, situacao = NULL, so_programa = TRUE, fora_do_programa = FALSE) function(dados) {
  o <- dados$orientacoes
  if (nrow(o)) {
    o <- o[o$nivel %in% nivel, , drop = FALSE]
    if (!is.null(situacao)) o <- o[o$situacao %in% situacao, , drop = FALSE]
    if (so_programa) o <- o[o$do_programa, , drop = FALSE]
    if (fora_do_programa) o <- o[!o$do_programa, , drop = FALSE]
    o$situacao_fmt <- ifelse(o$situacao == "concluída", badge("concluída", "success"), badge("em andamento", "info"))
    o <- o[order(-o$ano), ]
  }
  r_tabela(o, c("ano", "aluno", "titulo", "docente", "papel", "situacao_fmt", "curso", "instituicao"),
           c("Ano", "Discente", "Título", "Orientador(a)", "Papel", "Situação", "Curso", "Instituição"),
           "Orientações declaradas no Lattes dos docentes. Discentes cujo orientador não registrou a orientação não aparecem.")
}

# ---- Seções específicas -------------------------------------------------------

r_docentes <- function(dados) {
  d <- dados$docente
  st <- dados$status
  d$lattes <- sprintf('<a href="https://lattes.cnpq.br/%s" target="_blank" rel="noopener">%s</a>', d$lattes_id, "Lattes")
  d$atualizado <- ifelse(st$desatualizado[match(d$lattes_id, st$lattes_id)],
                         badge(format(d$atualizacao, "%d/%m/%Y"), "warning"), format(d$atualizacao, "%d/%m/%Y"))
  fm <- dados$formacao
  if (!is.null(fm) && nrow(fm)) {
    fm$r <- match(fm$nivel, c("Pós-Doutorado", "Doutorado", "Mestrado", "Especialização", "Graduação"))
    fm <- fm[order(fm$lattes_id, fm$r), ]; fm <- fm[!duplicated(fm$lattes_id), ]
    d$titulacao <- paste0(fm$curso, " (", fm$fim, ")")[match(d$lattes_id, fm$lattes_id)]
  } else d$titulacao <- NA
  r_tabela(d, c("nome", "titulacao", "lattes", "atualizado"),
           c("Nome", "Maior titulação", "Currículo", "Atualização do CV"),
           sprintf("Currículo Lattes. Data em destaque: CV sem atualização há mais de %d dias.", dados$config$dias_cv_desatualizado))
}

r_linhas <- function(dados) {
  arq <- file.path(dados$config$pastas$manual, "linhas_pesquisa.csv")
  if (!file.exists(arq))
    return(r_tabela(dados$linhas_pesquisa, c("linha", "objetivos", "docente"), c("Linha", "Objetivos", "Docente"),
           "Linhas declaradas no Lattes de cada docente.",
           nota = aviso("Estas são as linhas <b>de cada docente</b>, não as linhas oficiais do programa. Para mostrar as oficiais, crie <code>data/manual/linhas_pesquisa.csv</code>.", "warning", "triangle-exclamation")))
  lp <- utils::read.csv(arq, encoding = "UTF-8", check.names = FALSE)
  linhas <- unique(lp[["Linha"]])
  cartoes <- lapply(seq_along(linhas), function(i) {
    sub <- lp[lp[["Linha"]] == linhas[i], , drop = FALSE]
    bslib::card(class = "linha-pesquisa",
      bslib::card_header(tags$span(class = "text-muted me-2", paste0("Linha ", i)), tags$strong(linhas[i])),
      bslib::card_body(
        tags$p(sub[["Descrição da linha"]][1]),
        tags$h6(class = "mt-2", sprintf("Projetos associados (%d)", nrow(sub))),
        tags$ul(class = "list-unstyled mb-0", lapply(seq_len(nrow(sub)), function(j) tags$li(class = "mb-3",
          tags$strong(sub[["Projeto associado"]][j]),
          tags$div(class = "small", sub[["Descrição do projeto"]][j]),
          tags$div(class = "small text-muted mt-1", icone("users"), " ",
                   gsub(";\\s*", ", ", sub[["Docentes"]][j])))))))
  })
  list(conteudo = tagList(bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, lg = 6), !!!cartoes),
                          fonte("Projeto Pedagógico do Curso (PPC) e proposta enviada à CAPES (APCN) (preenchimento manual).")),
       n = length(linhas))
}

# Lista de links mantida em data/manual/<id>.csv (colunas por posição: título, link, descrição).
r_links <- function(id, origem, grupo = NULL) function(dados) {
  arq <- file.path(dados$config$pastas$manual, paste0(id, ".csv"))
  if (!file.exists(arq)) return(sec_manual(id, origem)(dados))
  df <- utils::read.csv(arq, encoding = "UTF-8", check.names = FALSE, colClasses = "character")
  names(df)[1:3] <- c("titulo", "link", "descricao")
  if (!is.null(grupo)) df <- df[df[["Grupo"]] %in% grupo, , drop = FALSE]
  df <- df[grepl("^(https://|arquivos/)", df$link), , drop = FALSE]
  if (!nrow(df)) return(sec_manual(id, origem)(dados))
  itens <- lapply(seq_len(nrow(df)), function(i)
    tags$a(class = "list-group-item list-group-item-action d-flex gap-3 align-items-start",
           href = df$link[i], target = "_blank", rel = "noopener",
           span(class = "text-success", icone("arrow-up-right-from-square")),
           div(tags$strong(df$titulo[i]),
               if (!is.na(df$descricao[i]) && nzchar(df$descricao[i])) div(class = "small text-muted", df$descricao[i]))))
  list(conteudo = tagList(div(class = "list-group mb-2", itens), fonte(paste(origem, "(preenchimento manual)."))),
       n = nrow(df))
}

r_projetos <- function(naturezas) function(dados) {
  pj <- dados$projetos
  if (nrow(pj)) {
    pj <- pj[pj$natureza %in% naturezas, , drop = FALSE]
    pj$periodo <- paste(pj$inicio, "–", ifelse(is.na(pj$fim), "atual", pj$fim))
    pj$situacao_fmt <- ifelse(is.na(pj$fim), badge("em andamento", "info"), badge("concluído", "success"))
  }
  r_tabela(pj, c("periodo", "titulo", "situacao_fmt", "financiadores", "docente"),
           c("Período", "Projeto", "Situação", "Financiadores", "Docente"), "Currículo Lattes (todos os anos).")
}

r_financiadores <- function(dados) {
  f <- trimws(unlist(strsplit(stats::na.omit(dados$projetos$financiadores), ",\\s*(?=[A-Z][a-z])", perl = TRUE)))
  f <- f[nzchar(f)]
  if (!length(f)) return(r_tabela(NULL))
  t <- as.data.frame(sort(table(f), decreasing = TRUE), stringsAsFactors = FALSE)
  names(t) <- c("financiador", "projetos")
  r_tabela(t, c("financiador", "projetos"), c("Financiador", "Projetos"),
           "Menções nos projetos do Lattes. O Lattes não informa valores.")
}

r_bancas <- function(tipo) function(dados) {
  b <- dados$bancas
  if (nrow(b)) b <- b[b$tipo == tipo, ]
  r_tabela(b[order(-b$ano), ], c("ano", "secao", "aluno", "titulo", "instituicao", "docente"),
           c("Ano", "Tipo", "Candidato(a)", "Título", "Instituição", "Docente"),
           "Currículo Lattes. Inclui bancas em outros programas e instituições.")
}

r_simples <- function(tabela_nome, colunas, rotulos, fonte_txt, ordem = NULL) function(dados) {
  df <- dados[[tabela_nome]]
  if (!is.null(ordem) && !is.null(df) && nrow(df)) df <- df[order(-df[[ordem]]), ]
  r_tabela(df, colunas, rotulos, fonte_txt)
}

r_divulgacao <- function(dados) {
  p <- dados$producao[dados$producao$divulgacao, , drop = FALSE]
  r_tabela(p, c("ano", "titulo", "autores", "rotulo"), c("Ano", "Título", "Autores", "Tipo"),
           "Itens do bloco \"Educação e Popularização de C&T\" do Lattes.")
}

r_eventos <- function(dados) {
  e <- dados$eventos
  r_tabela(e[order(-e$ano), ], c("ano", "texto", "docente"), c("Ano", "Participação", "Docente"), "Currículo Lattes.")
}

# ---- Definição das páginas ---------------------------------------------------------

definir_paginas <- function() {
  M <- sec_manual
  list(
    list(arquivo = "programa.html", titulo = "Programa", icone = "building-columns",
         descricao = "Estrutura, linhas, projetos e financiamento.", secoes = list(
      secao("Missão, visão e valores", M("missao_visao", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Dados básicos do programa", M("area_avaliacao", "Plataforma Sucupira (CAPES), dados básicos do programa")),
      secao("Área de concentração", M("area_concentracao", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Linhas de pesquisa", r_linhas),
      secao("Projetos de pesquisa", r_projetos("Pesquisa")),
      secao("Agendas de pesquisa", M("agendas", "Projeto Pedagógico do Curso (PPC)")),
      secao("Financiadores", r_financiadores),
      secao("Infraestrutura", M("infraestrutura", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Laboratórios de pesquisa", M("laboratorios", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Cursos", M("cursos", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Estrutura curricular", M("estrutura_curricular", "Projeto Pedagógico do Curso (PPC) e APCN 2023 (códigos)")),
      secao("Itinerário formativo", M("itinerario_formativo", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Orientação e corpo docente", M("orientacao_normas", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Processo seletivo para ingresso", M("processo_seletivo", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")),
      secao("Bolsas de estudo", M("bolsas", "Secretaria / agências de fomento")),
      secao("Calendários", M("calendarios", "Portaria IFRJ nº 238/2026-GR, calendário acadêmico de referência da pós-graduação 2027")),
      secao("Turmas", M("turmas", "Plataforma Sucupira (coleta: discentes)")),
      secao("Convênios institucionais", M("convenios", "Pró-reitoria / secretaria")),
      secao("Cooperação entre instituições", M("cooperacao", "Informação da coordenação do programa")),
      secao("Internacionalização", M("internacionalizacao", "Informação da coordenação do programa")),
      secao("Metas do programa", M("metas", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")))),
    list(arquivo = "pessoas.html", titulo = "Pessoas", icone = "users",
         descricao = "Docentes, discentes, egressos e grupos.", secoes = list(
      secao("Secretaria", M("secretaria", "Projeto Pedagógico do Curso (PPC)")),
      secao("Coordenação", M("coordenacao", "Projeto Pedagógico do Curso (PPC)")),
      secao("Docentes", r_docentes),
      secao("Pós-doutorandos", sec_orientacoes("pos_doutorado")),
      secao("Discentes", sec_orientacoes("mestrado", "em andamento")),
      secao("Egressos", sec_orientacoes("mestrado", "concluída")),
      secao("Encerrados", M("encerrados", "Secretaria (desligamentos não constam no Lattes)")),
      secao("Bacharelado", M("bacharelado", "Coordenação do curso de graduação vinculado")),
      secao("Grupos de pesquisa", M("grupos_pesquisa", "Diretório dos Grupos de Pesquisa do CNPq (DGP)")),
      secao("Participantes externos", M("participantes_externos", "Plataforma Sucupira")))),
    list(arquivo = "dissertacoes.html", titulo = "Dissertações", menu = "Dissertações", icone = "graduation-cap",
         descricao = "Dissertações de mestrado e bancas examinadoras do programa.", secoes = list(
      secao("Dissertações", sec_orientacoes("mestrado")),
      secao("Bancas examinadoras", r_bancas("trabalho")))),
    list(arquivo = "bibliografica.html", titulo = "Bibliográfica", icone = "book-open",
         descricao = "Artigos, livros, anais e traduções.", secoes = list(
      secao("Artigo em jornal ou revista", sec_producao("artigo_jornal_revista")),
      secao("Artigo em periódico", sec_producao("artigo_periodico")),
      secao("Livro", sec_producao("livro")),
      secao("Partitura", sec_producao("partitura")),
      secao("Trabalho em anais", sec_producao("trabalho_anais")),
      secao("Tradução", sec_producao("traducao")),
      secao("Outro", sec_producao("outro_bibliografica")))),
    list(arquivo = "tecnica.html", titulo = "Técnica", icone = "screwdriver-wrench",
         descricao = "Produtos, materiais, eventos e serviços técnicos.", secoes = list(
      secao("Apresentação de trabalho", sec_producao("apresentacao_trabalho")),
      secao("Cartas, mapas ou similares", sec_producao("cartas_mapas")),
      secao("Curso de curta duração", sec_producao("curso_curta_duracao")),
      secao("Desenvolvimento de aplicativo", sec_producao("desenv_aplicativo")),
      secao("Desenvolvimento de material didático e instrucional", sec_producao("desenv_material")),
      secao("Desenvolvimento de produto", sec_producao("desenv_produto")),
      secao("Desenvolvimento de técnica", sec_producao("desenv_tecnica")),
      secao("Editoria", sec_producao("editoria")),
      secao("Manutenção de obra artística", sec_producao("manutencao_obra_artistica")),
      secao("Maquete", sec_producao("maquete")),
      secao("Organização de evento", sec_producao("organizacao_evento")),
      secao("Patente", sec_producao("patente")),
      secao("Programa de rádio ou TV", sec_producao("programa_radio_tv")),
      secao("Relatório de pesquisa", sec_producao("relatorio_pesquisa")),
      secao("Serviço técnico", sec_producao("servico_tecnico")),
      secao("Outro", sec_producao("outro_tecnica")))),
    list(arquivo = "atuacao.html", titulo = "Atuação docente", menu = "Atuação", icone = "briefcase",
         descricao = "Itens do Lattes que o template original não mostra.", secoes = list(
      secao("Iniciação científica", sec_orientacoes("iniciacao_cientifica", so_programa = FALSE), novo = TRUE),
      secao("TCC de graduação", sec_orientacoes("tcc", so_programa = FALSE), novo = TRUE),
      secao("Orientações em outros programas", sec_orientacoes(c("mestrado", "doutorado", "especializacao"), so_programa = FALSE, fora_do_programa = TRUE), novo = TRUE),
      secao("Outras orientações", sec_orientacoes("outra", so_programa = FALSE), novo = TRUE),
      secao("Projetos de extensão", r_projetos("Extensão"), novo = TRUE),
      secao("Projetos de desenvolvimento tecnológico", r_projetos("Desenvolvimento"), novo = TRUE),
      secao("Projetos de ensino e outros", r_projetos(c("Ensino", "Outra")), novo = TRUE),
      secao("Participação em eventos", r_eventos, novo = TRUE),
      secao("Comissões julgadoras", r_bancas("comissao"), novo = TRUE),
      secao("Revisão de periódicos", r_simples("revisor_periodico", c("periodico", "inicio", "docente"), c("Periódico", "Desde", "Docente"), "Currículo Lattes.", "inicio"), novo = TRUE),
      secao("Corpo editorial", r_simples("corpo_editorial", c("periodico", "inicio", "docente"), c("Periódico", "Desde", "Docente"), "Currículo Lattes.", "inicio"), novo = TRUE),
      secao("Comitês de assessoramento", r_simples("comite_assessoramento", c("agencia", "inicio", "fim", "docente"), c("Agência de fomento", "Início", "Fim", "Docente"), "Currículo Lattes.", "inicio"), novo = TRUE),
      secao("Revisão de projetos de fomento", r_simples("revisor_fomento", c("agencia", "inicio", "fim", "docente"), c("Agência de fomento", "Início", "Fim", "Docente"), "Currículo Lattes.", "inicio"), novo = TRUE),
      secao("Atuação profissional", r_simples("atuacao", c("instituicao", "vinculo", "enquadramento", "inicio", "fim", "docente"), c("Instituição", "Vínculo", "Função", "Início", "Fim", "Docente"), "Currículo Lattes.", "inicio"), novo = TRUE),
      secao("Formação complementar", r_simples("formacao_complementar", c("ano", "curso", "instituicao", "docente"), c("Ano", "Curso", "Instituição", "Docente"), "Currículo Lattes.", "ano"), novo = TRUE),
      secao("Áreas de atuação", r_simples("areas_atuacao", c("area", "docente"), c("Área", "Docente"), "Currículo Lattes."), novo = TRUE),
      secao("Idiomas", r_simples("idiomas", c("idioma", "proficiencia", "docente"), c("Idioma", "Proficiência", "Docente"), "Currículo Lattes."), novo = TRUE),
      secao("Outras informações", r_simples("outras_informacoes", c("informacao", "docente"), c("Informação", "Docente"), "Currículo Lattes."), novo = TRUE))),
    list(arquivo = "destaques.html", titulo = "Destaques", icone = "star",
         descricao = "Prêmios, citações e divulgação.", secoes = list(
      secao("Egressos de destaque", M("egressos_destaque", "Acompanhamento de egressos")),
      secao("Produção: Engajamento", M("engajamento", "Altmetric / PlumX")),
      secao("Produção: Citações", r_simples("citacoes", c("docente", "base", "trabalhos", "citacoes", "fator_h"), c("Docente", "Base", "Trabalhos", "Citações", "Índice H"), "Valores declarados no Lattes, não consultados nas bases.")),
      secao("Produção: Prestígio do periódico", M("prestigio_periodico", "Qualis/JCR/SJR por ISSN (o Lattes não traz o estrato)")),
      secao("Prêmios", r_simples("premios", c("ano", "descricao", "docente"), c("Ano", "Prêmio ou título", "Docente"), "Currículo Lattes (todos os anos).", "ano")),
      secao("Representatividade", M("representatividade", "Curadoria do programa")),
      secao("Divulgação científica", r_divulgacao))),
    list(arquivo = "impactos.html", titulo = "Impactos", icone = "seedling",
         descricao = "Narrativas e evidências de impacto (fora do Lattes).", secoes = list(
      secao("Impacto educacional", M("impacto_educacional", "Relatórios do programa")),
      secao("Impacto científico", M("impacto_cientifico", "Relatórios do programa")),
      secao("Impacto tecnológico/econômico", M("impacto_tecnologico", "Relatórios do programa")),
      secao("Impacto sociocultural", M("impacto_sociocultural", "Relatórios do programa")),
      secao("Ações durante a pandemia", M("acoes_pandemia", "Relatórios do programa")))),
    list(arquivo = "autoavaliacao.html", titulo = "Autoavaliação", icone = "clipboard-check",
         descricao = "Política de autoavaliação e relatórios anuais.", secoes = list(
      secao("Instrumentos de autoavaliação", r_links("links", "Coordenação do programa", "Autoavaliação")),
      secao("Relatórios anuais de autoavaliação", r_links("autoavaliacao_relatorios", "Coordenação do programa")),
      secao("Política de autoavaliação", M("autoavaliacao_politica", "Proposta enviada à CAPES (APCN, rev. 07/06/2023)")))),
    list(arquivo = "links.html", titulo = "Links", icone = "link",
         descricao = "Sites institucionais, formulários, autoavaliação e redes sociais.", secoes = list(
      secao("Sites institucionais", r_links("links", "Coordenação do programa", "Sites institucionais")),
      secao("Formulários", r_links("links", "Coordenação do programa", "Formulários")),
      secao("Autoavaliação", r_links("links", "Coordenação do programa", "Autoavaliação")),
      secao("Redes sociais", r_links("links", "Coordenação do programa", "Redes sociais")))),
    list(arquivo = "atualizacao.html", titulo = "Atualização", icone = "rotate", sem_menu = TRUE,
         descricao = "Status dos currículos, completude e cobertura do Lattes.", secoes = list(
      secao("Status dos currículos", r_status),
      secao("Completude por indicador", r_completude),
      secao("Arquivos lidos", r_simples("arquivos", c("arquivo", "nome", "atualizacao", "fonte", "motivo"), c("Arquivo", "Docente", "Atualização do CV", "Formato", "Situação"), "Pasta data/raw.")),
      secao("Cobertura das seções do Lattes", r_cobertura),
      secao("Como atualizar", r_procedimento))),
    list(arquivo = "downloads.html", titulo = "Downloads", icone = "download", sem_menu = TRUE,
         descricao = "Materiais do programa e dados extraídos em CSV.", secoes = list(
      secao("Materiais", r_links("materiais", "Coordenação do programa")),
      secao("Dados em CSV", r_downloads)))
  )
}

# ---- Seções da página Atualização / Downloads --------------------------------

r_status <- function(dados) {
  s <- dados$status
  cor <- c("completo" = "success", "completo (XML)" = "success",
           "completo (página pública)" = "success", "página pública: revisar numeração" = "warning",
           "filtrado, cobre o período" = "warning", "incompleto para o período" = "danger")
  s$status_fmt <- badge(s$status, cor[s$status])
  s$atual_fmt <- ifelse(s$desatualizado, badge(format(s$atualizacao, "%d/%m/%Y"), "warning"), format(s$atualizacao, "%d/%m/%Y"))
  web <- if (any(grepl("página pública", s$status))) aviso(
    "<b>Página pública</b> (PDF salvo de buscatextual.cnpq.br ou texto copiado dela): esse formato não traz o bloco \"Totais de produção\", então a conferência é pela numeração de cada seção (1, 2, 3... sem saltos). Só aparecem os dados que o docente marcou como públicos. Para conferência pelos Totais, use \"Imprimir currículo\" ou o XML.",
    "info", "circle-info")
  nota <- if (any(!grepl("^completo", s$status))) aviso(
    "<b>PDF filtrado</b>: a lista de produções tem menos itens que o bloco \"Totais de produção\" do próprio CV. A impressão do Lattes aplica o filtro de período à lista, mas não aos totais. \"Cobre o período\" significa que a produção mais antiga listada é anterior ou igual ao início do período do site; mesmo assim, peça o PDF sem filtro (ver \"Como atualizar\").",
    "warning", "triangle-exclamation")
  r_tabela(s, c("nome", "status_fmt", "atual_fmt", "producao_mais_antiga", "faltando"),
           c("Docente", "Status", "Atualização do CV", "Produção mais antiga listada", "Listados × totais do CV"),
           "Comparação entre itens listados e o bloco \"Totais de produção\" de cada CV.", nota = tagList(web, nota))
}

r_completude <- function(dados) {
  c <- dados$completude
  c$ok_fmt <- ifelse(c$ok, badge("ok", "success"), badge("faltam itens", "warning"))
  r_tabela(c, c("docente", "indicador", "listados", "total_cv", "ok_fmt"),
           c("Docente", "Indicador", "Listados no PDF", "Total no CV", "Situação"), "Bloco \"Totais de produção\" de cada CV.")
}

r_cobertura <- function(dados) {
  c <- dados$cobertura
  c$destino_fmt <- ifelse(c$exibido, c$destino,
                          ifelse(is.na(c$destino), badge("NÃO EXIBIDO", "danger"), badge(c$destino, "secondary")))
  nota <- aviso("Inventário de todas as seções encontradas nos PDFs e onde cada uma aparece no site. Seção nova no Lattes de algum docente aparece aqui como <b>NÃO EXIBIDO</b>.", "info")
  r_tabela(c, c("secao", "itens", "destino_fmt", "docente"), c("Seção no Lattes", "Itens", "Onde aparece no site", "Docente"),
           "Gerado a partir do texto dos PDFs.", nota = nota)
}

r_procedimento <- function(dados) {
  list(n = NA, conteudo = HTML(paste0(
    "<p class='fw-semibold mb-2'>Para cada docente (uma vez por semestre ou antes de cada coleta):</p><ol>",
    "<li>Entrar na Plataforma Lattes e atualizar o currículo.</li>",
    "<li>Abrir o currículo e usar <b>Imprimir currículo</b>. Nas opções, escolher o currículo <b>completo</b>, a produção de <b>todo o período</b> (sem filtro de anos) e as referências no <b>padrão Lattes</b> (não ABNT). Os nomes exatos das opções podem variar, então confira na tela.</li>",
    "<li>Salvar como PDF (no Chrome: Imprimir > Destino: Salvar como PDF) e enviar à secretaria.</li></ol>",
    "<p class='fw-semibold mb-2'>Na secretaria:</p><ol>",
    "<li>Colocar os PDFs em <code>data/raw/</code>. O nome do arquivo não importa: o Lattes ID é lido do conteúdo. Se houver dois arquivos do mesmo docente, vale o de atualização mais recente.</li>",
    "<li>Rodar <code>Rscript build.R</code>.</li>",
    "<li>Abrir esta página e conferir: status <b>completo</b> para todos, nenhuma seção <b>NÃO EXIBIDO</b> em Cobertura e itens com selo <b>revisar</b>.</li></ol>",
    "<p class='mb-2'>Também é aceito o PDF da <b>página pública</b> do currículo (buscatextual.cnpq.br, salvo pelo navegador) ou o texto copiado dela (.txt). Esse formato não tem o bloco \"Totais de produção\": a conferência é feita pela numeração das seções e só aparecem os dados que o docente marcou como públicos. Prefira o PDF ao .txt: no texto copiado alguns cabeçalhos saem fora do lugar e a seção de poucos itens pode ser trocada.</p>",
    "<p class='mb-0'>Alternativa mais confiável: o XML do Lattes (Exportar > XML). Basta pôr o .zip ou .xml na mesma pasta; para o mesmo docente e a mesma data, o XML tem prioridade.</p>")))
}

r_downloads <- function(dados) {
  arqs <- dados$csvs
  desc <- c(docentes.csv = "Docentes e data de atualização do Lattes",
            producao.csv = "Produção bibliográfica e técnica (deduplicada)",
            orientacoes.csv = "Orientações concluídas e em andamento",
            bancas.csv = "Bancas e comissões julgadoras",
            projetos.csv = "Projetos de pesquisa, extensão e desenvolvimento",
            status_curriculos.csv = "Status de completude de cada currículo")
  list(n = length(arqs), conteudo = div(class = "list-group",
    lapply(arqs, function(a) tags$a(class = "list-group-item list-group-item-action d-flex justify-content-between align-items-center",
      href = file.path("dados", a), download = NA,
      span(icone("file-csv"), " ", tags$b(a), " ", span(class = "text-body-secondary", if (a %in% names(desc)) desc[[a]])),
      span(class = "badge text-bg-primary", "CSV")))))
}
