# Mapeia seções do Lattes para as abas do site. Funções puras, testáveis.

abas_producao <- data.frame(
  aba = c("artigo_jornal_revista", "artigo_periodico", "livro", "partitura",
          "trabalho_anais", "traducao", "outro_bibliografica",
          "apresentacao_trabalho", "cartas_mapas", "curso_curta_duracao",
          "desenv_aplicativo", "desenv_material", "desenv_produto", "desenv_tecnica", "editoria", "manutencao_obra_artistica", "maquete",
          "organizacao_evento", "patente", "programa_radio_tv",
          "relatorio_pesquisa", "servico_tecnico", "outro_tecnica"),
  rotulo = c("Artigo em jornal ou revista", "Artigo em periódico", "Livro (e capítulo)",
             "Partitura", "Trabalho em anais", "Tradução", "Outro",
             "Apresentação de trabalho", "Cartas, mapas ou similares",
             "Curso de curta duração", "Desenvolvimento de aplicativo",
             "Desenvolvimento de material didático e instrucional", "Desenvolvimento de produto",
             "Desenvolvimento de técnica",
             "Editoria", "Manutenção de obra artística", "Maquete",
             "Organização de evento", "Patente", "Programa de rádio ou TV",
             "Relatório de pesquisa", "Serviço técnico", "Outro"),
  grupo = c(rep("bibliografica", 7), rep("tecnica", 16)),
  stringsAsFactors = FALSE
)

# Ordem importa: a primeira regra que casar vence. A chave é
# "seção do Lattes | natureza entre parênteses" (ou o nome da tag no XML).
regras_producao <- c(
  traducao                  = "\\|.*Tradu[cç][aã]o|TRADUCAO",
  artigo_periodico          = "Artigos (completos|aceitos)|ARTIGO-(PUBLICADO|ACEITO)",
  artigo_jornal_revista     = "jornais|(?i:revistas \\(magazine)|TEXTO-EM-JORNAL",
  livro                     = "Livros|Cap[ií]tulos de livros|LIVRO|CAPITULO",
  trabalho_anais            = "anais|TRABALHO-EM-EVENTOS",
  apresentacao_trabalho     = "Apresenta[cç](ão|ões) de [Tt]rabalho|APRESENTACAO-DE-TRABALHO",
  partitura                 = "Partitura|PARTITURA",
  curso_curta_duracao       = "[Cc]urso de curta dura|CURSO-DE-CURTA",
  editoria                  = "Edit[oa]ra[cç][aã]o|EDITORACAO",
  relatorio_pesquisa        = "Relat[oó]rio de pesquisa|RELATORIO-DE-PESQUISA",
  cartas_mapas              = "Cartas?,? mapas|CARTA-MAPA",
  programa_radio_tv         = "r[aá]dio|TV|[Ee]ntrevistas|m[ií]dia|PROGRAMA-DE-RADIO",
  maquete                   = "Maquete|MAQUETE",
  manutencao_obra_artistica = "obra art[ií]stica|MANUTENCAO-DE-OBRA",
  organizacao_evento        = "Organiza[cç][aã]o de evento|ORGANIZACAO-DE-EVENTO",
  desenv_material           = "material did[aá]tico|MATERIAL-DIDATICO",
  desenv_aplicativo         = "Software|(?i:programas? de computador)|SOFTWARE",
  desenv_tecnica            = "Processos ou t[eé]cnicas|PROCESSOS-OU-TECNICAS",
  desenv_produto            = "Produtos? tecnol|PRODUTO-TECNOLOGICO",
  patente                   = "^Patente|^Marca|Marca registrada|Desenho industrial|PATENTE|MARCA",
  servico_tecnico           = "Trabalhos t[eé]cnicos|Assessoria e consultoria|TRABALHO-TECNICO",
  outro_bibliografica       = "Outras produ[cç][oõ]es bibliogr|Pref[aá]cio|OUTRA-PRODUCAO-BIBLIOGRAFICA|PREFACIO"
)

classificar_producao <- function(secao, natureza = NA) {
  chave <- paste(secao, "|", ifelse(is.na(natureza), "", natureza))
  aba <- rep("outro_tecnica", length(chave))
  feito <- rep(FALSE, length(chave))
  for (nm in names(regras_producao)) {
    hit <- !feito & grepl(regras_producao[[nm]], chave, perl = TRUE)
    aba[hit] <- nm
    feito <- feito | hit
  }
  aba
}

classificar_orientacao <- function(secao) {
  s <- tolower(secao)
  nivel <- ifelse(grepl("mestrado", s), "mestrado",
           ifelse(grepl("doutorado", s) & !grepl("pós-doutorado", s), "doutorado",
           ifelse(grepl("pós-doutorado", s), "pos_doutorado",
           ifelse(grepl("inicia", s), "iniciacao_cientifica",
           ifelse(grepl("conclusão de curso de graduação", s), "tcc",
           ifelse(grepl("especializa|aperfei", s), "especializacao", "outra"))))))
  papel <- ifelse(grepl("co-orienta", s), "coorientador", "orientador")
  data.frame(nivel = nivel, papel = papel, stringsAsFactors = FALSE)
}

#' Remove duplicatas: o mesmo item listado em duas seções do mesmo CV
#' (ex.: "Produtos tecnológicos" em Produção técnica e em Inovação) ou
#' coautoria entre docentes do programa. Chave: DOI, ou título+ano+aba.
deduplicar_producao <- function(prod) {
  if (!nrow(prod)) return(prod)
  # Apresentações: o mesmo trabalho apresentado em dois eventos no mesmo ano
  # são itens distintos no Lattes; a natureza ("Congresso", "Simpósio") os separa.
  evento <- ifelse(prod$aba == "apresentacao_trabalho" & !is.na(prod$natureza),
                   normalizar_titulo(prod$natureza), "")
  chave <- ifelse(!is.na(prod$doi), tolower(prod$doi),
                  paste(prod$aba, prod$ano, normalizar_titulo(prod$titulo), evento))
  docentes <- tapply(prod$docente, chave, function(x) paste(sort(unique(x)), collapse = "; "))
  prod <- prod[!duplicated(chave), , drop = FALSE]
  prod$docentes_programa <- unname(docentes[chave[!duplicated(chave)]])
  prod
}

# Para cada seção encontrada no PDF, onde ela aparece no site.
destinos_cobertura <- c(
  "^Identificação" = "Pessoas > Docentes",
  "^Endereço" = "Não exibido (dado pessoal)",
  "^Idiomas" = "Atuação docente > Idiomas",
  "^Prêmios" = "Destaques > Prêmios",
  "^Formação acadêmica" = "Pessoas > Docentes (titulação)",
  "^Formação complementar" = "Atuação docente > Formação complementar",
  "^Atuação profissional" = "Atuação docente > Atuação profissional",
  "^Linhas de pesquisa" = "Programa > Linhas de pesquisa",
  "^Projetos" = "Programa > Projetos / Atuação docente > Extensão e desenvolvimento",
  "^Revisor de periódico" = "Atuação docente > Revisão de periódicos",
  "^Membro de corpo editorial" = "Atuação docente > Corpo editorial",
  "^Áreas de atuação" = "Atuação docente > Áreas de atuação",
  "Citações$" = "Destaques > Produção: Citações",
  "^Eventos > Participação" = "Atuação docente > Participação em eventos",
  "^Bancas > .*comissões julgadoras" = "Atuação docente > Comissões julgadoras",
  "^Bancas > .*trabalhos de conclusão" = "Dissertações > Bancas",
  "^Totais de produção" = "Atualização (checagem de completude)",
  "^Outras informações" = "Atuação docente > Outras informações",
  "Iniciação científica" = "Atuação docente > Iniciação científica",
  "conclusão de curso de graduação" = "Atuação docente > TCC de graduação",
  "Dissertaç(ões|ão) de mestrado|Teses? de doutorado" = "Dissertações (programa) / Atuação docente > Outros programas",
  "Orientações de outra natureza" = "Atuação docente > Outras orientações",
  "^Membro de comitê de assessoramento" = "Atuação docente > Comitês de assessoramento",
  "^Revisor de projeto de fomento" = "Atuação docente > Revisão de projetos de fomento",
  "^Pós-doutorado" = "Não exibido (formação de pós-doutorado do docente)",
  "pós-doutorado" = "Pessoas > Pós-doutorandos",
  "Especialização|aperfeiçoamento" = "Atuação docente > Outros programas"
)

anotar_cobertura <- function(cob) {
  if (is.null(cob) || !nrow(cob)) return(cob)
  estruturais <- c("Produção", "Bancas", "Eventos", "Inovação", "Orientações e Supervisões",
                   "Educação e Popularização de C&T")
  cob <- cob[!(cob$secao %in% estruturais), ]
  destino <- rep(NA_character_, nrow(cob))
  for (rx in names(destinos_cobertura)) {
    hit <- is.na(destino) & grepl(rx, cob$secao, perl = TRUE)
    destino[hit] <- destinos_cobertura[[rx]]
  }
  # Seções de produção: usa a mesma classificação das abas
  prod <- is.na(destino) & grepl("^(Produção|Inovação|Educação e Popularização|Eventos > Organização)", cob$secao)
  if (any(prod)) {
    folha <- sub("^.* > ", "", cob$secao[prod])
    aba <- classificar_producao(folha)
    g <- abas_producao$grupo[match(aba, abas_producao$aba)]
    destino[prod] <- paste(ifelse(g == "bibliografica", "Bibliográfica", "Técnica"), ">",
                           abas_producao$rotulo[match(aba, abas_producao$aba)])
    divulg <- grepl("^Educação e Popularização", cob$secao)
    destino[divulg] <- paste(destino[divulg], "/ Destaques > Divulgação científica")
  }
  cob$destino <- destino
  cob$exibido <- !is.na(destino) & !grepl("^Não exibido", destino)
  cob
}

# ---- Natureza dos projetos ----
# O PDF completo do Lattes traz a natureza pelo título da seção ("Projetos de
# pesquisa", "Projeto de extensão"); a página pública traz o campo
# "Natureza: Pesquisa." Ambos viram uma categoria única.
naturezas_projeto <- c("Pesquisa", "Extensão", "Desenvolvimento", "Ensino", "Outra")

normalizar_natureza_projeto <- function(x) {
  x <- tolower(ifelse(is.na(x), "", x))
  padroes <- c(
    pesquisa = "Pesquisa", "extens" = "Extensão", desenvolvimento = "Desenvolvimento",
    ensino = "Ensino", "outr" = "Outra")
  out <- rep(NA_character_, length(x))
  for (k in names(padroes)) out[is.na(out) & grepl(k, x, fixed = TRUE)] <- padroes[[k]]
  out
}
