# Gera o site estático: uma página HTML por item do menu + início.

render_pagina_secoes <- function(pagina, dados) {
  secoes <- lapply(pagina$secoes, function(s) {
    r <- tryCatch(s$render(dados), error = function(e)
      list(conteudo = aviso(paste("Erro ao montar a seção:", htmlEscape(conditionMessage(e))), "danger"), n = NA))
    c(s[c("titulo", "id", "novo")], r)
  })
  tagList(hero(pagina$titulo, pagina$descricao, pagina$icone), layout_secoes(secoes))
}

grafico_producao_anual <- function(p) {
  if (!nrow(p)) return(div(class = "vazio", "Sem produção no período."))
  cont <- as.data.frame(table(ano = p$ano, grupo = p$grupo), stringsAsFactors = FALSE)
  cont$grupo <- ifelse(cont$grupo == "bibliografica", "Bibliográfica", "Técnica")
  plotly::plot_ly(cont, x = ~ano, y = ~Freq, color = ~grupo, type = "bar",
                  colors = c("#1e7a3c", "#e09f3e"), height = 320,
                  hovertemplate = "%{x}: %{y}<extra>%{fullData.name}</extra>") |>
    plotly::layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Produções"),
                   legend = list(orientation = "h", y = 1.15), margin = list(t = 10)) |>
    plotly::config(displayModeBar = FALSE, locale = "pt-BR") |>
    (\(w) { w$dependencies <- Filter(function(d) d$name != "typedarray", w$dependencies); w })()
}

render_inicio <- function(paginas, dados) {
  cfg <- dados$config; p <- dados$producao; o <- dados$orientacoes; st <- dados$status
  vb <- function(titulo, valor, ic, tema = "primary") bslib::value_box(title = titulo, value = valor,
    showcase = icone(ic), theme = tema)
  resumo <- resumo_por_ano(dados)
  ind <- indicadores_periodo(resumo)
  problemas <- sum(!grepl("^completo", st$status) | st$desatualizado)
  atalhos <- lapply(Filter(function(pg) !isTRUE(pg$sem_menu) || pg$arquivo == "atualizacao.html", paginas), function(pg) {
    n_sec <- length(pg$secoes)
    div(class = "col", bslib::card(class = "card-atalho h-100", tags$a(href = pg$arquivo, class = "stretched-link",
      bslib::card_body(div(class = "d-flex align-items-center gap-3",
        div(class = "ic", icone(pg$icone)),
        div(div(class = "fw-semibold", pg$titulo), div(class = "small text-body-secondary", pg$descricao))),
        div(class = "small text-body-secondary mt-2", sprintf("%d seç%s", n_sec, ifelse(n_sec == 1, "ão", "ões")))))))
  })
  tagList(
    div(class = "hero",
      div(class = "sobre", cfg$programa$instituicao, " · ", cfg$programa$nivel),
      h1(cfg$programa$nome)),
    filtro_periodo_ui(resumo),
    div(class = "row g-3",
      div(class = "col-6 col-lg-3", stat(ind$artigos, "Artigos em periódicos", "newspaper", "#1e7a3c", "artigos")),
      div(class = "col-6 col-lg-3", stat(ind$tecnica, "Produções técnicas", "screwdriver-wrench", "#c07a12", "tecnica")),
      div(class = "col-6 col-lg-3", stat(ind$dissertacoes, "Dissertações orientadas", "graduation-cap", "#2f6f8f", "dissertacoes")),
      div(class = "col-6 col-lg-3", stat(ind$projetos, "Projetos em andamento", "flask", "#b23b3b", "projetos"))),
    div(class = "row g-3 mt-1",
      div(class = "col-lg-8", bslib::card(class = "h-100", bslib::card_header("Produção por ano"),
        bslib::card_body(div(id = "grafico-producao", grafico_producao_anual(p))))),
      div(class = "col-lg-4", bslib::card(class = "h-100", bslib::card_header("Situação dos currículos"),
        bslib::card_body(
          if (problemas == 0) aviso("Todos os currículos estão completos e atualizados.", "success", "circle-check")
          else aviso(sprintf("%d currículo(s) com alerta: filtrado, incompleto ou desatualizado.", problemas), "warning", "triangle-exclamation"),
          tags$ul(class = "list-unstyled small mb-2", lapply(seq_len(nrow(st)), function(i)
            tags$li(class = "d-flex justify-content-between py-1 border-bottom", span(st$nome[i]),
                    span(HTML(badge(st$status[i], if (grepl("^completo", st$status[i])) "success" else "warning")),
                         if (st$desatualizado[i]) HTML(badge("CV desatualizado", "warning")))))),
          tags$a(href = "atualizacao.html", class = "btn btn-outline-primary btn-sm", "Ver detalhes"))))),
    h2(class = "h6 text-uppercase text-body-secondary fw-semibold mt-5 mb-3", "Explorar o observatório"),
    div(class = "row row-cols-1 row-cols-md-2 row-cols-xl-3 g-3", atalhos),
    filtro_periodo_script(resumo)
  )
}

render_site <- function(dados, paginas = definir_paginas()) {
  cfg <- dados$config
  saida <- cfg$pastas$saida
  dir.create(saida, showWarnings = FALSE, recursive = TRUE)
  dados$csvs <- exportar_csv(dados, file.path(saida, "dados"))
  dir.create(file.path(saida, "img"), showWarnings = FALSE)
  for (nm in names(cfg$logos)) {
    destino <- file.path(saida, "img", paste0("logo_", nm, ".png"))
    if (!file.copy(cfg$logos[[nm]], destino, overwrite = TRUE)) warning("Logotipo não encontrado: ", cfg$logos[[nm]])
  }
  # Documentos para download (PDFs etc.) guardados em www/arquivos/ -> docs/arquivos/
  docs_www <- list.files("www/arquivos", full.names = TRUE)
  if (length(docs_www)) {
    dir.create(file.path(saida, "arquivos"), showWarnings = FALSE)
    file.copy(docs_www, file.path(saida, "arquivos"), overwrite = TRUE)
  }
  salvar <- function(arquivo, titulo, conteudo) {
    pg <- pagina_html(titulo, conteudo, paginas, arquivo, cfg, dados)
    htmltools::save_html(pg, file.path(saida, arquivo), libdir = "lib")
  }
  writeLines("", file.path(saida, ".nojekyll"))  # GitHub Pages: servir os arquivos como estão
  cname <- file.path(saida, "CNAME")
  if (!is.null(cfg$dominio) && nzchar(cfg$dominio)) writeLines(cfg$dominio, cname) else unlink(cname)
  salvar("index.html", "Início", render_inicio(paginas, dados))
  for (pg in paginas) salvar(pg$arquivo, pg$titulo, render_pagina_secoes(pg, dados))
  invisible(file.path(saida, c("index.html", vapply(paginas, `[[`, "", "arquivo"))))
}
