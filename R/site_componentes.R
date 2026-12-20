# Componentes visuais do site (bslib + htmltools). Tudo em R; o HTML, o CSS
# do Bootstrap e o JavaScript (Bootstrap, DataTables, Plotly) são gerados ou
# empacotados pelos próprios pacotes R.

library(htmltools)

tema_site <- function(cfg) {
  verde <- cfg$cores$primaria; escura <- cfg$cores$escura
  bslib::bs_theme(
    version = 5,
    primary = verde, secondary = "#5f6b66", success = verde, warning = cfg$cores$secundaria,
    bg = "#ffffff", fg = "#17201b",
    base_font = bslib::font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Arial", "sans-serif"),
    heading_font = bslib::font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
    font_scale = 0.94,
    "headings-font-weight" = 700,
    "border-radius" = "0.75rem", "border-radius-sm" = "0.5rem", "border-radius-lg" = "1rem",
    "card-border-color" = "#e6ece8", "card-cap-bg" = "transparent", "card-spacer-y" = "1.1rem",
    "link-decoration" = "none"
  ) |>
    bslib::bs_add_rules(sprintf("
      body { background: %1$s; }
      h1, h2, h3, .h1, .h2, .h3 { letter-spacing: -0.015em; }

      /* Cabeçalho em dois níveis: faixa institucional clara + menu escuro */
      .faixa-inst { background: #fff; border-bottom: 1px solid #e6ece8; }
      .faixa-inst .marca { display: flex; align-items: center; gap: .75rem; color: inherit; }
      .faixa-inst .marca img { height: 44px; width: 44px; border-radius: 50%%; }
      .faixa-inst .marca .sigla { font-weight: 800; font-size: 1.05rem; line-height: 1.1; }
      .faixa-inst .marca .nome { font-size: .8rem; color: #5f6b66; line-height: 1.2; }
      .faixa-inst .inst img { height: 48px; width: auto; }
      .menu-obs { background: %2$s; }
      .menu-obs .nav-link { color: rgba(255,255,255,.82) !important; font-size: .875rem; font-weight: 500;
        padding: .8rem .6rem !important; white-space: nowrap; border-bottom: 2px solid transparent; }
      .menu-obs .nav-link:hover, .menu-obs .nav-link.active { color: #fff !important; border-bottom-color: %3$s; }
      .menu-obs .dropdown-menu { max-height: 72vh; overflow-y: auto; border: 0; font-size: .875rem;
        box-shadow: 0 12px 32px rgba(0,0,0,.14); margin-top: 0; }
      .menu-obs .dropdown-item { padding: .35rem 1rem; }
      .menu-obs .navbar-toggler { border-color: rgba(255,255,255,.3); }

      /* Abertura de página */
      .hero { background: linear-gradient(120deg, %2$s 0%%, %3$s 140%%); color: #fff;
        border-radius: 1rem; padding: 1.6rem 1.8rem; margin-bottom: 1.25rem; }
      .hero h1 { font-size: clamp(1.35rem, 2.4vw, 1.8rem); margin: 0 0 .35rem; }
      .hero p { color: rgba(255,255,255,.8); margin: 0; max-width: 60ch; }
      .hero .sobre { font-size: .72rem; font-weight: 600; letter-spacing: .04em; text-transform: uppercase; color: rgba(255,255,255,.65); margin-bottom: .4rem; }
      .hero .icone-pag { width: 48px; height: 48px; border-radius: 12px; background: rgba(255,255,255,.12);
        display: grid; place-items: center; font-size: 1.3rem; flex: none; }

      /* Indicadores */
      .stat { background: #fff; border: 1px solid #e6ece8; border-radius: 1rem; padding: 1rem 1.1rem; height: 100%%;
        display: flex; gap: .9rem; align-items: center; }
      .stat .ic { width: 44px; height: 44px; border-radius: 12px; display: grid; place-items: center; flex: none; font-size: 1.1rem; }
      .stat .num { font-size: 1.75rem; font-weight: 800; line-height: 1; letter-spacing: -0.02em; }
      .stat .rot { font-size: .82rem; color: #5f6b66; margin-top: .2rem; }
      .filtro-periodo { border-color: #e6ece8; }
      .filtro-periodo .btn.active { color: #fff; }

      /* Páginas com seções */
      .indice { position: sticky; top: 1rem; max-height: calc(100vh - 2rem); overflow-y: auto; border-color: #e6ece8; }
      .indice a { display: flex; justify-content: space-between; gap: .5rem; padding: .32rem .6rem; border-radius: .5rem;
        color: #2b3631; font-size: .84rem; }
      .indice a:hover { background: rgba(30,122,60,.07); color: %3$s; }
      .indice a .badge { align-self: center; flex: none; }
      .secao-card { scroll-margin-top: 1rem; border-color: #e6ece8; box-shadow: 0 1px 2px rgba(16,24,40,.04); }
      .secao-card .card-header { display: flex; align-items: center; justify-content: space-between; gap: .75rem;
        font-weight: 650; font-size: 1rem; border-bottom-color: #eef2ef; }
      .card-atalho { transition: transform .15s ease, box-shadow .15s ease; border-color: #e6ece8; }
      .card-atalho:hover { transform: translateY(-2px); box-shadow: 0 10px 24px rgba(16,24,40,.08); }
      .card-atalho a { color: inherit; }
      .card-atalho .ic { width: 40px; height: 40px; border-radius: 10px; background: rgba(30,122,60,.09); color: %3$s;
        display: grid; place-items: center; flex: none; }
      .vazio { color: #6b7570; font-size: .9rem; }
      .fonte { color: #6b7570; font-size: .78rem; margin-top: .6rem; }
      .badge { font-weight: 600; }
      table.dataTable td { vertical-align: top; font-size: .86rem; }
      table.dataTable thead th { font-size: .8rem; color: #3d4843; }
      .dt-buttons .btn, div.dt-buttons > .dt-button { font-size: .78rem !important; border-radius: .5rem !important; }

      footer.rodape { color: #6b7570; font-size: .8rem; padding: 1.75rem 0 2.5rem; }
      footer.rodape img { height: 34px; width: auto; }
      footer.rodape .referencias { line-height: 1.45; }
      footer.rodape .referencias a { color: inherit; word-break: break-all; }
      footer.rodape img.ppg { width: 34px; border-radius: 50%%; }
      @media (prefers-reduced-motion: reduce) { .card-atalho { transition: none; } }
    ", cfg$cores$fundo, escura, verde))
}

icone <- function(nome) fontawesome::fa(nome, fill = "currentColor", height = "1em", a11y = "deco")

# ---- Navegação --------------------------------------------------------------

cabecalho_site <- function(paginas, atual, cfg) {
  menu <- Filter(function(p) !isTRUE(p$sem_menu), paginas)
  util <- Filter(function(p) isTRUE(p$sem_menu), paginas)
  item <- function(p) {
    ativo <- identical(p$arquivo, atual)
    tags$li(class = "nav-item dropdown",
      tags$a(class = paste("nav-link dropdown-toggle", if (ativo) "active"), href = "#", role = "button",
             `data-bs-toggle` = "dropdown", `aria-expanded` = "false", p$menu %||% p$titulo),
      tags$ul(class = "dropdown-menu",
        tags$li(tags$a(class = "dropdown-item fw-semibold", href = p$arquivo, "Visão geral")),
        tags$li(tags$hr(class = "dropdown-divider")),
        lapply(p$secoes, function(s) tags$li(tags$a(class = "dropdown-item", href = paste0(p$arquivo, "#", s$id), s$titulo,
          if (isTRUE(s$novo)) span(class = "badge rounded-pill text-bg-warning ms-1", "Lattes+"))))))
  }
  tagList(
    div(class = "faixa-inst",
      div(class = "container-xxl d-flex align-items-center justify-content-between py-2 gap-3",
        tags$a(class = "marca", href = "index.html",
          tags$img(src = "img/logo_programa.png", alt = paste("Logotipo do", cfg$programa$sigla)),
          div(div(class = "sigla", "Observatório ", cfg$programa$sigla),
              div(class = "nome d-none d-md-block", cfg$programa$nome))),
        tags$a(class = "inst", href = "https://www.ifrj.edu.br/", target = "_blank", rel = "noopener",
          tags$img(src = "img/logo_instituicao.png", alt = "Instituto Federal do Rio de Janeiro")))),
    tags$nav(class = "navbar navbar-expand-lg navbar-dark menu-obs sticky-top py-0",
      div(class = "container-xxl",
        tags$button(class = "navbar-toggler my-2", type = "button", `data-bs-toggle` = "collapse",
                    `data-bs-target` = "#menu", `aria-controls` = "menu", `aria-expanded` = "false",
                    `aria-label` = "Abrir menu", span(class = "navbar-toggler-icon")),
        div(class = "collapse navbar-collapse", id = "menu",
          tags$ul(class = "navbar-nav me-auto",
            tags$li(class = "nav-item", tags$a(class = paste("nav-link", if (atual == "index.html") "active"), href = "index.html", "Início")),
            lapply(menu, item)),
          tags$ul(class = "navbar-nav",
            lapply(util, function(p) tags$li(class = "nav-item", tags$a(
              class = paste("nav-link", if (identical(p$arquivo, atual)) "active"), href = p$arquivo,
              title = p$titulo, `aria-label` = p$titulo,
              icone(p$icone), span(class = "ms-1 d-lg-none d-xxl-inline", p$titulo))))))))
  )
}

pagina_html <- function(titulo, conteudo, paginas, atual, cfg, dados) {
  bslib::page(
    title = paste(titulo, "|", "Observatório", cfg$programa$sigla),
    theme = tema_site(cfg),
    lang = "pt-BR",
    tags$head(
      tags$meta(name = "claude:search", content = paste(
        "Observatório de programa de pós-graduação com indicadores extraídos do Currículo Lattes dos docentes.",
        "Menus levam a tabelas pesquisáveis de produção bibliográfica e técnica, orientações, bancas, projetos e status de atualização dos currículos.",
        "Visual institucional verde e preto com faixa de logotipos, cards de indicadores e gráfico de produção por ano, como um painel de pós-graduação.")),
      tags$link(rel = "icon", type = "image/png", href = "img/logo_programa.png"),
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap")),
    cabecalho_site(paginas, atual, cfg),
    div(class = "container-xxl py-4", conteudo,
      tags$footer(class = "rodape border-top mt-5",
        div(class = "d-flex flex-wrap justify-content-between align-items-center gap-3",
          div(class = "d-flex align-items-center gap-2",
            tags$img(class = "ppg", src = "img/logo_programa.png", alt = paste("Logotipo do", cfg$programa$sigla)),
            tags$img(src = "img/logo_instituicao.png", alt = "Logotipo do IFRJ"),
            span(class = "ms-2", cfg$programa$sigla, " · ", cfg$programa$instituicao)),
          span(sprintf("Dados do Currículo Lattes (CNPq), gerados em %s. Confira sempre na fonte.",
                       format(dados$gerado_em, "%d/%m/%Y"))),
        if (length(cfg$referencias)) div(class = "referencias mt-3",
          div(class = "fw-semibold mb-1", "Referências"),
          lapply(cfg$referencias, function(r) p(class = "mb-1", r$texto, " ",
            tags$a(href = r$link, target = "_blank", rel = "noopener", r$link)))))))
  )
}

# ---- Blocos de conteúdo -----------------------------------------------------

hero <- function(titulo, subtitulo = NULL, icon = NULL) {
  div(class = "hero d-flex align-items-center gap-3",
    if (!is.null(icon)) div(class = "icone-pag", icone(icon)),
    div(h1(titulo), if (!is.null(subtitulo)) p(subtitulo)))
}

stat <- function(valor, rotulo, ic, cor, id = NULL) {
  div(class = "stat", `data-indicador` = id,
    div(class = "ic", style = sprintf("background:%s1a;color:%s;", cor, cor), icone(ic)),
    div(div(class = "num", format(valor, big.mark = ".")), div(class = "rot", rotulo)))
}

#' Página com índice lateral fixo e uma card por seção.
layout_secoes <- function(secoes_render) {
  indice <- div(class = "card indice p-2",
    div(class = "small text-uppercase text-body-secondary fw-semibold px-2 pt-1 pb-2", "Nesta página"),
    lapply(secoes_render, function(s) tags$a(href = paste0("#", s$id), span(s$titulo),
      span(class = paste("badge rounded-pill", if (is.na(s$n) || s$n == 0) "text-bg-light" else "text-bg-primary"),
           if (is.na(s$n)) "–" else s$n))))
  div(class = "row g-4",
    div(class = "col-lg-3 d-none d-lg-block", indice),
    div(class = "col-lg-9", lapply(secoes_render, function(s) {
      bslib::card(id = s$id, class = "secao-card mb-4", full_screen = isTRUE(s$tabela),
        bslib::card_header(span(s$titulo,
          if (isTRUE(s$novo)) span(class = "badge rounded-pill text-bg-warning ms-2 fw-normal", title = "Seção do Lattes que não existe no template original", "Lattes+")),
          span(class = "badge text-bg-light fw-normal", if (is.na(s$n)) "manual" else paste(s$n, "registro(s)"))),
        bslib::card_body(s$conteudo))
    })))
}

aviso <- function(texto, tipo = "secondary", icon = "circle-info") {
  div(class = paste0("alert alert-", tipo, " d-flex gap-2 align-items-start mb-2"), role = "note",
      span(icone(icon)), div(HTML(texto)))
}

fonte <- function(texto) div(class = "fonte", icone("database"), " ", texto)

idioma_dt <- list(
  search = "Buscar:", lengthMenu = "Mostrar _MENU_", info = "_START_–_END_ de _TOTAL_",
  infoEmpty = "Nenhum registro", zeroRecords = "Nada encontrado", infoFiltered = "(filtrado de _MAX_)",
  paginate = list(first = "Primeira", last = "Última", `next` = "›", previous = "‹"),
  buttons = list(csv = "CSV", excel = "Excel", copy = "Copiar")
)

tabela <- function(df, colunas, rotulos = names(colunas), page_length = 10) {
  df <- as.data.frame(df)[colunas]
  names(df) <- rotulos
  DT::datatable(
    df, rownames = FALSE, escape = FALSE, filter = "none", extensions = "Buttons",
    class = "table table-hover table-sm", width = "100%",
    options = list(pageLength = page_length, dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                   autoWidth = FALSE, language = idioma_dt, scrollX = TRUE)
  )
}

badge <- function(texto, tipo = "secondary") sprintf('<span class="badge text-bg-%s">%s</span>', tipo, texto)
link_doi <- function(doi) ifelse(is.na(doi), "", sprintf('<a href="https://doi.org/%s" target="_blank" rel="noopener">%s</a>', doi, doi))
