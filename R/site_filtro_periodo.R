# Filtro por ano/período do painel da página inicial.
#
# O site é estático (GitHub Pages), então não há servidor R para recalcular
# os indicadores. O R faz todo o cálculo pesado no build: resumo_por_ano()
# agrega os dados em contagens por ano (uma função pura, testável), e um
# script curto no navegador só soma os anos escolhidos e atualiza os cards
# e o gráfico. Nenhum registro individual vai para a página inicial.

#' Contagens por ano usadas pelo filtro do painel inicial.
#'
#' @param dados lista retornada por preparar_dados().
#' @return lista com `anos` (inteiros, crescentes), `producao` (data.frame
#'   ano/artigos/bibliografica/tecnica), `dissertacoes` (data.frame
#'   ano/n, pelo ano registrado no Lattes: início, se em andamento),
#'   `projetos` (data.frame inicio/fim, um por título, fim NA = em andamento),
#'   `ano_parcial` (ano corrente, se estiver no intervalo; senão NA).
resumo_por_ano <- function(dados) {
  p <- dados$producao
  anos_prod <- sort(unique(stats::na.omit(as.integer(p$ano))))
  anos <- if (length(anos_prod)) seq(min(anos_prod), max(anos_prod)) else integer()

  conta <- function(filtro) vapply(anos, function(a) sum(filtro & p$ano %in% a), integer(1))
  producao <- data.frame(
    ano = anos,
    artigos = conta(p$aba == "artigo_periodico"),
    bibliografica = conta(p$grupo == "bibliografica"),
    tecnica = conta(p$grupo == "tecnica")
  )

  o <- dados$orientacoes
  diss_anos <- if (!is.null(o) && nrow(o)) o$ano[o$do_programa & o$nivel == "mestrado"] else integer()
  dissertacoes <- data.frame(ano = anos, n = vapply(anos, function(a) sum(diss_anos %in% a), integer(1)))

  # O mesmo projeto aparece uma vez por docente participante: conta-se o título uma vez só.
  pj <- dados$projetos
  projetos <- data.frame(inicio = integer(), fim = integer())
  if (!is.null(pj) && nrow(pj)) {
    chave <- tolower(gsub("\\s+", " ", trimws(pj$titulo)))
    projetos <- do.call(rbind, lapply(split(pj, chave), function(g) data.frame(
      inicio = suppressWarnings(min(g$inicio, na.rm = TRUE)),
      fim = if (anyNA(g$fim)) NA_integer_ else max(g$fim))))
    projetos$inicio[!is.finite(projetos$inicio)] <- NA
    rownames(projetos) <- NULL
  }

  ano_atual <- as.integer(format(dados$gerado_em %||% Sys.time(), "%Y"))
  list(anos = anos, producao = producao, dissertacoes = dissertacoes, projetos = projetos,
       ano_parcial = if (ano_atual %in% anos) ano_atual else NA_integer_)
}

#' Indicadores do painel para um intervalo de anos (mesma regra do script do
#' navegador; serve para os valores iniciais e para os testes).
indicadores_periodo <- function(resumo, de = min(resumo$anos), ate = max(resumo$anos), todo = TRUE) {
  dentro <- resumo$producao$ano >= de & resumo$producao$ano <= ate
  pj <- resumo$projetos
  projetos <- if (todo) sum(is.na(pj$fim)) else
    sum(!is.na(pj$inicio) & pj$inicio <= ate & (is.na(pj$fim) | pj$fim >= de))
  list(
    artigos = sum(resumo$producao$artigos[dentro]),
    tecnica = sum(resumo$producao$tecnica[dentro]),
    dissertacoes = sum(resumo$dissertacoes$n[resumo$dissertacoes$ano >= de & resumo$dissertacoes$ano <= ate]),
    projetos = projetos
  )
}

#' Quadriênios da CAPES (2017–2020, 2021–2024, ...) que cruzam os anos dados.
quadrienios_capes <- function(anos) {
  if (!length(anos)) return(list())
  inicio <- 2017 + 4 * ((min(anos) - 2017) %/% 4)
  ini <- seq(inicio, max(anos), by = 4)
  lapply(ini, function(i) c(i, i + 3))
}

filtro_periodo_ui <- function(resumo) {
  anos <- resumo$anos
  if (length(anos) < 2) return(NULL)
  opcoes <- function(sel) lapply(anos, function(a) tags$option(value = a, selected = if (a == sel) NA, a))
  quad <- quadrienios_capes(anos)
  botao <- function(rotulo, de, ate, titulo = NULL) tags$button(type = "button",
    class = "btn btn-sm btn-outline-primary", `data-de` = de, `data-ate` = ate, title = titulo, rotulo)
  div(class = "filtro-periodo card mb-3", role = "search", `aria-label` = "Filtrar o painel por período",
    div(class = "card-body d-flex flex-wrap align-items-center gap-2 py-2",
      span(class = "fw-semibold small me-1", icone("calendar"), " Período"),
      tags$label(class = "visually-hidden", `for` = "periodo-de", "Ano inicial"),
      tags$select(id = "periodo-de", class = "form-select form-select-sm w-auto", opcoes(min(anos))),
      span(class = "small text-body-secondary", "a"),
      tags$label(class = "visually-hidden", `for` = "periodo-ate", "Ano final"),
      tags$select(id = "periodo-ate", class = "form-select form-select-sm w-auto", opcoes(max(anos))),
      div(class = "d-flex flex-wrap gap-1 ms-lg-2", role = "group", `aria-label` = "Atalhos de período",
        botao("Todo o período", min(anos), max(anos)),
        lapply(quad, function(q) botao(sprintf("Quadriênio %d–%d", q[1], q[2]),
          max(q[1], min(anos)), min(q[2], max(anos)), "Quadriênio de avaliação da CAPES"))),
      div(id = "periodo-resumo", class = "small text-body-secondary ms-lg-auto", `aria-live` = "polite",
        texto_resumo_periodo(min(anos), max(anos), resumo$ano_parcial))))
}

texto_resumo_periodo <- function(de, ate, ano_parcial) {
  txt <- if (de == ate) sprintf("Mostrando %d", de) else sprintf("Mostrando %d–%d", de, ate)
  if (!is.na(ano_parcial) && ano_parcial >= de && ano_parcial <= ate)
    txt <- paste0(txt, sprintf(" · %d ainda em curso (dados parciais)", ano_parcial))
  txt
}

#' Script do filtro: soma as contagens do intervalo e atualiza cards e gráfico.
#' O período escolhido fica no endereço (#periodo=2022-2024) para ser compartilhado.
filtro_periodo_script <- function(resumo) {
  dados_js <- jsonlite::toJSON(list(
    anos = resumo$anos,
    producao = resumo$producao,
    dissertacoes = resumo$dissertacoes,
    projetos = resumo$projetos,
    ano_parcial = resumo$ano_parcial
  ), dataframe = "columns", na = "null", auto_unbox = TRUE)
  tagList(
    tags$script(type = "application/json", id = "dados-periodo", HTML(dados_js)),
    tags$script(HTML("
(function () {
  var D = JSON.parse(document.getElementById('dados-periodo').textContent);
  var A = D.anos, min = A[0], max = A[A.length - 1];
  var selDe = document.getElementById('periodo-de'), selAte = document.getElementById('periodo-ate');
  if (!selDe || !selAte) return;
  var fmt = function (n) { return n.toLocaleString('pt-BR'); };
  var soma = function (col, anos, de, ate) {
    var s = 0; for (var i = 0; i < anos.length; i++) if (anos[i] >= de && anos[i] <= ate) s += col[i]; return s;
  };
  var definir = function (id, valor, rotulo) {
    var el = document.querySelector('[data-indicador=\"' + id + '\"]'); if (!el) return;
    el.querySelector('.num').textContent = fmt(valor);
    if (rotulo) el.querySelector('.rot').textContent = rotulo;
  };
  function grafico(de, ate) {
    var el = document.querySelector('#grafico-producao .plotly.html-widget');
    if (!el || !el.data || !window.Plotly) return false;
    var anos = [], bib = [], tec = [];
    for (var i = 0; i < A.length; i++) if (A[i] >= de && A[i] <= ate) {
      anos.push(String(A[i])); bib.push(D.producao.bibliografica[i]); tec.push(D.producao.tecnica[i]);
    }
    var serie = { 'Bibliográfica': bib, 'Técnica': tec };
    el.data.forEach(function (tr, k) {
      if (serie[tr.name]) Plotly.restyle(el, { x: [anos], y: [serie[tr.name]] }, [k]);
    });
    Plotly.relayout(el, { 'xaxis.type': 'category', 'xaxis.categoryarray': anos });
    return true;
  }
  function aplicar(de, ate, atualizarEndereco) {
    de = Math.max(min, Math.min(max, de)); ate = Math.max(min, Math.min(max, ate));
    if (de > ate) { var t = de; de = ate; ate = t; }
    selDe.value = de; selAte.value = ate;
    var todo = de === min && ate === max;
    var P = D.producao, Q = D.dissertacoes, pj = D.projetos, nProj = 0;
    for (var i = 0; i < pj.inicio.length; i++) {
      var ini = pj.inicio[i], fim = pj.fim[i];
      if (todo ? fim === null : (ini !== null && ini <= ate && (fim === null || fim >= de))) nProj++;
    }
    var periodo = de === ate ? String(de) : de + '–' + ate;
    definir('artigos', soma(P.artigos, P.ano, de, ate));
    definir('tecnica', soma(P.tecnica, P.ano, de, ate));
    definir('dissertacoes', soma(Q.n, Q.ano, de, ate));
    definir('projetos', nProj, todo ? 'Projetos em andamento' : 'Projetos ativos em ' + periodo);
    var txt = 'Mostrando ' + periodo;
    if (D.ano_parcial !== null && D.ano_parcial >= de && D.ano_parcial <= ate)
      txt += ' · ' + D.ano_parcial + ' ainda em curso (dados parciais)';
    document.getElementById('periodo-resumo').textContent = txt;
    document.querySelectorAll('.filtro-periodo [data-de]').forEach(function (b) {
      var ativo = +b.dataset.de === de && +b.dataset.ate === ate;
      b.classList.toggle('active', ativo); b.setAttribute('aria-pressed', ativo);
    });
    if (!grafico(de, ate)) window.addEventListener('load', function () { grafico(de, ate); }, { once: true });
    if (atualizarEndereco) history.replaceState(null, '', todo ? location.pathname + location.search : '#periodo=' + de + '-' + ate);
  }
  var lerEndereco = function () {
    var m = /periodo=(\\d{4})(?:-(\\d{4}))?/.exec(location.hash);
    return m ? [+m[1], +(m[2] || m[1])] : [min, max];
  };
  selDe.addEventListener('change', function () { aplicar(+selDe.value, +selAte.value, true); });
  selAte.addEventListener('change', function () { aplicar(+selDe.value, +selAte.value, true); });
  document.querySelectorAll('.filtro-periodo [data-de]').forEach(function (b) {
    b.addEventListener('click', function () { aplicar(+b.dataset.de, +b.dataset.ate, true); });
  });
  window.addEventListener('hashchange', function () { var p = lerEndereco(); aplicar(p[0], p[1], false); });
  var p0 = lerEndereco(); aplicar(p0[0], p0[1], false);
})();
")))
}
