# Rode com: Rscript -e 'testthat::test_dir("tests/testthat")' (na raiz do projeto)
raiz <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in list.files(file.path(raiz, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

test_that("separa autores terminados em '..' e em inicial", {
  r <- parse_referencia("FAVRAT, C. M. N.; REIS, FELIPE J.J.. Patient-targeted apps: A review. Brazilian Journal of Physical Therapy. , v.30, p.101262, 2026. Referências adicionais: Inglês. Home page: [doi:10.1016/j.bjpt.2025.101262]")
  expect_equal(r$autores, "FAVRAT, C. M. N.; REIS, FELIPE J.J.")
  expect_equal(r$titulo, "Patient-targeted apps: A review")
  expect_equal(r$veiculo, "Brazilian Journal of Physical Therapy")
  expect_equal(r$ano, 2026L)
  expect_equal(r$doi, "10.1016/j.bjpt.2025.101262")

  r <- parse_referencia("SARAGIOTTO, BRUNO T; MIYAMOTO, GISELA C. Effectiveness of a program. JOSPT. , v.00, p.1 - 31, 2025.")
  expect_equal(r$autores, "SARAGIOTTO, BRUNO T; MIYAMOTO, GISELA C")
  expect_equal(r$titulo, "Effectiveness of a program")
})

test_that("nome de citação colado ao título é separado e marcado para revisão", {
  r <- parse_referencia("Felipe J. J. ReisMonitora Realengo, 2021", nomes_citacao = c("Felipe J. J. Reis", "REIS, F."))
  expect_equal(r$autores, "Felipe J. J. Reis")
  expect_equal(r$titulo, "Monitora Realengo")
  expect_true(r$revisar)
  # "REIS, F." seguido de "J.J." NÃO é nome colado
  r <- parse_referencia("REIS, F.J.J.; SOARES, R.J.. Choosing Wisely Brazil. Physiotherapy. , v.1, p.1, 2021.", nomes_citacao = "REIS, F.")
  expect_equal(r$titulo, "Choosing Wisely Brazil")
})

test_that("DOI quebrado em duas linhas é reconstituído", {
  expect_equal(extrair_doi("[doi:10.17267/2675- 021x.2022.e4354]"), "10.17267/2675-021x.2022.e4354")
})

test_that("orientação e banca", {
  o <- parse_orientacao("Gabriela de Assis Neves. Uso da IA na Fisioterapia. 2022. Curso (Fisioterapia) - Instituto Federal X. Inst. financiadora: CNPq Referências adicionais: Brasil/Português.")
  expect_equal(o$aluno, "Gabriela de Assis Neves"); expect_equal(o$ano, 2022L)
  expect_equal(o$curso, "Fisioterapia"); expect_equal(o$financiadora, "CNPq")
  b <- parse_banca("COSTA, L. O. P.; REIS, FELIPE J.J.. Participação em banca de Carlos Tejedor. Cross-cultural adaptation, 2024. (Fisioterapia) Universidade Cidade de São Paulo.")
  expect_equal(b$aluno, "Carlos Tejedor"); expect_equal(b$ano, 2024L)
  expect_equal(b$instituicao, "Universidade Cidade de São Paulo")
})

test_that("classificação das abas", {
  expect_equal(classificar_producao(
    c("Artigos completos publicados em periódicos", "Outras produções bibliográficas",
      "Produtos tecnológicos sem registro ou patente", "Demais produções técnicas", "Trabalhos técnicos"),
    c(NA, "Outro, Tradução", NA, "Desenvolvimento de material didático ou instrucional", NA)),
    c("artigo_periodico", "traducao", "desenv_produto", "desenv_material", "servico_tecnico"))
})

test_that("leitor XML devolve o mesmo esquema (XML sintético)", {
  skip_if_not_installed("xml2")
  xml <- '<CURRICULO-VITAE NUMERO-IDENTIFICADOR="1234567890123456" DATA-ATUALIZACAO="26052026">
  <DADOS-GERAIS NOME-COMPLETO="Fulana de Tal" NOME-EM-CITACOES-BIBLIOGRAFICAS="TAL, F.;Fulana Tal"><RESUMO-CV TEXTO-RESUMO-CV-RH="Resumo"/></DADOS-GERAIS>
  <PRODUCAO-BIBLIOGRAFICA><ARTIGOS-PUBLICADOS><ARTIGO-PUBLICADO>
    <DADOS-BASICOS-DO-ARTIGO TITULO-DO-ARTIGO="Um artigo" ANO-DO-ARTIGO="2025" DOI="10.1/abc"/>
    <DETALHAMENTO-DO-ARTIGO TITULO-DO-PERIODICO-OU-REVISTA="Revista X"/>
    <AUTORES NOME-PARA-CITACAO="TAL, F." ORDEM-DE-AUTORIA="1"/>
  </ARTIGO-PUBLICADO></ARTIGOS-PUBLICADOS></PRODUCAO-BIBLIOGRAFICA></CURRICULO-VITAE>'
  f <- tempfile(fileext = ".xml"); writeLines(xml, f)
  x <- ler_lattes_xml(f)
  expect_equal(x$docente$nome, "Fulana de Tal")
  expect_equal(x$producao$titulo, "Um artigo")
  expect_equal(classificar_producao(x$producao$secao), "artigo_periodico")
})

test_that("PDF de exemplo: nenhum item perdido", {
  pdf <- file.path(raiz, "tests/testthat/fixtures/lattes_filtrado.pdf")
  skip_if_not(file.exists(pdf))
  x <- ler_lattes_pdf(pdf)
  expect_true(all(x$diagnostico$esperado == x$diagnostico$extraido))
  expect_equal(sum(x$producao$secao == "Artigos completos publicados em periódicos"), 86)
  expect_false(any(c("endereco", "telefone", "nascimento") %in% unlist(lapply(x, names))))
})

test_that("natureza de projeto do PDF e da página pública vira a mesma categoria", {
  x <- c("Projetos de pesquisa", "Pesquisa.", "Projeto de extensão", "Extensão.",
         "Projetos de desenvolvimento tecnológico", "Desenvolvimento.", "Ensino.", "Outra.", "", NA)
  expect_equal(normalizar_natureza_projeto(x),
               c("Pesquisa", "Pesquisa", "Extensão", "Extensão", "Desenvolvimento",
                 "Desenvolvimento", "Ensino", "Outra", NA, NA))
})
