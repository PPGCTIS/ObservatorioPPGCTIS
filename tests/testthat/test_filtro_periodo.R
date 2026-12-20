raiz <- normalizePath(file.path(testthat::test_path(), "..", ".."))
source(file.path(raiz, "config.R"), encoding = "UTF-8")
for (f in list.files(file.path(raiz, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

dados_exemplo <- function() list(
  producao = data.frame(ano = c(2021, 2021, 2022, 2024, 2024),
                        aba = c("artigo_periodico", "livro", "artigo_periodico", "software", "artigo_periodico"),
                        grupo = c("bibliografica", "bibliografica", "bibliografica", "tecnica", "bibliografica")),
  orientacoes = data.frame(ano = c(2022, 2024, 2019), do_programa = c(TRUE, TRUE, TRUE),
                           nivel = c("mestrado", "mestrado", "mestrado")),
  projetos = data.frame(inicio = c(2019, 2019, 2022, 2010), fim = c(NA, NA, 2023, 2015),
                        titulo = c("Projeto A", "projeto  a ", "Projeto B", "Projeto C")),
  gerado_em = as.POSIXct("2024-06-01")
)

test_that("resumo preenche anos sem produção e marca o ano corrente como parcial", {
  r <- resumo_por_ano(dados_exemplo())
  expect_equal(r$anos, 2021:2024)
  expect_equal(r$producao$artigos, c(1, 1, 0, 1))
  expect_equal(r$producao$tecnica, c(0, 0, 0, 1))
  expect_equal(r$ano_parcial, 2024L)
})

test_that("projeto de vários docentes conta uma vez", {
  r <- resumo_por_ano(dados_exemplo())
  expect_equal(nrow(r$projetos), 3)
  expect_equal(indicadores_periodo(r)$projetos, 1)  # todo o período: em andamento
})

test_that("indicadores respeitam o intervalo escolhido", {
  r <- resumo_por_ano(dados_exemplo())
  i <- indicadores_periodo(r, 2022, 2023, todo = FALSE)
  expect_equal(i$artigos, 1); expect_equal(i$tecnica, 0)
  expect_equal(i$dissertacoes, 1)
  expect_equal(i$projetos, 2)  # A (em andamento desde 2019) e B (2022–2023); C acabou em 2015
  expect_equal(indicadores_periodo(r, 2024, 2024, todo = FALSE)$projetos, 1)
})

test_that("quadriênios da CAPES cobrem os anos", {
  expect_equal(quadrienios_capes(2021:2026), list(c(2021, 2024), c(2025, 2028)))
  expect_equal(quadrienios_capes(2019:2021), list(c(2017, 2020), c(2021, 2024)))
})
