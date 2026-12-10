# Configuração do observatório (R puro). Lido por build.R.
config <- list(
  programa = list(
    nome = "Programa de Pós-Graduação em Ciência, Tecnologia e Inovação em Saúde",
    sigla = "PPGCTIS",
    instituicao = "Instituto Federal do Rio de Janeiro (IFRJ)",
    nivel = "Mestrado Profissional",
    # Regex que reconhece orientações DESTE programa (campo curso do Lattes)
    # curso: aceita "Ciência,Tecnologia" e nome truncado sem "em Saúde";
    # o nome curto só conta se a instituição for o IFRJ (ver preparar_dados)
    filtro_curso = "Ci[eê]ncia,?\\s*Tecnologia e Inova[cç][aã]o em Sa[uú]de",
    filtro_curso_curto = "Ci[eê]ncia,?\\s*Tecnologia e Inova[cç][aã]o",
    filtro_instituicao = "Instituto F\\w*deral de Educa[cç][aã]o, Ci[eê]ncia e Tecnologia do Rio de Janeiro|IFRJ"
  ),
  # Período das abas de produção (anos inclusive). NULL = sem filtro.
  periodo = list(inicio = 2021, fim = 2028),
  # Domínio próprio para o GitHub Pages (ex.: subdomínio do IFRJ). NULL = endereço padrão
  # ppgctis.github.io/ObservatorioPPGCTIS. Se preenchido, build.R grava docs/CNAME; o DNS do
  # domínio precisa de um registro CNAME apontando para ppgctis.github.io.
  dominio = NULL,
  # Referências exibidas no rodapé de todas as páginas (texto + endereço do DOI)
  referencias = list(
    list(texto = "Ferreira, A. de S., & Fortes, J. (2025). FerreiraAS/observatorio: 2025-08-06 (Version ed3) [Computer software]. Zenodo.",
         link = "https://doi.org/10.5281/zenodo.16756173"),
    list(texto = "Ferreira, A. de S., Mota, J. D. H., & Dusek, P. M. (2026). Observatório: uma plataforma que interconecta redes de informação. Revista Observatório, 12(1), a01.",
         link = "https://doi.org/10.20873/uft.2447-4266.2026v12n1a01pt")
  ),
  # CV sem atualização há mais de N dias recebe alerta.
  dias_cv_desatualizado = 180,
  # saida = "docs": o GitHub Pages publica a pasta docs/ do branch main
  pastas = list(curriculos = "data/raw", manual = "data/manual", saida = "docs"),
  # Cores tiradas dos logotipos (verde/preto do PPGCTIS, verde do IFRJ)
  cores = list(primaria = "#1e7a3c", escura = "#0c1a12", secundaria = "#e09f3e", fundo = "#f5f8f6"),
  logos = list(programa = "www/logo_ppgctis.png", instituicao = "www/logo_ifrj.png")
)
