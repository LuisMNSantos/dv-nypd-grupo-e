# ==============================================================================
# gerar_colab.R — cria R/code.ipynb (para o Colab) a partir de R/code.R
# ==============================================================================
# O notebook tem exatamente o código do code.R, partido em células (uma por capítulo),
# mais uma célula por gráfico para o ver com as interações. Não editar o .ipynb à mão:
# mudar o code.R e correr outra vez este script (a partir da pasta R/):
#   Rscript gerar_colab.R

linhas <- readLines("code.R", encoding = "UTF-8")

# início de cada parte: a linha "# ----" antes de um título de secção
titulos <- grep("^# (PALETA|LIMPEZA|[0-9]\\. |EXPORTAÇÃO)", linhas)
inicios <- c(1, titulos - 1)
fins    <- c(inicios[-1] - 1, length(linhas))
nomes   <- c("Preparação: pacotes, funções e opções",
             sub("^# ", "", linhas[titulos]))

celula_md   <- function(txt) list(cell_type = "markdown", metadata = setNames(list(), character(0)),
                                  source = as.list(paste0(txt, c(rep("\n", length(txt) - 1), ""))))
celula_code <- function(txt) {
  while (length(txt) && txt[length(txt)] == "") txt <- txt[-length(txt)]       # sem linhas vazias no fim
  list(cell_type = "code", execution_count = NULL, metadata = setNames(list(), character(0)),
       outputs = list(), source = as.list(paste0(txt, c(rep("\n", length(txt) - 1), ""))))
}

cells <- list(
  celula_md(c(
    "# Projeto NYPD (Grupo E) — código para o Colab",
    "",
    "Gerado a partir de `R/code.R` com `R/gerar_colab.R` (o código é o mesmo).",
    "",
    "**Como correr no Colab**",
    "1. *Runtime → Change runtime type → R*.",
    "2. Carregar `nypd_2020_2026.rds` para a pasta de ficheiros (à esquerda).",
    "3. Na 1.ª célula de código, escolher `GUARDAR_FIGURAS <- TRUE` (grava um PNG de cada gráfico) ou `FALSE` (não grava).",
    "4. *Runtime → Run all*. No fim fica `app_bundle.rds` na pasta de ficheiros: é o ficheiro que a app Shiny lê (vai para `app/`).")),
  celula_code(c(
    "# instala os pacotes que faltarem (o Colab já traz a maioria)",
    "pkgs <- c(\"ggplot2\", \"dplyr\", \"scales\", \"stringr\", \"tidyr\", \"lubridate\", \"plotly\")",
    "novos <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]",
    "if (length(novos)) install.packages(novos)"))
)

for (i in seq_along(inicios)) {
  bloco <- linhas[inicios[i]:fins[i]]
  cells <- c(cells, list(celula_md(paste("##", nomes[i])), celula_code(bloco)))
  figs <- unique(sub(" <-.*", "", grep("^fig_(st|res|pbl|hosp)_[a-z0-9_]+ <-", bloco, value = TRUE)))
  for (f in figs) cells <- c(cells, list(celula_code(f)))                        # um gráfico por célula
}

nb <- list(cells = cells,
           metadata = list(kernelspec = list(display_name = "R", language = "R", name = "ir"),
                           language_info = list(name = "R")),
           nbformat = 4L, nbformat_minor = 5L)
writeLines(jsonlite::toJSON(nb, auto_unbox = TRUE, pretty = 1, null = "null"), "code.ipynb", useBytes = TRUE)

# controlo: juntando as células das partes (sem a de instalação nem as dos gráficos) tem de dar o code.R
cod    <- Filter(function(x) x$cell_type == "code", cells)[-1]                  # sem a de instalação
e_fig  <- vapply(cod, function(x) grepl("^fig_(st|res|pbl|hosp)_[a-z0-9_]+$", x$source[[1]]), logical(1))
junto  <- unlist(lapply(cod[!e_fig], function(x) sub("\n$", "", unlist(x$source))))
cat("Células:", length(cells), "| gráficos:", sum(e_fig),
    "| igual ao code.R (sem linhas vazias):", identical(junto[junto != ""], linhas[linhas != ""]), "\n")
