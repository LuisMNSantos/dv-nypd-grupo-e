library(shinytest2)

# simula um clique plotly num distrito (o plotly envia o clique ao Shiny como input "plotly_click-<source>")
clica_distrito <- function(app, boro) {
  app$run_js(sprintf("Shiny.setInputValue('plotly_click-fig4', JSON.stringify([{curveNumber: 1, pointNumber: 0, customdata: '%s'}]), {priority: 'event'});", boro))
  app$wait_for_idle()
}

test_that("a app arranca, responde aos controlos e ao clique", {
  app <- AppDriver$new(app_dir = "../..", name = "vd", width = 1400, height = 1300)
  pasta <- normalizePath("../../../fig")                       # screenshots vão para fig/ do projeto
  captura <- function(nome) {                                  # o get_screenshot não substitui ficheiros: apagar antes
    f <- file.path(pasta, nome); unlink(f); app$get_screenshot(f)
  }
  app$wait_for_idle()
  captura("app_1_inicio.png")

  app$set_inputs(ano = "2021"); app$wait_for_idle()
  captura("app_2_ano_2021.png")

  app$set_inputs(ano = "todos")
  clica_distrito(app, "Bronx")
  expect_match(app$get_value(output = "tit_det"), "Bronx")
  captura("app_3_detalhe_bronx.png")

  app$set_inputs(inf = "ROBBERY"); app$wait_for_idle()        # trocar pelo nome exato nos dados, se for outro
  expect_match(app$get_value(output = "tit_det"), "Bronx")     # o distrito mantém-se
  captura("app_4_robbery_bronx.png")
  app$stop()
})

test_that("os números da app batem com o notebook", {
  d <- readRDS("../../dados_app.rds")
  h2 <- d$boro_ano %>% dplyr::filter(grepl("HARRASSMENT 2", ofns_desc)) %>%
    dplyr::group_by(boro) %>%
    dplyr::summarise(p = sum(victims[sex == "Mulheres"]) / sum(victims))
  expect_equal(round(h2$p[h2$boro == "Bronx"], 2), 0.60)
  expect_equal(round(h2$p[h2$boro == "Brooklyn"], 2), 0.55)
  expect_equal(sum(d$susp_ano$n), sum(d$boro_ano$victims))
})
