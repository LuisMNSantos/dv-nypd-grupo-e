# ==============================================================================
# APP SHINY: Quem são as vítimas de crime de rua em Nova Iorque? (C4)
# ==============================================================================
# Lê só app/dados_app.rds (tabelas pequenas preparadas no notebook).
# Controlos: período e infração. Cliques: barra da Fig. 2 -> escolhe a infração;
# distrito da Fig. 4 -> destaca-o e mostra os suspeitos nesse distrito (duplo clique limpa).
library(shiny)
library(plotly)
library(dplyr)
library(ggplot2)
library(scales)

d <- readRDS("dados_app.rds")

# cores e formatos (iguais aos do notebook)
cor_medio    <- "#9CC3E4"   # mulheres
cor_azul     <- "#6FA3CF"   # homens
cor_destaque <- "#3A6EA5"   # destaques
cor_cinza2   <- "#E4E8EE"   # desconhecido
cor_ref      <- "grey45"    # linha dos 50%
cor_texto    <- "#1F3A5F"
num_pt   <- label_number(big.mark = " ")
nome_inf <- function(x) tools::toTitleCase(tolower(x))

# aspeto da página e dos gráficos (só aspeto: não muda dados nem interações)
letra <- "Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"             # letra do sistema, sem descarregar nada
tema  <- bslib::bs_theme(version = 5, primary = cor_destaque, fg = cor_texto, bg = "#FFFFFF",
                         base_font = letra, heading_font = letra, font_scale = 0.95)
css <- "
  body { background: #F3F6FA; }
  .cabecalho { background: #3A6EA5; color: white; padding: 18px 28px; margin: 0 -12px 22px; }
  .cabecalho h1 { font-size: 1.55rem; font-weight: 600; margin: 0; }
  .well { background: white; border: none; border-radius: 10px; box-shadow: 0 1px 8px rgba(31,58,95,.12); }
  .lateral-titulo { text-transform: uppercase; letter-spacing: .05em; font-size: .75rem; font-weight: 700;
                    color: #3A6EA5; margin: 14px 0 6px; }
  .lateral-titulo:first-child { margin-top: 0; }
  .card { border: none; border-radius: 10px; box-shadow: 0 1px 8px rgba(31,58,95,.12); margin-bottom: 22px; }
  .card-header { background: white; font-weight: 600; color: #1F3A5F; border-bottom: 1px solid #E4E8EE; }
  .help-block { display: block; margin-bottom: 8px; }
  .shiny-output-error-validation { color: #5B6B80; padding: 12px 4px; }
"

# letra, tooltip e fundo comuns a todos os gráficos (recebe o gráfico já construído)
estilo <- function(w) {
  L <- w$x$layout
  L$font          <- list(family = letra, color = cor_texto, size = 13)
  L$hoverlabel    <- list(bgcolor = "white", bordercolor = cor_destaque,
                          font = list(family = letra, color = cor_texto, size = 13))
  L$paper_bgcolor <- "white"; L$plot_bgcolor <- "white"
  for (ax in grep("^[xy]axis", names(L), value = TRUE)) L[[ax]]$tickfont$family <- letra
  L$annotations   <- lapply(L$annotations, function(a) { a$font$family <- letra; a })
  w$x$layout <- L
  w
}

# escolhas dos controlos
inf_h2       <- d$ordem_inf$ofns_desc[grepl("HARRASSMENT 2", d$ordem_inf$ofns_desc)]
escolhas_inf <- setNames(rev(d$ordem_inf$ofns_desc), nome_inf(rev(d$ordem_inf$ofns_desc)))
escolhas_ano <- c("2020-2025 (todos)" = "todos", setNames(as.character(2020:2025), 2020:2025))

# filtra uma tabela pelo período escolhido ("todos" = soma dos seis anos)
filtra_ano <- function(tab, ano) if (ano == "todos") tab else filter(tab, ano == as.integer(!!ano))
txt_ano    <- function(ano) if (ano == "todos") "2020-2025" else ano

# ------------------------------------------------------------------------------
# UI: o que aparece no ecrã
# ------------------------------------------------------------------------------
ui <- fluidPage(
  title = "Quem são as vítimas de crime de rua em Nova Iorque?",           # título do separador do browser
  theme = tema,
  tags$head(tags$style(HTML(css))),
  div(class = "cabecalho", h1("Quem são as vítimas de crime de rua em Nova Iorque?")),
  sidebarLayout(
    sidebarPanel(width = 3,
      div(class = "lateral-titulo", "Filtros"),
      selectInput("ano", "Período", escolhas_ano),
      selectInput("inf", "Infração (Figura 4 e suspeitos)", escolhas_inf, selected = inf_h2),
      div(class = "lateral-titulo", "Como usar"),
      helpText("Clique numa barra da Figura 2 para escolher essa infração."),
      helpText("Clique num distrito da Figura 4 para o destacar e ver os suspeitos nesse distrito; duplo clique para limpar."),
      div(class = "lateral-titulo", "Sobre os dados"),
      helpText("Contagens de queixas, não risco: não há dados de população."),
      helpText(d$fonte)
    ),
    mainPanel(width = 9,
      bslib::card(bslib::card_header(textOutput("tit2", inline = TRUE)),        # cada parte numa caixa com título
                  plotlyOutput("fig2", height = "520px")),
      bslib::card(bslib::card_header(textOutput("tit4", inline = TRUE)),
                  plotlyOutput("fig4", height = "380px")),
      bslib::card(bslib::card_header(textOutput("tit_det", inline = TRUE)),
                  plotlyOutput("detalhe", height = "260px"))
    )
  )
)

# ------------------------------------------------------------------------------
# SERVER: o que corre quando o utilizador mexe nos controlos ou clica
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---------------- Figura 2 ----------------
  output$tit2 <- renderText(paste0("Figura 2. Os homens são a maioria das vítimas em todas as infrações? (",
                                   txt_ano(input$ano), ")"))

  dados_fig2 <- reactive({
    filtra_ano(d$inf_ano, input$ano) %>%
      count(ofns_desc, sex, wt = n) %>%                                   # soma os anos do período
      group_by(ofns_desc) %>%
      mutate(total = sum(n), share = n / total) %>%
      ungroup() %>%
      mutate(inf   = nome_inf(ofns_desc),
             label = paste0(inf, "\n(n = ", num_pt(total), ")"),
             ordem = match(ofns_desc, d$ordem_inf$ofns_desc),            # mesma ordem em todos os anos
             sex   = factor(sex, levels = c("Mulheres", "Homens")),
             tip   = paste0("<b>", inf, "</b><br>", txt_ano(input$ano), "<br>",
                            sex, ": ", percent(share, accuracy = 0.1), "<br>",
                            "Queixas: ", num_pt(n), " de ", num_pt(total), "<br><i>Clique para ver por distrito</i>"))
  })

  output$fig2 <- renderPlotly({
    p <- ggplot(dados_fig2(), aes(x = share, y = reorder(label, ordem), fill = sex,
                                  text = tip, key = ofns_desc)) +           # key: a infração clicada
      geom_col(width = 0.7) +
      geom_vline(xintercept = 0.5, linetype = "dashed", colour = cor_ref) +
      geom_text(aes(label = percent(share, accuracy = 1)),
                position = position_stack(vjust = 0.5), size = 4, colour = cor_texto) +
      scale_x_continuous(labels = percent, expand = c(0, 0)) +
      scale_fill_manual(values = c("Homens" = cor_azul, "Mulheres" = cor_medio), breaks = c("Homens", "Mulheres")) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 13) + theme(panel.grid = element_blank())
    ggplotly(p, tooltip = "text", source = "fig2") %>%
      layout(legend = list(orientation = "h", x = 0, y = -0.08, traceorder = "reversed")) %>%   # Homens, Mulheres (como na figura estática)
      config(displayModeBar = FALSE) %>%
      event_register("plotly_click") %>%
      plotly_build() %>%
      estilo()
  })

  # clicar numa barra da Figura 2 escolhe essa infração
  observeEvent(event_data("plotly_click", source = "fig2"), {
    k <- unlist(event_data("plotly_click", source = "fig2")$key)[1]
    if (!is.null(k) && k %in% d$ordem_inf$ofns_desc) updateSelectInput(session, "inf", selected = k)
  })

  # ---------------- Figura 4 ----------------
  boro_sel     <- reactiveVal(NULL)                                        # distrito clicado (NULL = nenhum)
  ultimo_duplo <- reactiveVal(Sys.time() - 10)                             # hora do último duplo clique

  observeEvent(event_data("plotly_click", source = "fig4"), {
    # num duplo clique em cima de um ponto, o plotly envia mais um clique logo a seguir: ignorá-lo
    if (as.numeric(difftime(Sys.time(), ultimo_duplo(), units = "secs")) < 1) return()
    cd <- unlist(event_data("plotly_click", source = "fig4")$customdata)[1]
    if (!is.null(cd)) boro_sel(cd)
  })
  observeEvent(event_data("plotly_doubleclick", source = "fig4"), {
    ultimo_duplo(Sys.time())
    boro_sel(NULL)
  })

  output$tit4 <- renderText(paste0("Figura 4. ", nome_inf(input$inf), ": em que distritos? (", txt_ano(input$ano), ")"))

  dados_fig4 <- reactive({
    filtra_ano(d$boro_ano, input$ano) %>%
      filter(ofns_desc == input$inf) %>%
      count(boro, sex, wt = victims, name = "victims")
  })

  # um painel lollipop; o distrito clicado fica a cor cheia, os outros a 25%
  # (o "pau" é uma barra fina para poder ter opacidade por distrito)
  painel4 <- function(df, valor, lab, tip, cor, sel) {
    op   <- if (is.null(sel)) rep(1, nrow(df)) else ifelse(df$boro == sel, 1, 0.25)
    txtc <- ifelse(op == 1, cor_texto, "rgba(31,58,95,0.3)")
    plot_ly(df, y = ~boro, customdata = ~boro, source = "fig4") %>%
      add_bars(x = valor, orientation = "h", width = 0.12, hoverinfo = "none",
               marker = list(color = cor_medio, opacity = op)) %>%
      add_markers(x = valor, hovertext = tip, hoverinfo = "text",
                  marker = list(size = 14, color = cor, opacity = op,
                                line = list(color = cor_destaque, width = 1.5))) %>%
      add_text(x = valor, text = paste0("  ", lab), textposition = "middle right",   # 2 espaços: o número não fica em cima do ponto
               hoverinfo = "none",
               textfont = list(color = txtc, size = 12))
  }

  output$fig4 <- renderPlotly({
    b   <- dados_fig4()
    sel <- boro_sel()
    validate(need(nrow(b) > 0, "Sem queixas para esta infração neste período."))

    h <- b %>% filter(sex == "Homens")   %>% arrange(victims)
    m <- b %>% filter(sex == "Mulheres") %>% arrange(victims)
    pct <- b %>%
      group_by(boro) %>%
      summarise(mulheres = sum(victims[sex == "Mulheres"]), total = sum(victims), .groups = "drop") %>%
      mutate(valor = mulheres / total) %>%
      arrange(valor)

    tip_sexo <- function(df, quem) paste0("<b>", df$boro, "</b> · vítimas ", quem, "<br>",
                                          "Queixas: ", num_pt(df$victims), "<br>",
                                          percent(df$victims / sum(df$victims), accuracy = 1),
                                          " das vítimas ", quem, " da cidade")
    p1 <- painel4(h, h$victims, num_pt(h$victims), tip_sexo(h, "homens"),   cor_azul,  sel)
    p2 <- painel4(m, m$victims, num_pt(m$victims), tip_sexo(m, "mulheres"), cor_medio, sel)
    p3 <- painel4(pct, pct$valor, percent(pct$valor, accuracy = 1),
                  paste0("<b>", pct$boro, "</b><br>", percent(pct$valor, accuracy = 1), " das vítimas são mulheres<br>",
                         "(", num_pt(pct$mulheres), " em ", num_pt(pct$total), " queixas)"),
                  cor_destaque, sel)

    eixo_y <- function(df) list(title = "", categoryorder = "array", categoryarray = df$boro,
                                fixedrange = TRUE)                                        # maior em cima
    tit    <- function(txt, x) list(text = paste0("<b>", txt, "</b>"), x = x, y = 1.12, xref = "paper",
                                    yref = "paper", showarrow = FALSE, xanchor = "center")
    max_x  <- max(b$victims) * 1.35                       # mesmo eixo x nos painéis 1 e 2, com espaço para os números

    fig <- subplot(p1, p2, p3, nrows = 1, widths = c(0.36, 0.36, 0.28), margin = 0.07) %>%
      layout(showlegend = FALSE, separators = ", ",
             yaxis  = eixo_y(h), yaxis2 = eixo_y(m), yaxis3 = eixo_y(pct),
             xaxis  = list(title = "Nº de queixas", range = c(0, max_x), tickformat = ",d", fixedrange = TRUE),   # fixedrange: o duplo clique não mexe nos eixos
             xaxis2 = list(title = "Nº de queixas", range = c(0, max_x), tickformat = ",d", fixedrange = TRUE),
             xaxis3 = list(title = "% de vítimas mulheres", range = c(0, 1.15),
                           tickvals = c(0, 0.25, 0.5, 0.75, 1), tickformat = ".0%", fixedrange = TRUE),
             annotations = list(tit("Vítimas homens", 0.18), tit("Vítimas mulheres", 0.57),
                                tit("% de vítimas mulheres", 0.87)),
             margin = list(t = 50)) %>%
      config(displayModeBar = FALSE) %>%
      event_register("plotly_click") %>%
      event_register("plotly_doubleclick")

    # linha dos 50% no painel 3: depois do subplot, o layout(shapes = ...) era apagado,
    # por isso junta-se ao gráfico já construído
    fig <- plotly_build(fig)
    fig$x$layout$shapes <- list(list(type = "line", xref = "x3", yref = "y3 domain", x0 = 0.5, x1 = 0.5,
                                     y0 = 0, y1 = 1, line = list(dash = "dash", color = "grey")))
    estilo(fig)
  })

  # ---------------- Detalhe: suspeitos no distrito clicado ----------------
  output$tit_det <- renderText({
    if (is.null(boro_sel())) "Suspeitos por distrito"
    else paste0("Suspeitos em ", boro_sel(), ": ", nome_inf(input$inf), ", ", txt_ano(input$ano))
  })

  output$detalhe <- renderPlotly({
    validate(need(!is.null(boro_sel()), "Clique num distrito da Figura 4 para ver o sexo dos suspeitos nesse distrito."))
    s <- filtra_ano(d$susp_ano, input$ano) %>%
      filter(ofns_desc == input$inf, boro == boro_sel()) %>%
      count(sex, suspect, wt = n) %>%
      group_by(sex) %>%
      mutate(total = sum(n), share = n / total) %>%
      ungroup()
    validate(need(nrow(s) > 0, "Sem queixas para esta combinação."))

    s <- s %>%
      mutate(victim  = paste0("Vítimas ", tolower(sex), " (n = ", num_pt(total), ")"),
             suspect = factor(suspect, levels = c("Desconhecido", "Mulher", "Homem")),
             tip     = paste0("<b>", victim, "</b><br>Suspeito ", tolower(suspect), ": ",
                              percent(share, accuracy = 1), " (", num_pt(n), " queixas)"))
    s$victim <- factor(s$victim, levels = unique(s$victim[order(s$sex, decreasing = TRUE)]))   # homens em cima

    p <- ggplot(s, aes(x = share, y = victim, fill = suspect, text = tip)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = ifelse(share >= 0.04, percent(share, accuracy = 1), "")),
                position = position_stack(vjust = 0.5), size = 4, colour = cor_texto) +
      scale_x_continuous(labels = percent, expand = c(0, 0)) +
      scale_fill_manual(values = c("Homem" = cor_azul, "Mulher" = cor_medio, "Desconhecido" = cor_cinza2),
                        breaks = c("Homem", "Mulher", "Desconhecido")) +
      labs(x = NULL, y = NULL, fill = "Suspeito") +
      theme_minimal(base_size = 13) + theme(panel.grid = element_blank())
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", x = 0, y = -0.25, traceorder = "reversed")) %>%   # Homem, Mulher, Desconhecido (como na Figura 3)
      config(displayModeBar = FALSE) %>%
      plotly_build() %>%
      estilo()
  })
}

shinyApp(ui, server)
