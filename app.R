# ==============================================================================
# APP.R -- Calculadora de inflación personal (estilo dashboard, ref. 911 app)
# ==============================================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(scales)
library(tidyr)

# ------------------------------------------------------------------------
# 1. Datos -- con coerción explícita de tipos justo al leer, para que
#    ningún join/filter falle en silencio por un desajuste texto/número
# ------------------------------------------------------------------------
inflacion_categoria <- read.csv("data/inflacion_categoria.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio), categoria_id = as.character(categoria_id))

inflacion_quintil <- read.csv("data/inflacion_quintil.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio), quintil = as.integer(quintil))

cesta_media_quintil <- read.csv("data/cesta_media_quintil.csv", stringsAsFactors = FALSE) %>%
  mutate(quintil = as.integer(quintil), categoria_id = as.character(categoria_id)) %>%
  filter(!is.na(categoria_id))

umbrales_quintil <- read.csv("data/umbrales_quintil.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio), quintil = as.integer(quintil))

inflacion_nacional <- read.csv("data/inflacion_nacional.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio))

ANIOS <- sort(unique(inflacion_categoria$anio))

# Aviso en consola si alguna tabla clave viene vacía tras la coerción --
# más fácil de detectar que un "0" mudo en la interfaz
stopifnot(
  "inflacion_quintil está vacía" = nrow(inflacion_quintil) > 0,
  "inflacion_nacional está vacía" = nrow(inflacion_nacional) > 0,
  "umbrales_quintil está vacía" = nrow(umbrales_quintil) > 0
)

# ------------------------------------------------------------------------
# 2. Textos e idioma
# ------------------------------------------------------------------------
TR <- list(
  title       = c(en = "How does inflation really affect YOUR household?",
                   es = "¿Cómo te afecta REALMENTE la inflación a ti?"),
  gasto_lbl   = c(en = "Annual household expenditure (€)", es = "Gasto anual del hogar (€)"),
  gasto_help  = c(en = "Roughly: annual income minus what you saved that year.",
                   es = "Aproximadamente: ingresos anuales menos lo ahorrado ese año."),
  adultos_lbl = c(en = "Adults", es = "Adultos"),
  menores_lbl = c(en = "Children under 14", es = "Menores de 14"),
  anio_lbl    = c(en = "Year", es = "Año"),
  calc_btn    = c(en = "Calculate my inflation", es = "Calcular mi inflación"),
  dot_quintil = c(en = "Your spending group", es = "Tu grupo de gasto"),
  dot_infl    = c(en = "Your inflation", es = "Tu inflación"),
  dot_nac     = c(en = "Official national rate", es = "Tasa oficial nacional"),
  dot_diff    = c(en = "Difference", es = "Diferencia"),
  above       = c(en = "above", es = "por encima"),
  below       = c(en = "below", es = "por debajo"),
  detail_hdr  = c(en = "What's driving it", es = "Qué lo explica"),
  detail_sub  = c(en = "biggest contributor for your group",
                   es = "categoría que más pesa en tu grupo"),
  plot1_title = c(en = "Where your group's inflation comes from", es = "De dónde viene la inflación de tu grupo"),
  plot1_note  = c(en = "\"Your group\" = households with similar spending and size, based on real data.",
                   es = "\"Tu grupo\" = hogares con un gasto y tamaño similar al tuyo, según datos reales."),
  plot1_you   = c(en = "Households like yours", es = "Hogares como el tuyo"),
  plot1_nat   = c(en = "National average", es = "Media nacional"),
  plot1_y     = c(en = "Contribution (p.p.)", es = "Contribución (p.p.)"),
  plot2_title = c(en = "How your group's inflation evolved, 2006-2025",
                   es = "Evolución de la inflación de tu grupo, 2006-2025"),
  plot2_y     = c(en = "Inflation (%)", es = "Inflación (%)"),
  plot2_you   = c(en = "Your quintile", es = "Tu quintil"),
  plot2_nat   = c(en = "National", es = "Nacional"),
  no_data     = c(en = "No data available for this selection yet.",
                   es = "Todavía no hay datos para esta selección."),
  footer_html = c(
    en = "Data: <a href='https://www.ine.es' target='_blank'>INE</a> (Household Budget Survey & CPI), from my undergraduate thesis on <a href='https://agathadelolmo.github.io/portfolio/projects/tfg_eng.pdf' target='_blank'> Inflationary Inequality in Spain (2006-2025)</a>. Built with R & Shiny by <a href='https://github.com/agathadelolmo' target='_blank'>Ágatha del Olmo</a>.",
    es = "Datos: <a href='https://www.ine.es' target='_blank'>INE</a> (EPF e IPC), a partir de mi Trabajo de Fin de Grado sobre <a href='https://agathadelolmo.github.io/portfolio/projects/tfg_eng.pdf' target='_blank'> Desigualdad Inflacionaria en España (2006-2025)</a>. Hecho con R y Shiny por <a href='https://github.com/agathadelolmo' target='_blank'>Ágatha del Olmo</a>."
  )
)
t_ <- function(key, lang) unname(TR[[key]][lang])

CAT_NAMES <- list(
  "1"="Food & drink|Alimentación", "2"="Alcohol & tobacco|Alcohol y tabaco",
  "3"="Clothing|Vestido", "4"="Housing & utilities|Vivienda y suministros",
  "5"="Household goods|Menaje", "6"="Health|Salud", "7"="Transport|Transporte",
  "8"="Communications|Comunicaciones", "9"="Leisure & culture|Ocio y cultura",
  "10"="Education|Enseñanza", "11"="Restaurants & hotels|Restaurantes y hoteles",
  "12"="Other|Otros"
)
cat_name <- function(cid, lang) {
  entry <- CAT_NAMES[[as.character(cid)]]
  if (is.null(entry)) return(as.character(cid))
  parts <- strsplit(entry, "\\|")[[1]]
  if (lang == "en") parts[1] else parts[2]
}

# ------------------------------------------------------------------------
# 3. Cálculo
# ------------------------------------------------------------------------
escala_ocde <- function(adultos, menores) 1 + max(adultos - 1, 0) * 0.7 + menores * 0.5

clasificar_quintil <- function(gasto_percap, anio_sel) {
  u <- umbrales_quintil %>% filter(anio == anio_sel) %>% arrange(quintil)
  if (nrow(u) == 0) return(NA_integer_)
  q <- which(gasto_percap <= u$gasto_percap_max)
  if (length(q) == 0) return(5L)
  min(q)
}

# Interpola linealmente la inflación entre la media de un quintil y la del
# adyacente, según la posición exacta del gasto per cápita del usuario --
# evita el salto brusco al cruzar un umbral. rule=2 mantiene el valor del
# extremo fuera del rango cubierto (por debajo de Q1 o por encima de Q5).
interpolar_inflacion <- function(gasto_percap, anio_sel) {
  u <- umbrales_quintil %>% filter(anio == anio_sel) %>% arrange(quintil)
  infl <- inflacion_quintil %>% filter(anio == anio_sel) %>% arrange(quintil)
  if (nrow(u) < 5 || nrow(infl) < 5) return(NA_real_)

  u4 <- u$gasto_percap_max[4]
  anchors_x <- c(u$gasto_percap_max[1] / 2,
                 (u$gasto_percap_max[1] + u$gasto_percap_max[2]) / 2,
                 (u$gasto_percap_max[2] + u$gasto_percap_max[3]) / 2,
                 (u$gasto_percap_max[3] + u$gasto_percap_max[4]) / 2,
                 u4 * 1.2)
  anchors_y <- infl$inflacion_media[order(infl$quintil)]

  approx(x = anchors_x, y = anchors_y, xout = gasto_percap, rule = 2)$y
}

# ------------------------------------------------------------------------
# 4. CSS -- replica la línea visual de referencia: barra oscura arriba,
#    panel lateral gris claro, filas de punto de color, botón oscuro
#    redondeado, bloques de detalle con borde lateral de color.
# ------------------------------------------------------------------------
CSS <- "
  body { font-family: -apple-system, 'Segoe UI', Helvetica, Arial, sans-serif; background: #FFFFFF; }
  .app-header { background: #5F7380; color: #FFFFFF; padding: 22px 32px; margin: -15px -15px 20px -15px; }
  .app-header h2 { margin: 0; font-weight: 600; font-size: 26px; }
  .sidebar-panel { background: #F2F2F2; border-radius: 10px; padding: 20px; }
  .stat-row { display: flex; align-items: center; margin-bottom: 10px; font-size: 16px; }
  .dot { width: 13px; height: 13px; border-radius: 50%; display: inline-block; margin-right: 10px; flex-shrink: 0; }
  .dot-navy { background: #2C3E50; }
  .dot-terra { background: #C1440E; }
  .dot-up { background: #C0392B; }
  .dot-down { background: #1A7A72; }
  .btn-calc { background: #2C3E50; color: white; border: none; border-radius: 8px;
              padding: 12px 18px; width: 100%; font-size: 16px; font-weight: 500; }
  .btn-calc:hover { background: #1F2D3A; color: white; }
  .divider { border: none; border-top: 1px solid #D8D8D8; margin: 18px 0; }
  .detail-block { border-left: 4px solid #C1440E; padding: 4px 0 4px 12px; margin-bottom: 14px; }
  .detail-block.alt { border-left-color: #2C3E50; }
  .detail-block .cat { font-weight: 600; font-size: 15px; }
  .detail-block .val { color: #555; font-size: 14px; }
  .big-stat { font-size: 15px; color: #555; margin-bottom: 2px; }
  .big-stat .n { font-size: 34px; font-weight: 700; color: #1A1A1A; }
  .chart-title { font-weight: 700; font-size: 17px; color: #1A1A1A; margin-bottom: 2px; }
  .chart-note { font-size: 12.5px; color: #888; margin-bottom: 10px; }
  .app-footer { font-size: 12.5px; color: #888; padding: 18px 32px 24px 32px; margin-top: 10px; }
  .app-footer a { color: #777; text-decoration: underline; }
"

# ------------------------------------------------------------------------
# 5. UI
# ------------------------------------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML(CSS))),
  div(class = "app-header",
      fluidRow(
        column(9, uiOutput("titulo_ui")),
        column(3, div(style = "text-align:right; padding-top:6px;",
                       radioButtons("idioma", NULL, choices = c("EN" = "en", "ES" = "es"),
                                    selected = "en", inline = TRUE)))
      )
  ),
  sidebarLayout(
    sidebarPanel(
      width = 4, class = "sidebar-panel",
      uiOutput("sidebar_inputs")
    ),
    mainPanel(
      width = 8,
      uiOutput("resultado_top"),
      br(),
      uiOutput("plot1_header_ui"),
      plotOutput("plot_categorias", height = "300px"),
      br(),
      uiOutput("plot2_header_ui"),
      plotOutput("plot_historico", height = "300px")
    )
  ),
  uiOutput("footer_ui")
)

# ------------------------------------------------------------------------
# 6. Server
# ------------------------------------------------------------------------
server <- function(input, output, session) {

  `%||%` <- function(a, b) if (is.null(a)) b else a
  lang <- reactive({ if (is.null(input$idioma)) "en" else input$idioma })

  output$titulo_ui <- renderUI(h2(t_("title", lang())))

  output$plot1_header_ui <- renderUI({
    l <- lang()
    tagList(
      div(class = "chart-title", t_("plot1_title", l)),
      div(class = "chart-note", t_("plot1_note", l))
    )
  })
  output$plot2_header_ui <- renderUI(div(class = "chart-title", t_("plot2_title", lang())))

  output$footer_ui <- renderUI(div(class = "app-footer", HTML(t_("footer_html", lang()))))

  output$sidebar_inputs <- renderUI({
    l <- lang()
    tagList(
      numericInput("gasto_total", t_("gasto_lbl", l), value = isolate(input$gasto_total) %||% 24000, min = 0, step = 500),
      helpText(t_("gasto_help", l)),
      numericInput("adultos", t_("adultos_lbl", l), value = isolate(input$adultos) %||% 1, min = 1, max = 10),
      numericInput("menores", t_("menores_lbl", l), value = isolate(input$menores) %||% 0, min = 0, max = 10),
      selectInput("anio_sel", t_("anio_lbl", l), choices = ANIOS, selected = isolate(input$anio_sel) %||% max(ANIOS)),
      actionButton("calcular", t_("calc_btn", l), class = "btn-calc", icon = icon("calculator")),
      hr(class = "divider"),
      uiOutput("stat_rows"),
      hr(class = "divider"),
      h4(t_("detail_hdr", l)),
      p(class = "text-muted", style = "font-size:13px;", t_("detail_sub", l)),
      uiOutput("detail_blocks")
    )
  })

  # -- Cálculo principal --
  resultado <- eventReactive(input$calcular, {
    req(input$gasto_total, input$adultos, input$anio_sel)
    anio_sel <- as.integer(input$anio_sel)
    escala <- escala_ocde(input$adultos, input$menores %||% 0)
    gasto_percap <- input$gasto_total / escala / 12
    q <- clasificar_quintil(gasto_percap, anio_sel)
    validate(need(!is.na(q), t_("no_data", lang())))

    # Cifra principal: interpolada de forma continua, no la media plana del quintil
    infl_q <- interpolar_inflacion(gasto_percap, anio_sel)
    validate(need(!is.na(infl_q), t_("no_data", lang())))

    infl_nac_row <- inflacion_nacional %>% filter(anio == anio_sel)
    infl_nac <- if (nrow(infl_nac_row) > 0) infl_nac_row$inflacion_nacional[1] else NA_real_

    # La cesta de categorías sigue usando el quintil discreto más cercano
    # (interpolar también las proporciones de gasto sería mucho más complejo
    # y aporta poco para un desglose que solo es ilustrativo)
    shares_q <- cesta_media_quintil %>% filter(quintil == q)

    list(quintil = q, infl_q = infl_q, infl_nac = infl_nac, shares_q = shares_q,
         anio_sel = anio_sel, gasto_percap = gasto_percap)
  }, ignoreNULL = FALSE)

  output$resultado_top <- renderUI({
    r <- tryCatch(resultado(), error = function(e) NULL)
    if (is.null(r)) return(NULL)
    l <- lang()
    div(class = "big-stat",
        span(t_("dot_infl", l), ": "),
        span(class = "n", sprintf("%.2f%%", r$infl_q * 100)))
  })

  output$stat_rows <- renderUI({
    r <- tryCatch(resultado(), error = function(e) NULL)
    l <- lang()
    if (is.null(r)) return(p(class = "text-muted", "—"))
    diff <- (r$infl_q - r$infl_nac) * 100
    dir_txt <- if (diff >= 0) t_("above", l) else t_("below", l)
    dot_diff_class <- if (diff >= 0) "dot-up" else "dot-down"
    tagList(
      div(class = "stat-row", span(class = "dot dot-navy"), sprintf("%s: %d / 5", t_("dot_quintil", l), r$quintil)),
      div(class = "stat-row", span(class = "dot dot-terra"), sprintf("%s: %.2f%%", t_("dot_infl", l), r$infl_q * 100)),
      div(class = "stat-row", span(class = "dot", style = "background:#B8B4AC;"), sprintf("%s: %.2f%%", t_("dot_nac", l), r$infl_nac * 100)),
      div(class = "stat-row", span(class = paste("dot", dot_diff_class)),
          sprintf("%s: %.2f pp %s", t_("dot_diff", l), abs(diff), dir_txt))
    )
  })

  output$detail_blocks <- renderUI({
    r <- tryCatch(resultado(), error = function(e) NULL)
    l <- lang()
    if (is.null(r)) return(NULL)
    infl_anio <- inflacion_categoria %>% filter(anio == r$anio_sel)
    top2 <- r$shares_q %>%
      left_join(infl_anio %>% select(categoria_id, inflacion), by = "categoria_id") %>%
      mutate(contrib = share_medio * inflacion) %>%
      arrange(desc(contrib)) %>%
      slice_head(n = 2)

    tagList(lapply(seq_len(nrow(top2)), function(i) {
      cls <- if (i == 1) "detail-block" else "detail-block alt"
      div(class = cls,
          div(class = "cat", cat_name(top2$categoria_id[i], l)),
          div(class = "val", sprintf("%.2f p.p. (%.0f%% %s)", top2$contrib[i] * 100,
                                      top2$share_medio[i] * 100,
                                      if (l == "en") "of spending" else "del gasto")))
    }))
  })

  output$plot_categorias <- renderPlot({
    r <- tryCatch(resultado(), error = function(e) NULL)
    req(r)
    l <- lang()
    infl_anio <- inflacion_categoria %>% filter(anio == r$anio_sel)
    share_nac <- cesta_media_quintil %>% group_by(categoria_id) %>%
      summarise(share = mean(share_medio, na.rm = TRUE), .groups = "drop")

    df <- r$shares_q %>% select(categoria_id, share_grupo = share_medio) %>%
      left_join(share_nac, by = "categoria_id") %>%
      left_join(infl_anio %>% select(categoria_id, inflacion), by = "categoria_id") %>%
      mutate(categoria = sapply(categoria_id, cat_name, lang = l),
             contrib_grupo = share_grupo * inflacion,
             contrib_nacional = share * inflacion) %>%
      select(categoria, contrib_grupo, contrib_nacional) %>%
      pivot_longer(-categoria, names_to = "tipo", values_to = "contrib")

    ggplot(df, aes(x = reorder(categoria, contrib), y = contrib * 100, fill = tipo)) +
      geom_col(position = position_dodge(width = 0.72), width = 0.65) +
      coord_flip() +
      scale_fill_manual(values = c(contrib_grupo = "#C1440E", contrib_nacional = "#B8B4AC"),
                         labels = c(t_("plot1_you", l), t_("plot1_nat", l)), name = NULL) +
      labs(x = NULL, y = t_("plot1_y", l)) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top", panel.grid.major.y = element_blank(),
            panel.grid.minor = element_blank(), axis.line.x = element_line(color = "#D8D8D8"))
  })

  output$plot_historico <- renderPlot({
    r <- tryCatch(resultado(), error = function(e) NULL)
    req(r)
    l <- lang()

    # Interpola tu posición exacta de gasto en CADA año de la serie -- no
    # solo en el año seleccionado -- para que la línea sea una curva suave
    # coherente con la cifra principal, no una media de quintil plana.
    serie_quintil <- tibble(anio = ANIOS) %>%
      mutate(inflacion = sapply(anio, function(a) interpolar_inflacion(r$gasto_percap, a)),
             serie = t_("plot2_you", l))
    serie_nacional <- inflacion_nacional %>%
      transmute(anio, serie = t_("plot2_nat", l), inflacion = inflacion_nacional)

    df <- bind_rows(serie_quintil, serie_nacional)
    validate(need(nrow(serie_quintil) > 1, t_("no_data", l)))

    ggplot(df, aes(x = anio, y = inflacion * 100, color = serie,
                    linewidth = serie == t_("plot2_you", l))) +
      geom_line() +
      geom_point(size = 1.6) +
      scale_linewidth_manual(values = setNames(c(1.6, 0.8), c(TRUE, FALSE)), guide = "none") +
      scale_color_manual(values = setNames(c("#C1440E", "#B8B4AC"), c(t_("plot2_you", l), t_("plot2_nat", l)))) +
      scale_x_continuous(breaks = seq(min(df$anio), max(df$anio), by = 2)) +
      labs(x = NULL, y = t_("plot2_y", l), color = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top", panel.grid.minor = element_blank())
  })
}

shinyApp(ui, server)

