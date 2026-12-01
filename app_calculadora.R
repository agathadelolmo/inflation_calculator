# ==============================================================================
# APP.R -- Personal inflation calculator / Calculadora de inflación personal
#
# Idea: tu gasto anual -> te situamos entre los quintiles de gasto -> copiamos
# la estructura de gasto de tu quintil (mezclando los dos grupos más cercanos
# para que el resultado cambie de forma progresiva) -> la inflación real de
# cada categoría ese año, ponderada por esa estructura.
# ==============================================================================

library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)

`%||%` <- function(a, b) if (is.null(a)) b else a

# --- Enlaces (ajústalos) ------------------------------------------------------
THESIS_URL <- "https://github.com/agathadelolmo"   # TODO: enlace a tu tesis / portfolio
GITHUB_URL <- "https://github.com/agathadelolmo"

# ------------------------------------------------------------------------
# 1. Datos (CSV generados por export_calculator_data.R, carpeta data/)
#    Coerción explícita de tipos al leer, para que ningún join/filter falle
#    en silencio por un desajuste texto/número.
# ------------------------------------------------------------------------
inflacion_categoria <- read.csv("data/inflacion_categoria.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio), categoria_id = as.character(categoria_id))

cesta_media_quintil <- read.csv("data/cesta_media_quintil.csv", stringsAsFactors = FALSE) %>%
  mutate(quintil = as.integer(quintil), categoria_id = as.character(categoria_id)) %>%
  filter(!is.na(categoria_id))

umbrales_quintil <- read.csv("data/umbrales_quintil.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio), quintil = as.integer(quintil))

inflacion_nacional <- read.csv("data/inflacion_nacional.csv", stringsAsFactors = FALSE) %>%
  mutate(anio = as.integer(anio))

# Efecto de la rebaja de IVA por quintil (opcional: si falta, la "curiosidad" se oculta)
iva_quintil <- if (file.exists("data/iva_quintil.csv")) {
  read.csv("data/iva_quintil.csv", stringsAsFactors = FALSE) %>%
    mutate(anio = as.integer(anio), quintil = as.integer(quintil))
} else NULL

stopifnot(
  "inflacion_categoria está vacía" = nrow(inflacion_categoria) > 0,
  "inflacion_nacional está vacía"  = nrow(inflacion_nacional) > 0,
  "umbrales_quintil está vacía"    = nrow(umbrales_quintil) > 0
)

ANIOS <- sort(unique(inflacion_categoria$anio))

# Matriz de estructura de gasto: filas = categorías, columnas = quintiles 1..5
SHARES_MAT <- cesta_media_quintil %>%
  select(categoria_id, quintil, share_medio) %>%
  pivot_wider(names_from = quintil, values_from = share_medio, values_fill = 0) %>%
  arrange(as.integer(categoria_id))
SHARES_MAT <- {
  m <- as.matrix(SHARES_MAT[, as.character(1:5)])
  rownames(m) <- SHARES_MAT$categoria_id
  sweep(m, 2, colSums(m), "/")        # cada quintil suma 100%
}

INFL_LIST <- split(inflacion_categoria, inflacion_categoria$anio)

# ------------------------------------------------------------------------
# 2. Textos (EN / ES)
# ------------------------------------------------------------------------
TR <- list(
  title      = c(en = "Personal inflation calculator", es = "Calculadora de inflación personal"),
  gasto_lbl  = c(en = "Annual household expenditure (€)", es = "Gasto anual del hogar (€)"),
  gasto_help = c(en = "Roughly: your annual income minus what you saved that year.",
                  es = "Aproximadamente: tus ingresos anuales menos lo que ahorraste ese año."),
  anio_lbl   = c(en = "Year", es = "Año"),
  adultos_lbl= c(en = "Adults", es = "Adultos"),
  menores_lbl= c(en = "Children under 14", es = "Menores de 14"),

  r_yours    = c(en = "Your inflation in %s", es = "Tu inflación en %s"),
  r_spain    = c(en = "Spain's average inflation", es = "Inflación media en España"),
  diff_more  = c(en = "%s pp more inflation than the average", es = "%s pp más de inflación que la media"),
  diff_less  = c(en = "%s pp less inflation than the average", es = "%s pp menos de inflación que la media"),
  how_note   = c(en = "How is it calculated? We take the average spending structure of households at your spending level, apply it to your own spending, and weight each category by its real price change that year.",
                  es = "¿Cómo se calcula? Tomamos la estructura media de gasto de los hogares con tu nivel de gasto, la aplicamos a tu propio gasto y ponderamos cada categoría por su variación real de precios ese año."),

  fun_hdr    = c(en = "Fun fact", es = "Curiosidad"),
  fun_txt    = c(en = "If you had spent the same amount, you'd have saved roughly <b>€%s</b> per month in 2023 and <b>€%s</b> per month in 2024 thanks to the VAT cut on basic foods.",
                  es = "Con el mismo gasto, habrías ahorrado aproximadamente <b>%s €</b> al mes en 2023 y <b>%s €</b> al mes en 2024 gracias a la rebaja del IVA en alimentos básicos."),

  chart_ttl  = c(en = "Your inflation vs. Spain's average, %s–%s", es = "Tu inflación frente a la media de España, %s–%s"),
  s_you      = c(en = "You", es = "Tú"),
  s_spain    = c(en = "Spain (average)", es = "España (media)"),
  y_lbl      = c(en = "Inflation (%)", es = "Inflación (%)"),
  assume     = c(en = "Note: this assumes you spent the same amount (€%s per year) in every year. Real spending changes over time, so read the line as how a household spending this much would have fared.",
                  es = "Nota: se asume que gastaste lo mismo (%s € al año) en todos los años. El gasto real cambia con el tiempo, así que lee la línea como lo que habría vivido un hogar con este gasto."),
  no_data    = c(en = "No data available for this selection.", es = "No hay datos para esta selección."),

  footer     = c(en = "Made by <a href='%s' target='_blank'>Ágatha del Olmo</a>. Want to know more? <a href='%s' target='_blank'>Read my thesis</a>. Data: INE.",
                  es = "Hecho por <a href='%s' target='_blank'>Ágatha del Olmo</a>. ¿Quieres saber más? <a href='%s' target='_blank'>Lee mi tesis</a>. Datos: INE.")
)
t_ <- function(key, lang) unname(TR[[key]][lang])

fmt <- function(x, d = 2, l = "en") {
  formatC(x, format = "f", digits = d,
          big.mark = if (l == "es") "." else ",",
          decimal.mark = if (l == "es") "," else ".")
}

# ------------------------------------------------------------------------
# 3. Cálculo
# ------------------------------------------------------------------------
escala_ocde <- function(adultos, menores) 1 + max(adultos - 1, 0) * 0.7 + menores * 0.5

# Pesos (suman 1) con los que mezclar los 5 quintiles según tu posición exacta
# de gasto per cápita ese año. Cada quintil se ancla en el punto medio de su
# tramo de gasto; entre dos anclas se interpola linealmente (por eso el
# resultado cambia de forma progresiva y no a saltos).
pesos_quintil <- function(gasto_percap, anio_sel) {
  u <- umbrales_quintil %>% filter(anio == anio_sel) %>% arrange(quintil)
  if (nrow(u) < 5) return(NULL)
  m <- u$gasto_percap_max
  if (anyNA(m[1:4])) return(NULL)
  anclas <- c(m[1] / 2, (m[1] + m[2]) / 2, (m[2] + m[3]) / 2, (m[3] + m[4]) / 2, m[4] * 1.2)
  w <- numeric(5)
  if (gasto_percap <= anclas[1]) { w[1] <- 1; return(w) }
  if (gasto_percap >= anclas[5]) { w[5] <- 1; return(w) }
  i <- findInterval(gasto_percap, anclas)
  frac <- (gasto_percap - anclas[i]) / (anclas[i + 1] - anclas[i])
  w[i] <- 1 - frac
  w[i + 1] <- frac
  w
}

# Inflación del hogar en un año:
#   gasto en cada categoría = gasto mensual propio x peso de esa categoría en
#   la estructura de su quintil; inflación = sum(gasto_cat x inflación_cat) / gasto total
inflacion_hogar <- function(gasto_anual, gasto_percap, anio_sel) {
  w <- pesos_quintil(gasto_percap, anio_sel)
  d <- INFL_LIST[[as.character(anio_sel)]]
  if (is.null(w) || is.null(d)) return(NA_real_)
  shares <- as.numeric(SHARES_MAT %*% w)
  gasto_cat <- (gasto_anual / 12) * shares
  pi_c <- d$inflacion[match(rownames(SHARES_MAT), d$categoria_id)]
  ok <- !is.na(pi_c)
  if (!any(ok) || sum(gasto_cat[ok]) == 0) return(NA_real_)
  sum(gasto_cat[ok] * pi_c[ok]) / sum(gasto_cat[ok])
}

# Ahorro mensual aproximado (€) por la rebaja de IVA en un año concreto
ahorro_iva <- function(gasto_anual, gasto_percap, anio_sel) {
  if (is.null(iva_quintil)) return(NA_real_)
  w <- pesos_quintil(gasto_percap, anio_sel)
  e <- iva_quintil %>% filter(anio == anio_sel) %>% arrange(quintil) %>% pull(efecto)
  if (is.null(w) || length(e) < 5) return(NA_real_)
  (gasto_anual / 12) * sum(w * e)
}

# ------------------------------------------------------------------------
# 4. CSS (línea visual de la app de referencia)
# ------------------------------------------------------------------------
CSS <- "
  body { font-family: -apple-system, 'Segoe UI', Helvetica, Arial, sans-serif; background: #FFFFFF; }
  .app-header { background: #5F7380; color: #FFFFFF; padding: 22px 32px; margin: -15px -15px 20px -15px; }
  .app-header h2 { margin: 0; font-weight: 600; font-size: 26px; }
  .sidebar-panel { background: #F2F2F2; border-radius: 10px; padding: 20px;
                   display: flex; flex-direction: column; min-height: calc(100vh - 140px); }
  .two-col { display: grid; grid-template-columns: 1fr 1fr; gap: 10px; align-items: end; }
  @media (max-width: 520px) { .two-col { grid-template-columns: 1fr; } }
  .divider { border: none; border-top: 1px solid #D8D8D8; margin: 16px 0; }
  .stat-row { display: flex; align-items: flex-start; margin-bottom: 10px; font-size: 16px; }
  .dot { width: 13px; height: 13px; border-radius: 50%; display: inline-block; margin: 5px 10px 0 0; flex-shrink: 0; }
  .dot-terra { background: #C1440E; }
  .dot-grey { background: #9C9890; }
  .dot-up { background: #C0392B; }
  .dot-down { background: #1A7A72; }
  .how-note { font-size: 12.5px; color: #777; line-height: 1.4; }
  .fun-box { background: #FBEFE8; border-left: 4px solid #C1440E; border-radius: 10px; padding: 14px 16px; }
  .fun-title { font-weight: 700; font-size: 14px; color: #C1440E; text-transform: uppercase;
               letter-spacing: 0.06em; margin-bottom: 4px; }
  .fun-box p { margin: 0; font-size: 14.5px; line-height: 1.45; }
  #footer_ui { margin-top: auto; }
  .sidebar-footer { padding-top: 18px; font-size: 12.5px; color: #888; line-height: 1.45; }
  .sidebar-footer a { color: #777; text-decoration: underline; }
  .chart-title { font-weight: 700; font-size: 18px; color: #1A1A1A; margin-bottom: 8px; }
  .chart-note { font-size: 12.5px; color: #888; margin-top: 10px; }
"

# ------------------------------------------------------------------------
# 5. UI
# ------------------------------------------------------------------------
ui <- fluidPage(
  tags$head(tags$title("Personal inflation calculator"), tags$style(HTML(CSS))),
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
      numericInput("gasto_total", "Annual household expenditure (€)", value = 24000, min = 0, step = 500),
      uiOutput("gasto_help"),
      selectInput("anio_sel", "Year", choices = ANIOS,
                  selected = if (2023L %in% ANIOS) 2023L else max(ANIOS)),
      div(class = "two-col",
          numericInput("adultos", "Adults", value = 1, min = 1, max = 10),
          numericInput("menores", "Children under 14", value = 0, min = 0, max = 10)),
      hr(class = "divider"),
      uiOutput("resultados"),
      uiOutput("how_note"),
      hr(class = "divider"),
      uiOutput("fun_box"),
      uiOutput("footer_ui")
    ),
    mainPanel(
      width = 8,
      uiOutput("chart_title_ui"),
      plotOutput("plot_hist", height = "520px"),
      uiOutput("assume_note")
    )
  )
)

# ------------------------------------------------------------------------
# 6. Server
# ------------------------------------------------------------------------
server <- function(input, output, session) {

  lang <- reactive(input$idioma %||% "en")

  # Etiquetas de los inputs según idioma (sin reconstruir los inputs, así no se pierde lo escrito)
  observe({
    l <- lang()
    updateNumericInput(session, "gasto_total", label = t_("gasto_lbl", l))
    updateSelectInput(session, "anio_sel", label = t_("anio_lbl", l))
    updateNumericInput(session, "adultos", label = t_("adultos_lbl", l))
    updateNumericInput(session, "menores", label = t_("menores_lbl", l))
  })

  # Parámetros con "debounce": se recalcula medio segundo después de dejar de teclear
  params <- debounce(reactive({
    req(is.numeric(input$gasto_total), input$gasto_total > 0,
        input$anio_sel, is.numeric(input$adultos), is.numeric(input$menores))
    list(gasto = input$gasto_total, anio = as.integer(input$anio_sel),
         adultos = input$adultos, menores = input$menores)
  }), 500)

  calc <- reactive({
    p <- params()
    gp <- p$gasto / escala_ocde(p$adultos, p$menores) / 12
    pers <- inflacion_hogar(p$gasto, gp, p$anio)
    validate(need(!is.na(pers), t_("no_data", lang())))
    nac <- inflacion_nacional$inflacion_nacional[inflacion_nacional$anio == p$anio][1]
    list(p = p, gp = gp, pers = pers, nac = nac)
  })

  serie <- reactive({
    cc <- calc()
    tibble(anio = ANIOS) %>%
      mutate(tu = sapply(anio, function(a) inflacion_hogar(cc$p$gasto, cc$gp, a))) %>%
      left_join(inflacion_nacional, by = "anio")
  })

  # --- Textos ---
  output$titulo_ui <- renderUI(h2(t_("title", lang())))
  output$gasto_help <- renderUI(helpText(t_("gasto_help", lang())))
  output$how_note <- renderUI(div(class = "how-note", t_("how_note", lang())))

  output$resultados <- renderUI({
    cc <- calc(); l <- lang()
    diff <- (cc$pers - cc$nac) * 100
    diff_txt <- sprintf(t_(if (diff >= 0) "diff_more" else "diff_less", l), fmt(abs(diff), 2, l))
    tagList(
      div(class = "stat-row", span(class = "dot dot-terra"),
          span(HTML(sprintf("%s: <b>%s%%</b>", sprintf(t_("r_yours", l), cc$p$anio), fmt(cc$pers * 100, 2, l))))),
      div(class = "stat-row", span(class = "dot dot-grey"),
          span(HTML(sprintf("%s: <b>%s%%</b>", t_("r_spain", l), fmt(cc$nac * 100, 2, l))))),
      div(class = "stat-row", span(class = paste("dot", if (diff >= 0) "dot-up" else "dot-down")),
          span(diff_txt))
    )
  })

  output$fun_box <- renderUI({
    if (is.null(iva_quintil)) return(NULL)
    cc <- calc(); l <- lang()
    ah <- sapply(c(2023L, 2024L), function(a) ahorro_iva(cc$p$gasto, cc$gp, a))
    if (anyNA(ah)) return(NULL)
    div(class = "fun-box",
        div(class = "fun-title", t_("fun_hdr", l)),
        p(HTML(sprintf(t_("fun_txt", l), fmt(ah[1], 1, l), fmt(ah[2], 1, l)))))
  })

  output$footer_ui <- renderUI(
    div(class = "sidebar-footer", HTML(sprintf(t_("footer", lang()), GITHUB_URL, THESIS_URL)))
  )

  output$chart_title_ui <- renderUI(
    div(class = "chart-title", sprintf(t_("chart_ttl", lang()), min(ANIOS), max(ANIOS)))
  )
  output$assume_note <- renderUI({
    cc <- calc(); l <- lang()
    div(class = "chart-note", sprintf(t_("assume", l), fmt(cc$p$gasto, 0, l)))
  })

  # --- Gráfico histórico: tú (mismo gasto todos los años) vs. media de España ---
  output$plot_hist <- renderPlot({
    cc <- calc(); l <- lang(); s <- serie()
    lab_you <- t_("s_you", l); lab_nat <- t_("s_spain", l)

    df <- s %>%
      pivot_longer(c(tu, inflacion_nacional), names_to = "serie", values_to = "inflacion") %>%
      mutate(serie = factor(ifelse(serie == "tu", lab_you, lab_nat), levels = c(lab_you, lab_nat)))
    sel <- df %>% filter(anio == cc$p$anio)

    ggplot(df, aes(x = anio, y = inflacion * 100, color = serie, linewidth = serie)) +
      geom_vline(xintercept = cc$p$anio, linetype = "dashed", color = "#CFCFCF") +
      geom_line() +
      geom_point(size = 1.6) +
      geom_point(data = sel, size = 3.8) +
      scale_color_manual(values = setNames(c("#C1440E", "#9C9890"), c(lab_you, lab_nat))) +
      scale_linewidth_manual(values = setNames(c(1.6, 0.9), c(lab_you, lab_nat)), guide = "none") +
      scale_x_continuous(breaks = seq(min(ANIOS), max(ANIOS), by = 2)) +
      scale_y_continuous(labels = function(x) fmt(x, 1, l)) +
      labs(x = NULL, y = t_("y_lbl", l), color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top", panel.grid.minor = element_blank())
  })
}

shinyApp(ui, server)
