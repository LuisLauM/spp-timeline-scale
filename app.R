library(shiny)
library(ggplot2)
library(colourpicker)
library(shinyWidgets)

etiquetas <- setNames(
  1:7,
  c("Días", "Semanas", "Meses", "Años", "Décadas", "Siglos", "Milenios")
)

# Paletas disponibles: cada una recibe n y devuelve n colores
ampliar <- function(cols, n) {
  if (n <= length(cols)) cols[seq_len(n)] else colorRampPalette(cols)(n)
}

# Paletas HCL (incluidas en R): generan cualquier número de colores
nombres_hcl <- c(
  "Dark 3", "Set 2", "Set 3", "Warm", "Cold", "Harmonic", "Dynamic",
  "Viridis", "Plasma", "Inferno", "Batlow", "Hawaii", "Sunset", "Temps",
  "Zissou 1", "Roma", "Spectral"
)

paletas_hcl <- lapply(
  setNames(nombres_hcl, nombres_hcl),
  function(p) {
    force(p)
    function(n) hcl.colors(n, p)
  }
)

paletas <- c(
  list(
    "ggplot2 (original)" = function(n) scales::hue_pal()(n),
    # 26 y 36 colores distintos; si hicieran falta más, se interpolan
    "Alphabet"     = function(n) ampliar(unname(palette.colors(palette = "Alphabet")), n),
    "Polychrome 36" = function(n) ampliar(unname(palette.colors(palette = "Polychrome 36")), n)
  ),
  paletas_hcl
)

# Lectura de datos ------------------------------------------------------------

txt2num <- function(x) {
  x <- tolower(gsub("[[:blank:]]", "", x))

  if (!grepl("^[0-9]+(\\.[0-9]+)?[a-z]+$", x)) {
    stop(sprintf("El valor '%s' no es válido. Usa un número y un sufijo, p. ej. '6me'.", x))
  }

  val  <- as.numeric(sub("[a-z]+$", "", x))
  what <- sub("^[0-9.]+", "", x)

  maximos <- c(di = 7, se = 4, me = 12, an = 10, de = 10, si = 10, mi = 10)

  if (!what %in% names(maximos)) stop(sprintf("No se reconoce el sufijo '%s'.", what))
  if (val > maximos[[what]]) stop(sprintf("El valor '%s' excede el límite de su tipo.", x))

  match(what, names(maximos)) + val / maximos[[what]]
}

leer_especies <- function(texto) {
  items <- trimws(unlist(strsplit(texto, "[,\n]+")))
  items <- items[nzchar(items)]
  if (length(items) == 0) stop("Escribe al menos una especie.")

  filas <- lapply(items, function(item) {
    partes <- trimws(unlist(strsplit(item, "--")))
    if (length(partes) != 3 || !nzchar(partes[1])) {
      stop(sprintf("Revisa '%s'. El formato es Nombre--mínimo--máximo.", item))
    }
    data.frame(name = partes[1], min = txt2num(partes[2]), max = txt2num(partes[3]))
  })

  df <- do.call(rbind, filas)
  if (anyDuplicated(df$name)) stop("Hay nombres de especies repetidos.")
  df
}

# Interfaz --------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Escalas de tiempo por especie"),
  sidebarLayout(
    sidebarPanel(
      textAreaInput(
        "especies", "Especies", rows = 5, width = "100%",
        value = "Anchoveta--6me--1.5an,\nLobos marinos--3an--1de,\nBonito--8me--2an"
      ),
      helpText("Formato: Nombre--mínimo--máximo, separados por comas o líneas.",
               "Sufijos: di, se, me, an, de, si, mi."),
      sliderTextInput(
        "rango", "Rango de la escala de tiempo",
        choices = names(etiquetas),
        selected = c("Días", "Décadas"),
        grid = TRUE, force_edges = TRUE
      ),
      selectInput("paleta", "Paleta de colores",
                  choices = c(names(paletas), "Personalizada")),
      conditionalPanel("input.paleta == 'Personalizada'", uiOutput("selectores"))
    ),
    mainPanel(
      plotOutput("grafico", height = "450px")
    )
  )
)

# Servidor --------------------------------------------------------------------

server <- function(input, output, session) {

  texto <- debounce(reactive(input$especies), 600)

  datos <- reactive({
    res <- tryCatch(leer_especies(texto()), error = function(e) e)
    validate(need(!inherits(res, "error"), if (inherits(res, "error")) conditionMessage(res)))
    res
  })

  # Un selector de color por especie (conserva los colores ya elegidos)
  output$selectores <- renderUI({
    nombres <- sort(datos()$name)
    base <- scales::hue_pal()(length(nombres))

    lapply(seq_along(nombres), function(i) {
      id <- paste0("color_", make.names(nombres[i]))
      actual <- isolate(input[[id]])
      colourInput(id, nombres[i], value = if (is.null(actual)) base[i] else actual)
    })
  })
  outputOptions(output, "selectores", suspendWhenHidden = FALSE)

  colores <- reactive({
    nombres <- sort(datos()$name)

    if (input$paleta != "Personalizada") {
      return(setNames(paletas[[input$paleta]](length(nombres)), nombres))
    }

    base <- scales::hue_pal()(length(nombres))
    elegidos <- vapply(seq_along(nombres), function(i) {
      valor <- input[[paste0("color_", make.names(nombres[i]))]]
      if (is.null(valor)) base[i] else valor
    }, character(1))

    setNames(elegidos, nombres)
  })

  output$grafico <- renderPlot({
    # Posición numérica de las palabras elegidas, con un margen a la derecha
    # (Décadas -> 5.5, como en el script original)
    limites <- unname(etiquetas[input$rango])
    limites[2] <- if (limites[2] == 7) 8 else limites[2] + 0.5

    ggplot(datos()) +
      geom_segment(
        aes(x = min, xend = max, y = name, yend = name, color = name),
        linewidth = 1.5
      ) +
      scale_x_continuous(
        name = NULL,
        breaks = unname(etiquetas),
        labels = names(etiquetas),
        minor_breaks = NULL
      ) +
      scale_color_manual(values = colores()) +
      # coord_cartesian recorta la vista sin eliminar las líneas fuera del rango
      coord_cartesian(xlim = limites) +
      theme_bw(base_size = 15) +
      labs(y = NULL) +
      guides(color = "none")
  }, res = 96)
}

shinyApp(ui, server)
