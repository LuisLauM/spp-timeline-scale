# =============================================================================
# ESCALAS DE TIEMPO POR ESPECIE - Aplicación Shiny
# =============================================================================

library(shiny)
library(shinyWidgets)
library(colourpicker)
library(systemfonts)
library(ragg)
library(svglite)

options(shiny.useragg = TRUE)


# 1. CONFIGURACIÓN ------------------------------------------------------------

etiquetas <- setNames(
  1:7,
  c("Días", "Semanas", "Meses", "Años", "Décadas", "Siglos", "Milenios")
)

fuentes <- c(
  "DejaVu Sans", "DejaVu Serif", "DejaVu Sans Mono", "Lato", "Noto Sans",
  "Noto Serif", "EB Garamond", "Carlito", "Caladea"
)


# 2. PALETAS DE COLORES -------------------------------------------------------

hcl <- function(p) {
  force(p)
  function(n) hcl.colors(n, p)
}

cualitativa <- function(p) {
  force(p)
  function(n) {
    cols <- unname(palette.colors(palette = p))
    if (n <= length(cols)) cols[seq_len(n)] else colorRampPalette(cols)(n)
  }
}

paletas <- list(
  "Rainbow (original)" = rainbow,
  "Alphabet" = cualitativa("Alphabet"),
  "Polychrome 36" = cualitativa("Polychrome 36"),
  "Dark 3" = hcl("Dark 3"),
  "Set 3" = hcl("Set 3"),
  "Warm" = hcl("Warm"),
  "Cold" = hcl("Cold"),
  "Viridis" = hcl("Viridis"),
  "Plasma" = hcl("Plasma"),
  "Batlow" = hcl("Batlow")
)


# 3. CONVERSIÓN DE UNIDADES ---------------------------------------------------

txt2num <- function(x) {
  x <- tolower(gsub("[[:blank:]]", "", x))

  if (!grepl("^[0-9]+(\\.[0-9]+)?[[:alpha:]]+$", x)) {
    stop(sprintf("El valor '%s' no es válido. Usa un número y un sufijo, p. ej. 6me.", x))
  }

  val <- as.numeric(sub("[[:alpha:]]+$", "", x))
  what <- sub("^[0-9.]+", "", x)
  maximos <- c(di = 7, se = 4, me = 12, an = 10, de = 10, si = 10, mi = 10)

  if (!what %in% names(maximos)) stop(sprintf("No se reconoce el sufijo '%s'.", what))
  if (val <= 0) stop("El valor debe ser mayor que cero.")
  if (val > maximos[[what]]) stop("El valor indicado excede al límite de su tipo.")

  match(what, names(maximos)) + (val - 1) / (maximos[[what]] - 1)
}


# 4. LECTURA DE ESPECIES ------------------------------------------------------

leer_especies <- function(texto) {
  items <- trimws(unlist(strsplit(texto, "[,\n]+")))
  items <- items[nzchar(items)]

  if (length(items) == 0) stop("Debes introducir al menos una especie.")

  filas <- lapply(items, function(x) {
    partes <- trimws(strsplit(x, "--", fixed = TRUE)[[1]])

    if (length(partes) != 3 || !nzchar(partes[1])) {
      stop(sprintf("Formato incorrecto en '%s'. Utiliza Nombre--mínimo--máximo.", x))
    }

    minimo <- txt2num(partes[2])
    maximo <- txt2num(partes[3])

    if (minimo > maximo) {
      stop(sprintf("El mínimo de '%s' es mayor que su máximo.", partes[1]))
    }

    data.frame(name = partes[1], min = minimo, max = maximo)
  })

  df <- do.call(rbind, filas)
  if (anyDuplicated(df$name)) stop("Hay nombres de especies repetidos.")
  df
}


# 5. GRILLA DE REFERENCIA -----------------------------------------------------

grilla <- list(
  at = c(
    seq(1, 2, length.out = 7)[-7],
    seq(2, 3, length.out = 4)[-4],
    seq(3, 4, length.out = 12)[-12],
    seq(4, 5, length.out = 10)[-10],
    seq(5, 6, length.out = 10)[-10],
    seq(6, 7, length.out = 10)[-10]
  ),
  lab = c(1:6, 1:3, 1:11, 1:9, 1:9, 1:9)
)

# Opciones del deslizador de rango: "1 día", "2 días", ..., "10 milenios"
opciones_at <- c(grilla$at, seq(7, 8, length.out = 10))
numeros <- c(grilla$lab, 1:10)
veces <- c(6, 3, 11, 9, 9, 9, 10)

singular <- rep(c("día", "semana", "mes", "año", "década", "siglo", "milenio"), veces)
plural <- rep(c("días", "semanas", "meses", "años", "décadas", "siglos", "milenios"), veces)
opciones <- paste(numeros, ifelse(numeros == 1, singular, plural))


# 6. FUNCIÓN DE DIBUJO --------------------------------------------------------

dibujar <- function(df, xlim, colores, ancho, fuente, margen_izq) {
  n <- nrow(df)

  par(mar = c(4, margen_izq, 1, 1), family = fuente)

  plot(
    1, 1, type = "n", axes = FALSE, xlab = NA, ylab = NA,
    xlim = xlim, ylim = c(n + 0.5, 0.5)
  )

  abline(h = seq_len(n), v = grilla$at, col = "gray90", lty = "dashed", lwd = .5)

  segments(df$min, seq_len(n), df$max, seq_len(n), col = colores, lwd = ancho)

  axis(side = 2, at = seq_len(n), labels = df$name, las = 1)

  axis(
    side = 1, at = grilla$at, labels = grilla$lab,
    cex.axis = 0.75, padj = .5, hadj = 1, las = 2
  )

  axis(
    side = 1, line = 2, at = 2:10, labels = NA, tcl = -2, lwd = 0,
    lwd.ticks = 1, col = "gray20", lty = "dotted"
  )

  # Cada palabra se centra en la parte visible de su categoría
  ini <- pmax(1:7, xlim[1])
  fin <- pmin(2:8, xlim[2])
  visible <- fin > ini

  axis(
    1, at = ((ini + fin) / 2)[visible], labels = names(etiquetas)[visible],
    line = 1, tick = FALSE
  )

  box()
}


# 7. INTERFAZ -----------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Escalas de tiempo por especie"),

  tabsetPanel(

    # EDITAR FIGURA -----------------------------------------------------------
    tabPanel(
      "Editar figura",
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Especies"),
          textAreaInput(
            "especies", label = NULL, rows = 5, width = "100%",
            value = paste(
              "Anchoveta--6me--1.5an,",
              "Lobos marinos--3an--1de,",
              "Bonito--8me--10an",
              sep = "\n"
            )
          ),
          helpText(
            "Formato: Nombre--mínimo--máximo.",
            "Sufijos: di, se, me, an, de, si, mi."
          ),
          sliderTextInput(
            "rango", "Rango de la escala de tiempo",
            choices = opciones, selected = c("1 día", "1 siglo"),
            grid = FALSE, force_edges = TRUE, width = "100%"
          ),
          sliderInput("grosor", "Ancho de línea", min = 1, max = 20, value = 3, step = 1),
          selectInput("fuente", "Familia tipográfica", choices = fuentes),
          uiOutput("aviso_fuente"),
          selectInput(
            "paleta", "Paleta de colores",
            choices = c(names(paletas), "Personalizada")
          ),
          conditionalPanel(
            condition = "input.paleta == 'Personalizada'",
            tags$hr(),
            h5("Colores por especie"),
            helpText("Selecciona individualmente el color de cada segmento."),
            uiOutput("selectores")
          )
        ),
        mainPanel(
          width = 8,
          # h4("Vista previa"),
          plotOutput("grafico", height = "600px")
        )
      )
    ),

    # GUARDAR FIGURA ----------------------------------------------------------
    tabPanel(
      "Guardar figura",
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Configuración de exportación"),
          textInput("nombre", "Nombre del archivo", value = "escalas_tiempo"),
          selectInput(
            "formato", "Formato de salida",
            choices = c("PNG" = "png", "JPEG" = "jpg", "SVG" = "svg")
          ),
          tags$hr(),
          numericInput("ancho", "Ancho (pulgadas)", value = 7, min = 1, max = 30, step = 0.5),
          numericInput("alto", "Alto (pulgadas)", value = 4.5, min = 1, max = 30, step = 0.5),
          sliderInput(
            "margen_izq", "Espacio del lado izquierdo (líneas)",
            min = 2, max = 25, value = 8, step = 1
          ),
          textInput("resolucion", "Resolución", value = "600 dpi", width = "100%") |>
            tagAppendAttributes(disabled = "disabled", .cssSelector = "input"),
          helpText(
            "PNG y JPEG: 600 dpi.",
            "SVG: formato vectorial, independiente de la resolución."
          ),
          downloadButton(
            "descargar", "Descargar figura",
            class = "btn-primary btn-lg", style = "width: 100%;"
          )
        ),
        mainPanel(
          width = 8,
          # h4("Vista previa"),
          plotOutput("grafico_exportacion", height = "600px")
        )
      )
    )
  )
)


# 8. SERVIDOR -----------------------------------------------------------------

server <- function(input, output, session) {

  texto <- debounce(reactive(input$especies), millis = 500)

  datos <- reactive({
    res <- tryCatch(leer_especies(texto()), error = function(e) e)
    validate(need(!inherits(res, "error"),
                  if (inherits(res, "error")) conditionMessage(res)))
    res
  })

  limites <- reactive({
    req(input$rango)
    x <- opciones_at[match(input$rango, opciones)]
    validate(need(x[1] < x[2], "Elige dos valores distintos."))
    x
  })

  output$aviso_fuente <- renderUI({
    req(input$fuente)
    if (!input$fuente %in% system_fonts()$family) {
      helpText(
        style = "color: #b45f06;",
        sprintf("La fuente '%s' no está instalada. Se utilizará una alternativa.",
                input$fuente)
      )
    }
  })

  id_color <- function(i, nombre) paste0("color_", i, "_", make.names(nombre))

  output$selectores <- renderUI({
    nombres <- datos()$name
    base <- rainbow(length(nombres))

    lapply(seq_along(nombres), function(i) {
      id <- id_color(i, nombres[i])
      actual <- isolate(input[[id]])
      colourInput(
        id, label = nombres[i],
        value = if (is.null(actual)) base[i] else actual,
        showColour = "both", palette = "limited", width = "100%"
      )
    })
  })
  outputOptions(output, "selectores", suspendWhenHidden = FALSE)

  colores <- reactive({
    df <- datos()
    n <- nrow(df)
    req(input$paleta)

    if (input$paleta != "Personalizada") return(paletas[[input$paleta]](n))

    base <- rainbow(n)
    vapply(seq_len(n), function(i) {
      valor <- input[[id_color(i, df$name[i])]]
      if (is.null(valor)) base[i] else valor
    }, character(1))
  })

  figura <- function() {
    req(input$grosor, input$fuente, input$margen_izq)
    dibujar(datos(), limites(), colores(), input$grosor, input$fuente, input$margen_izq)
  }

  output$grafico <- renderPlot(figura(), res = 96)
  output$grafico_exportacion <- renderPlot(figura(), res = 96)

  output$descargar <- downloadHandler(
    filename = function() {
      nombre <- trimws(input$nombre)
      if (!nzchar(nombre)) nombre <- "escalas_tiempo"
      nombre <- gsub("[^[:alnum:]_-]+", "_", nombre)
      paste0(nombre, ".", input$formato)
    },
    contentType = "application/octet-stream",
    content = function(file) {
      w <- input$ancho
      h <- input$alto
      medidas <- c(w, h)

      if (length(medidas) != 2 || !all(is.finite(medidas)) ||
          any(medidas <= 0) || any(medidas > 30)) {
        stop("Las dimensiones deben estar entre 0 y 30 pulgadas.")
      }

      switch(
        input$formato,
        png = agg_png(file, width = w, height = h, units = "in",
                      res = 600, background = "white"),
        jpg = agg_jpeg(file, width = w, height = h, units = "in",
                       res = 600, background = "white", quality = 100),
        svg = svglite(file, width = w, height = h, bg = "white"),
        stop("Formato de archivo no reconocido.")
      )

      # Cierra el dispositivo al terminar, incluso si ocurre un error
      on.exit(dev.off(), add = TRUE)
      figura()
    }
  )
}


# 9. EJECUTAR -----------------------------------------------------------------

shinyApp(ui = ui, server = server)
