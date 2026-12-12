ClassPanelGraph <- function(var, data, cluster_hier) {
  # Función que permite la creación del Class Panel Graph con todos los gráficos correspondiente el tipo de variable
  if (is.numeric(data[,var])){
    plot <- ggplot(data = data, aes(x = data[, var])) +
      geom_histogram(fill = "gray", color = "black") +
      facet_grid(get(cluster_hier) ~ .) + ylab("") + xlab(var)
  } else {
    plot <- ggplot(data = data, aes(x = data[, var])) +
      geom_bar(fill = "gray", color = "black") +
      facet_grid(get(cluster_hier) ~ .) + ylab( "") + xlab(var) + 
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }
  return(plot)
}

assign_color_numeric <- function(value, min, tall1, tall2, max, type) {
  if (type == "groc") {
    return("yellow")
  } else if (type == "vermell_tall1_verd_tall2") {
    if (value < tall1) {
      return("red")
    } else if (value >= tall1 & value < tall2) {
      return("yellow")
    } else {
      return("green")
    }
  } else if (type == "verd_tall1_vermell_tall2") {
    if (value < tall1) {
      return("green")
    } else if (value >= tall1 & value < tall2) {
      return("yellow")
    } else {
      return("red")
    }
  }
}

get_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

cv <- function(x, na.rm = TRUE) {
  sd(x, na.rm = na.rm) / mean(x, na.rm = na.rm)
}

gestionar_colores_clusters <- function(
    datos,
    varNum,
    varCat,
    vermell2verd = c("Review.Rating", "Previous.Purchases")
) {
  
  if (!"cluster" %in% names(datos)) {
    stop("El data.frame 'datos' debe contener una columna llamada 'cluster'.")
  }
  
  # ----------------------------------------------------------
  # Preparación inicial numericas
  # ----------------------------------------------------------
  verd2vermell <- setdiff(varNum, vermell2verd)
  
  df_clustered <- datos %>%
    group_by(cluster) %>%
    summarise(across(all_of(varNum), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
    data.frame()
  
  datos_modelo <- df_clustered %>%
    pivot_longer(!cluster, names_to = "variable", values_to = "sum") %>%
    data.frame()
  
  numeric_config <- lapply(varNum, function(var) {
    vals <- datos[[var]]
    vals <- vals[!is.na(vals)]
    
    min_val <- min(vals)
    max_val <- max(vals)
    
    q1 <- as.numeric(quantile(vals, 0.33, na.rm = TRUE))
    q2 <- as.numeric(quantile(vals, 0.66, na.rm = TRUE))
    
    if (q1 <= min_val) q1 <- min_val + (max_val - min_val) / 3
    if (q2 <= q1) q2 <- min_val + 2 * (max_val - min_val) / 3
    if (q2 >= max_val) q2 <- min_val + 2 * (max_val - min_val) / 3
    
    direccion <- if (var %in% verd2vermell) 1 else -1
    
    list(
      variable = var,
      min = min_val,
      max = max_val,
      cut1 = q1,
      cut2 = q2,
      direccion = direccion
    )
  })
  names(numeric_config) <- varNum
  
  # ----------------------------------------------------------
  # Preparación inicial categóricas
  # ----------------------------------------------------------
  cat_config <- lapply(varCat, function(vC) {
    mods <- sort(unique(as.character(datos[[vC]])))
    colors <- rep("yellow", length(mods))
    names(colors) <- mods
    colors
  })
  names(cat_config) <- varCat
  
  # ----------------------------------------------------------
  # Función para construir varNumColor
  # ----------------------------------------------------------
  build_varNumColor <- function(config_list) {
    listaDatos <- list()
    
    for (var in varNum) {
      cfg <- config_list[[var]]
      
      subtabla <- datos_modelo[datos_modelo$variable == var, c("cluster", "variable", "sum")]
      subtabla$direccion <- cfg$direccion
      
      subtabla$grupo <- dplyr::case_when(
        subtabla$sum <= cfg$cut1 ~ "1",
        subtabla$sum <= cfg$cut2 ~ "2",
        TRUE ~ "3"
      )
      
      subtabla$color <- ifelse(
        subtabla$direccion == -1,
        ifelse(subtabla$grupo == "1", "red",
               ifelse(subtabla$grupo == "2", "yellow", "green")),
        ifelse(subtabla$grupo == "1", "green",
               ifelse(subtabla$grupo == "2", "yellow", "red"))
      )
      
      subtabla <- subtabla[, c("cluster", "variable", "color")]
      listaDatos[[var]] <- subtabla
    }
    
    bind_rows(listaDatos)
  }
  
  # ----------------------------------------------------------
  # Función para construir tabla plana de config categórica
  # ----------------------------------------------------------
  build_dfCate <- function(cat_config) {
    bind_rows(lapply(names(cat_config), function(v) {
      data.frame(
        variables = v,
        modalidades = names(cat_config[[v]]),
        color = unname(cat_config[[v]]),
        stringsAsFactors = FALSE
      )
    }))
  }
  
  # ----------------------------------------------------------
  # Función para construir varCatColor
  # ----------------------------------------------------------
  build_varCatColor <- function(cat_config) {
    dfCate <- build_dfCate(cat_config)
    dfCate$id <- paste0(dfCate$variables, "_", dfCate$modalidades)
    
    df_moda <- datos %>%
      select(cluster, all_of(varCat)) %>%
      pivot_longer(cols = -cluster, names_to = "variable", values_to = "valor") %>%
      mutate(valor = as.character(valor)) %>%
      group_by(cluster, variable) %>%
      summarise(moda = get_mode(valor), .groups = "drop") %>%
      data.frame()
    
    df_moda$id <- paste0(df_moda$variable, "_", df_moda$moda)
    
    m <- match(df_moda$id, dfCate$id)
    df_moda$color <- dfCate[m, "color"]
    
    df_moda %>%
      select(cluster, variable, color) %>%
      data.frame()
  }
  
  # ----------------------------------------------------------
  # UI
  # ----------------------------------------------------------
  ui <- fluidPage(
    tags$head(
      tags$style(HTML("
        .palette-bar {
          height: 28px;
          border-radius: 8px;
          border: 1px solid #999;
          background: linear-gradient(to right, #2e7d32 0%, #fdd835 50%, #c62828 100%);
          margin-bottom: 10px;
        }
        .palette-bar-reversed {
          height: 28px;
          border-radius: 8px;
          border: 1px solid #999;
          background: linear-gradient(to right, #c62828 0%, #fdd835 50%, #2e7d32 100%);
          margin-bottom: 10px;
        }
        .small-note {
          font-size: 12px;
          color: #666;
        }
        .color-box {
          width: 100%;
          height: 38px;
          border-radius: 8px;
          border: 1px solid #999;
          display: flex;
          align-items: center;
          justify-content: center;
          font-weight: bold;
          color: #222;
          margin-top: 24px;
        }
        .mod-card {
          border: 1px solid #e0e0e0;
          border-radius: 10px;
          padding: 12px;
          margin-bottom: 12px;
          background-color: #fafafa;
        }
        .mod-title {
          font-weight: 600;
          margin-bottom: 6px;
        }
      "))
    ),
    
    titlePanel("Gestión de colores por clusters"),
    
    tabsetPanel(
      tabPanel(
        "Variables numéricas",
        br(),
        fluidRow(
          column(
            4,
            selectInput(
              "num_var_selected",
              "Selecciona una variable numérica",
              choices = varNum,
              selected = varNum[1]
            )
          )
        ),
        fluidRow(
          column(
            8,
            uiOutput("palette_ui")
          ),
          column(
            4,
            br(),
            actionButton("invert_direction", "Cambiar dirección de colores", class = "btn-warning")
          )
        ),
        fluidRow(
          column(
            12,
            uiOutput("slider_ui")
          )
        ),
        br(),
        fluidRow(
          column(
            12,
            h4("Configuración actual de la variable"),
            tableOutput("num_config_table")
          )
        ),
        br(),
        fluidRow(
          column(
            12,
            h4("Vista previa por cluster"),
            DTOutput("num_preview")
          )
        ),
        br(),
        fluidRow(
          column(
            12,
            h4("Resumen de configuración de todas las variables numéricas"),
            DTOutput("num_all_config")
          )
        )
      ),
      
      tabPanel(
        "Variables categóricas",
        br(),
        fluidRow(
          column(
            4,
            selectInput(
              "cat_var_selected",
              "Selecciona una variable categórica",
              choices = varCat,
              selected = varCat[1]
            )
          )
        ),
        fluidRow(
          column(
            12,
            h4("Asignación visual de colores por modalidad"),
            uiOutput("cat_modalities_ui")
          )
        ),
        br(),
        fluidRow(
          column(
            12,
            h4("Resumen de la variable categórica seleccionada"),
            DTOutput("cat_summary_table")
          )
        )
      ),
      
      tabPanel(
        "Resultados",
        br(),
        actionButton("generar", "Generar dfColor", class = "btn-primary"),
        br(), br(),
        DTOutput("tabla_final"),
        br(),
        actionButton("finalizar", "Cerrar app y devolver objeto a R", class = "btn-success")
      )
    )
  )
  
  # ----------------------------------------------------------
  # Server
  # ----------------------------------------------------------
  server <- function(input, output, session) {
    
    rv <- reactiveValues(
      numeric_config = numeric_config,
      cat_config = cat_config,
      dfColor = NULL,
      varNumColor = build_varNumColor(numeric_config),
      varCatColor = NULL,
      color_mapping_cat = NULL
    )
    
    # --------------------------------------------------------
    # UI dinámica numérica - paleta
    # --------------------------------------------------------
    output$palette_ui <- renderUI({
      req(input$num_var_selected)
      cfg <- rv$numeric_config[[input$num_var_selected]]
      
      if (cfg$direccion == 1) {
        tagList(
          div(class = "palette-bar"),
          div(class = "small-note", "Dirección actual: verde → amarillo → rojo")
        )
      } else {
        tagList(
          div(class = "palette-bar-reversed"),
          div(class = "small-note", "Dirección actual: rojo → amarillo → verde")
        )
      }
    })
    
    # --------------------------------------------------------
    # UI dinámica numérica - slider
    # --------------------------------------------------------
    output$slider_ui <- renderUI({
      req(input$num_var_selected)
      cfg <- rv$numeric_config[[input$num_var_selected]]
      
      paso <- (cfg$max - cfg$min) / 200
      if (paso <= 0 || is.na(paso)) paso <- 1
      
      sliderInput(
        "cuts_slider",
        label = paste("Define los 2 cortes para:", input$num_var_selected),
        min = cfg$min,
        max = cfg$max,
        value = c(cfg$cut1, cfg$cut2),
        step = paso
      )
    })
    
    observeEvent(input$cuts_slider, {
      req(input$num_var_selected)
      vals <- input$cuts_slider
      req(length(vals) == 2)
      
      rv$numeric_config[[input$num_var_selected]]$cut1 <- vals[1]
      rv$numeric_config[[input$num_var_selected]]$cut2 <- vals[2]
      rv$varNumColor <- build_varNumColor(rv$numeric_config)
    }, ignoreInit = TRUE)
    
    observeEvent(input$invert_direction, {
      req(input$num_var_selected)
      current_dir <- rv$numeric_config[[input$num_var_selected]]$direccion
      rv$numeric_config[[input$num_var_selected]]$direccion <- current_dir * (-1)
      rv$varNumColor <- build_varNumColor(rv$numeric_config)
    })
    
    output$num_config_table <- renderTable({
      req(input$num_var_selected)
      cfg <- rv$numeric_config[[input$num_var_selected]]
      
      data.frame(
        variable = cfg$variable,
        min = round(cfg$min, 4),
        cut1 = round(cfg$cut1, 4),
        cut2 = round(cfg$cut2, 4),
        max = round(cfg$max, 4),
        direccion = ifelse(cfg$direccion == 1,
                           "verde -> amarillo -> rojo",
                           "rojo -> amarillo -> verde")
      )
    }, striped = TRUE, bordered = TRUE, spacing = "m")
    
    output$num_preview <- renderDT({
      req(input$num_var_selected)
      tmp <- rv$varNumColor %>%
        filter(variable == input$num_var_selected)
      
      datatable(
        tmp,
        options = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      )
    })
    
    output$num_all_config <- renderDT({
      conf_df <- bind_rows(lapply(rv$numeric_config, function(cfg) {
        data.frame(
          variable = cfg$variable,
          min = cfg$min,
          cut1 = cfg$cut1,
          cut2 = cfg$cut2,
          max = cfg$max,
          direccion = ifelse(cfg$direccion == 1,
                             "verde -> amarillo -> rojo",
                             "rojo -> amarillo -> verde")
        )
      }))
      
      datatable(
        conf_df,
        options = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      )
    })
    
    # --------------------------------------------------------
    # UI dinámica categórica
    # --------------------------------------------------------
    color_to_hex <- function(col) {
      switch(
        col,
        "green" = "#81c784",
        "yellow" = "#fff176",
        "red" = "#ef9a9a",
        "lilac" = "#ce93d8",
        "#eeeeee"
      )
    }
    
    output$cat_modalities_ui <- renderUI({
      req(input$cat_var_selected)
      
      mods <- names(rv$cat_config[[input$cat_var_selected]])
      cols <- unname(rv$cat_config[[input$cat_var_selected]])
      
      tagList(
        lapply(seq_along(mods), function(i) {
          mod <- mods[i]
          col_actual <- cols[i]
          input_id <- paste0(
            "cat_color__",
            gsub("[^a-zA-Z0-9]", "_", input$cat_var_selected),
            "__",
            gsub("[^a-zA-Z0-9]", "_", mod)
          )
          
          fluidRow(
            class = "mod-card",
            column(
              4,
              div(class = "mod-title", mod)
            ),
            column(
              4,
              div(
                class = "color-box",
                style = paste0("background-color:", color_to_hex(col_actual), ";"),
                col_actual
              )
            ),
            column(
              4,
              selectInput(
                inputId = input_id,
                label = "Sustituir color",
                choices = c("green", "yellow", "red", "lilac"),
                selected = col_actual,
                width = "100%"
              )
            )
          )
        })
      )
    })
    
    # Observers dinámicos para guardar cambios categóricos
    observe({
      req(input$cat_var_selected)
      
      mods <- names(rv$cat_config[[input$cat_var_selected]])
      
      lapply(mods, function(mod) {
        local({
          mod_local <- mod
          var_local <- input$cat_var_selected
          input_id <- paste0(
            "cat_color__",
            gsub("[^a-zA-Z0-9]", "_", var_local),
            "__",
            gsub("[^a-zA-Z0-9]", "_", mod_local)
          )
          
          observeEvent(input[[input_id]], {
            rv$cat_config[[var_local]][mod_local] <- input[[input_id]]
          }, ignoreInit = TRUE)
        })
      })
    })
    
    output$cat_summary_table <- renderDT({
      req(input$cat_var_selected)
      
      tmp <- data.frame(
        variable = input$cat_var_selected,
        modalidad = names(rv$cat_config[[input$cat_var_selected]]),
        color = unname(rv$cat_config[[input$cat_var_selected]]),
        stringsAsFactors = FALSE
      )
      
      datatable(
        tmp,
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })
    
    # --------------------------------------------------------
    # Generar resultado final
    # --------------------------------------------------------
    observeEvent(input$generar, {
      varNumColor <- build_varNumColor(rv$numeric_config)
      varCatColor <- build_varCatColor(rv$cat_config)
      
      dfColor <- rbind(varNumColor, varCatColor)
      
      rv$dfColor <- dfColor
      rv$varNumColor <- varNumColor
      rv$varCatColor <- varCatColor
      rv$color_mapping_cat <- rv$cat_config
    })
    
    output$tabla_final <- renderDT({
      req(rv$dfColor)
      datatable(
        rv$dfColor,
        options = list(pageLength = 20, scrollX = TRUE),
        rownames = FALSE
      )
    })
    
    # --------------------------------------------------------
    # Finalizar y devolver resultados
    # --------------------------------------------------------
    observeEvent(input$finalizar, {
      stopApp(list(
        dfColor = rv$dfColor,
        varNumColor = rv$varNumColor,
        varCatColor = rv$varCatColor,
        dfCate = build_dfCate(rv$cat_config),
        color_mapping_cat = rv$cat_config,
        numeric_config = rv$numeric_config
      ))
    })
  }
  
  runApp(shinyApp(ui, server))
}

eliminar_variables_no_discriminatorias <- function(dfColor) {
  
  dfColorRed <- dfColor
  
  for (var in unique(dfColorRed$variable)) {
    subset_var <- dfColorRed[dfColorRed$variable == var, ]
    
    if (length(unique(subset_var$color)) == 1) {
      dfColorRed <- dfColorRed %>%
        dplyr::filter(variable != var)
    }
  }
  
  return(dfColorRed)
}

aplicar_color_hex_con_cv <- function(dfColor, datos, cv_fun) {
  
  # STEP 1: calcular CV por cluster para variables numéricas
  dfCV <- datos %>%
    dplyr::group_by(cluster) %>%
    dplyr::summarise(
      dplyr::across(where(is.numeric), cv_fun, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::pivot_longer(!cluster, names_to = "variable", values_to = "cv") %>%
    data.frame()
  
  # STEP 2: añadir CV a dfColor
  m <- match(
    paste0(dfColor$cluster, dfColor$variable),
    paste0(dfCV$cluster, dfCV$variable)
  )
  dfColor[, "cv"] <- dfCV[m, "cv"]
  
  # STEP 3: asignar RGB base
  dfColor <- dfColor %>%
    dplyr::mutate(R = NA_real_, G = NA_real_, B = NA_real_) %>%
    dplyr::mutate(
      R = ifelse(color == "red", 255, R),
      G = ifelse(color == "red", 0, G),
      B = ifelse(color == "red", 0, B)
    ) %>%
    dplyr::mutate(
      R = ifelse(color == "green", 0, R),
      G = ifelse(color == "green", 255, G),
      B = ifelse(color == "green", 0, B)
    ) %>%
    dplyr::mutate(
      R = ifelse(color == "yellow", 255, R),
      G = ifelse(color == "yellow", 255, G),
      B = ifelse(color == "yellow", 0, B)
    )
  
  # modificación según CV
  sx  <- 80 + 125 * (1 - dfColor$cv) + 50 * (1 - dfColor$cv)^2
  sxa <- 180 + 180 * (1 - dfColor$cv) - 143 * (1 - dfColor$cv)^2 + 38 * (1 - dfColor$cv)^3
  
  dfColor[dfColor$color == "red", "R"]    <- sx[dfColor$color == "red"]
  dfColor[dfColor$color == "green", "G"]  <- sx[dfColor$color == "green"]
  dfColor[dfColor$color == "yellow", "G"] <- sx[dfColor$color == "yellow"]
  dfColor[dfColor$color == "yellow", "R"] <- sxa[dfColor$color == "yellow"]
  
  # rellenar NA
  dfColor[is.na(dfColor$R), "R"] <- 255
  dfColor[is.na(dfColor$G), "G"] <- 255
  dfColor[is.na(dfColor$B), "B"] <- 0
  
  # asegurar rango válido RGB
  dfColor$R <- pmin(pmax(dfColor$R, 0), 255)
  dfColor$G <- pmin(pmax(dfColor$G, 0), 255)
  dfColor$B <- pmin(pmax(dfColor$B, 0), 255)
  
  # convertir a HEX
  dfColor[, "color"] <- rgb(dfColor$R, dfColor$G, dfColor$B, maxColorValue = 255)
  
  # limpiar columnas auxiliares
  dfColor[, c("cv", "R", "G", "B")] <- NULL
  
  return(dfColor)
}

