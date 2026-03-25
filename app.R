ensure_package <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    install.packages(package, repos = "https://cloud.r-project.org")
  }

  suppressPackageStartupMessages(
    library(package, character.only = TRUE)
  )
}

invisible(lapply(c("shiny", "DT", "ggplot2"), ensure_package))

default_data <- within(cars, {
  speed_band <- cut(
    speed,
    breaks = c(0, 10, 15, 20, 25),
    include.lowest = TRUE
  )
  braking_efficiency <- round(dist / pmax(speed, 1), 2)
  long_stop <- factor(
    ifelse(dist > median(dist), "oui", "non"),
    levels = c("non", "oui")
  )
})

quote_name <- function(name) {
  paste0("`", gsub("`", "", name, fixed = TRUE), "`")
}

input_id <- function(name) {
  paste0("pred_", gsub("[^A-Za-z0-9]+", "_", name))
}

read_dataset <- function(path, original_name, header, sep, sheet = NULL) {
  extension <- tolower(tools::file_ext(original_name))

  data <- switch(
    extension,
    csv = read.csv(
      path,
      header = header,
      sep = sep,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    txt = read.table(
      path,
      header = header,
      sep = sep,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    tsv = read.delim(
      path,
      header = header,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    xlsx = {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        stop(
          "Le package 'readxl' est requis pour lire les fichiers Excel. ",
          "Installez-le avec install.packages('readxl')."
        )
      }

      as.data.frame(
        readxl::read_excel(path, sheet = sheet),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    },
    xls = {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        stop(
          "Le package 'readxl' est requis pour lire les fichiers Excel. ",
          "Installez-le avec install.packages('readxl')."
        )
      }

      as.data.frame(
        readxl::read_excel(path, sheet = sheet),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    },
    rds = readRDS(path),
    stop(
      "Format non pris en charge. Utilisez un fichier CSV, TSV, XLS/XLSX ou RDS."
    )
  )

  as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
}

is_binary <- function(x) {
  length(unique(stats::na.omit(x))) == 2
}

resolve_model_mode <- function(target, forced_mode = "auto") {
  if (identical(forced_mode, "regression")) {
    if (!is.numeric(target)) {
      stop("La regression exige une variable cible numerique.")
    }

    return("regression")
  }

  if (identical(forced_mode, "classification")) {
    if (!is_binary(target)) {
      stop(
        "La classification binaire exige une variable cible avec exactement deux classes."
      )
    }

    return("classification")
  }

  if (is_binary(target)) {
    return("classification")
  }

  if (is.numeric(target)) {
    return("regression")
  }

  "unsupported"
}

prepare_model_data <- function(data, target, predictors) {
  model_data <- as.data.frame(
    data[, unique(c(target, predictors)), drop = FALSE],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  for (column in names(model_data)) {
    if (inherits(model_data[[column]], c("Date", "POSIXct", "POSIXt"))) {
      model_data[[column]] <- as.numeric(model_data[[column]])
    }

    if (is.character(model_data[[column]])) {
      model_data[[column]] <- factor(model_data[[column]])
    }

    if (is.logical(model_data[[column]])) {
      model_data[[column]] <- factor(model_data[[column]], levels = c(FALSE, TRUE))
    }
  }

  model_data <- model_data[stats::complete.cases(model_data), , drop = FALSE]

  informative_columns <- vapply(
    model_data,
    function(x) length(unique(x)) > 1,
    logical(1)
  )

  kept_predictors <- setdiff(
    names(model_data)[informative_columns],
    target
  )

  if (!informative_columns[target]) {
    stop("La variable cible n'a pas assez de variation pour etre modelisee.")
  }

  if (!length(kept_predictors)) {
    stop(
      "Aucun predicteur exploitable n'est disponible. ",
      "Choisissez des variables avec de la variation."
    )
  }

  list(
    data = model_data[, c(target, kept_predictors), drop = FALSE],
    predictors = kept_predictors
  )
}

build_formula <- function(target, predictors) {
  stats::as.formula(
    paste(
      quote_name(target),
      "~",
      paste(vapply(predictors, quote_name, character(1)), collapse = " + ")
    )
  )
}

round_df <- function(data, digits = 3) {
  is_numeric_column <- vapply(data, is.numeric, logical(1))
  data[is_numeric_column] <- lapply(data[is_numeric_column], round, digits = digits)
  data
}

metric_card <- function(title, value, subtitle) {
  tags$div(
    class = "metric-card",
    tags$div(class = "metric-label", title),
    tags$div(class = "metric-value", value),
    tags$div(class = "metric-sub", subtitle)
  )
}

ui <- fluidPage(
  tags$head(
    tags$style(
      HTML(
        "
        body {
          background: #f5efe6;
          color: #1f2937;
          font-family: 'Segoe UI', sans-serif;
        }
        .hero-banner {
          background: linear-gradient(135deg, #0f3d3e 0%, #14736a 55%, #d38731 100%);
          border-radius: 22px;
          color: #fff9f1;
          padding: 26px 30px;
          margin: 18px 0 20px 0;
          box-shadow: 0 20px 44px rgba(15, 61, 62, 0.18);
        }
        .hero-banner h1 {
          margin: 0 0 6px 0;
          font-size: 34px;
          font-weight: 700;
        }
        .hero-banner p {
          margin: 0;
          font-size: 15px;
          max-width: 900px;
          color: rgba(255, 249, 241, 0.92);
        }
        .well,
        .control-panel {
          background: #fffaf4;
          border: 1px solid #eadcc9;
          border-radius: 20px;
          box-shadow: 0 12px 24px rgba(70, 54, 43, 0.06);
        }
        .section-card {
          background: #ffffff;
          border: 1px solid #eadcc9;
          border-radius: 18px;
          padding: 18px;
          margin-bottom: 18px;
          box-shadow: 0 10px 24px rgba(70, 54, 43, 0.06);
        }
        .section-card h3 {
          margin-top: 0;
          margin-bottom: 14px;
          color: #0f3d3e;
          font-weight: 700;
        }
        .metric-card {
          min-height: 120px;
          background: linear-gradient(180deg, #fffdf9 0%, #fff2df 100%);
          border: 1px solid #f2d5a4;
          border-radius: 16px;
          padding: 16px;
          margin-bottom: 16px;
        }
        .metric-label {
          color: #7c6751;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.12em;
          text-transform: uppercase;
        }
        .metric-value {
          color: #14736a;
          font-size: 28px;
          font-weight: 700;
          margin-top: 8px;
        }
        .metric-sub {
          color: #5a5147;
          font-size: 13px;
          margin-top: 8px;
        }
        .nav-tabs {
          border-bottom: none;
          margin-bottom: 18px;
        }
        .nav-tabs > li > a {
          background: #eee2d2;
          border: none;
          border-radius: 999px;
          color: #1f2937;
          font-weight: 600;
          margin-right: 8px;
        }
        .nav-tabs > li.active > a,
        .nav-tabs > li.active > a:focus,
        .nav-tabs > li.active > a:hover {
          background: #14736a;
          color: #ffffff;
          border: none;
        }
        .recommendation-card {
          background: linear-gradient(180deg, #ffffff 0%, #f6fbfa 100%);
          border: 1px solid #d4ebe7;
          border-left: 6px solid #14736a;
          border-radius: 16px;
          padding: 16px 18px;
          margin-bottom: 14px;
        }
        .recommendation-card h4 {
          margin: 0 0 8px 0;
          color: #0f3d3e;
          font-weight: 700;
        }
        .recommendation-card p {
          margin: 0;
          color: #475569;
          font-size: 14px;
          line-height: 1.5;
        }
        .table-note {
          color: #6b7280;
          font-size: 13px;
          margin-bottom: 10px;
        }
        "
      )
    )
  ),
  div(
    class = "hero-banner",
    h1("Studio Shiny d'analyse de base"),
    p(
      "Chargez une base de donnees, mesurez sa qualite, explorez ses variables, ",
      "testez un modele de prediction et obtenez des pistes d'amelioration."
    )
  ),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      class = "control-panel",
      fileInput(
        "data_file",
        "Importer une base",
        accept = c(".csv", ".txt", ".tsv", ".xls", ".xlsx", ".rds")
      ),
      checkboxInput(
        "header",
        "Premiere ligne = noms de colonnes",
        value = TRUE
      ),
      selectInput(
        "sep",
        "Separateur CSV",
        choices = c("Point-virgule" = ";", "Virgule" = ",", "Tabulation" = "\t"),
        selected = ";"
      ),
      uiOutput("sheet_ui"),
      helpText(
        "Sans fichier, l'application utilise une version enrichie du jeu 'cars'."
      ),
      tags$hr(),
      selectInput("target", "Variable cible", choices = NULL),
      selectizeInput(
        "predictors",
        "Predicteurs a utiliser",
        choices = NULL,
        multiple = TRUE
      ),
      selectInput(
        "model_mode",
        "Mode de modelisation",
        choices = c(
          "Automatique" = "auto",
          "Regression" = "regression",
          "Classification binaire" = "classification"
        ),
        selected = "auto"
      ),
      sliderInput(
        "train_ratio",
        "Part d'entrainement",
        min = 0.5,
        max = 0.9,
        value = 0.75,
        step = 0.05
      ),
      numericInput("seed", "Graine aleatoire", value = 123, min = 1, step = 1),
      tags$hr(),
      selectInput(
        "plot_type",
        "Graphique principal",
        choices = c(
          "Histogramme" = "histogram",
          "Barres" = "bar",
          "Nuage de points" = "scatter",
          "Boxplot" = "boxplot"
        ),
        selected = "histogram"
      ),
      selectInput("x_var", "Variable X", choices = NULL),
      selectInput("y_var", "Variable Y", choices = NULL),
      selectInput("color_var", "Couleur / groupe", choices = NULL),
      checkboxInput("show_trend", "Afficher une tendance sur le nuage", value = TRUE)
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Vue d'ensemble",
          uiOutput("overview_cards"),
          div(
            class = "section-card",
            h3("Apercu des donnees"),
            tags$p(class = "table-note", textOutput("data_source", inline = TRUE)),
            DTOutput("preview")
          ),
          div(
            class = "section-card",
            h3("Schema et qualite par variable"),
            DTOutput("schema_table")
          ),
          div(
            class = "section-card",
            h3("Resume numerique"),
            DTOutput("numeric_summary")
          ),
          div(
            class = "section-card",
            h3("Resume categoriel"),
            DTOutput("categorical_summary")
          )
        ),
        tabPanel(
          "Exploration",
          div(
            class = "section-card",
            h3("Graphique principal"),
            plotOutput("main_plot", height = "430px")
          ),
          div(
            class = "section-card",
            h3("Qualite des donnees"),
            plotOutput("missing_plot", height = "320px")
          ),
          div(
            class = "section-card",
            h3("Correlation des variables numeriques"),
            plotOutput("correlation_plot", height = "430px")
          )
        ),
        tabPanel(
          "Modelisation",
          div(
            class = "section-card",
            h3("Indicateurs du modele"),
            tableOutput("model_metrics")
          ),
          div(
            class = "section-card",
            h3("Visualisation des performances"),
            plotOutput("model_plot", height = "360px")
          ),
          div(
            class = "section-card",
            h3("Resume du modele"),
            verbatimTextOutput("model_summary")
          ),
          div(
            class = "section-card",
            h3("Coefficients et importance"),
            DTOutput("model_coefficients")
          ),
          div(
            class = "section-card",
            h3("Prediction manuelle"),
            uiOutput("prediction_form"),
            actionButton("run_prediction", "Calculer la prediction"),
            tags$br(),
            tags$br(),
            verbatimTextOutput("prediction_result")
          )
        ),
        tabPanel(
          "Recommandations",
          div(
            class = "section-card",
            h3("Pistes automatiques selon votre base"),
            uiOutput("recommendations_ui")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  output$sheet_ui <- renderUI({
    req(input$data_file)

    extension <- tolower(tools::file_ext(input$data_file$name))
    if (!(extension %in% c("xls", "xlsx"))) {
      return(NULL)
    }

    if (!requireNamespace("readxl", quietly = TRUE)) {
      return(
        helpText(
          "Pour Excel, installez le package readxl : install.packages('readxl')."
        )
      )
    }

    sheets <- readxl::excel_sheets(input$data_file$datapath)
    selectInput("excel_sheet", "Feuille Excel", choices = sheets, selected = sheets[1])
  })

  dataset <- reactive({
    if (is.null(input$data_file)) {
      return(default_data)
    }

    read_dataset(
      path = input$data_file$datapath,
      original_name = input$data_file$name,
      header = input$header,
      sep = input$sep,
      sheet = input$excel_sheet
    )
  })

  observeEvent(dataset(), {
    columns <- names(dataset())
    default_target <- if ("dist" %in% columns) {
      "dist"
    } else {
      columns[min(2, length(columns))]
    }

    predictor_choices <- setdiff(columns, default_target)

    updateSelectInput(session, "target", choices = columns, selected = default_target)
    updateSelectizeInput(
      session,
      "predictors",
      choices = predictor_choices,
      selected = predictor_choices,
      server = TRUE
    )
    updateSelectInput(session, "x_var", choices = columns, selected = columns[1])
    updateSelectInput(
      session,
      "y_var",
      choices = c("Aucune" = "", columns),
      selected = if (length(columns) > 1) columns[2] else ""
    )
    updateSelectInput(
      session,
      "color_var",
      choices = c("Aucune" = "", columns),
      selected = ""
    )
  }, ignoreInit = FALSE)

  observeEvent(input$target, {
    req(dataset(), input$target)
    predictor_choices <- setdiff(names(dataset()), input$target)
    selected_predictors <- intersect(input$predictors, predictor_choices)

    if (!length(selected_predictors)) {
      selected_predictors <- predictor_choices
    }

    updateSelectizeInput(
      session,
      "predictors",
      choices = predictor_choices,
      selected = selected_predictors,
      server = TRUE
    )
  }, ignoreInit = TRUE)

  output$data_source <- renderText({
    if (is.null(input$data_file)) {
      "Source : jeu d'exemple 'cars' enrichi pour la demonstration."
    } else {
      paste("Source :", input$data_file$name)
    }
  })

  dataset_profile <- reactive({
    data <- dataset()
    column_classes <- vapply(data, function(x) class(x)[1], character(1))
    numeric_columns <- names(data)[vapply(data, is.numeric, logical(1))]
    missing_counts <- vapply(data, function(x) sum(is.na(x)), numeric(1))
    missing_rates <- round((missing_counts / max(nrow(data), 1)) * 100, 2)

    list(
      rows = nrow(data),
      columns = ncol(data),
      numeric_columns = numeric_columns,
      categorical_columns = names(data)[column_classes %in% c("factor", "character", "logical")],
      duplicates = sum(duplicated(data)),
      total_missing = sum(missing_counts),
      schema = data.frame(
        variable = names(data),
        type = column_classes,
        non_missing = nrow(data) - missing_counts,
        missing = missing_counts,
        missing_pct = missing_rates,
        unique_values = vapply(data, function(x) length(unique(x)), numeric(1)),
        stringsAsFactors = FALSE
      ),
      missing_by_column = data.frame(
        variable = names(data),
        missing = missing_counts,
        missing_pct = missing_rates,
        stringsAsFactors = FALSE
      )
    )
  })

  output$overview_cards <- renderUI({
    profile <- dataset_profile()

    fluidRow(
      column(
        3,
        metric_card(
          "Lignes",
          format(profile$rows, big.mark = " "),
          "Nombre d'observations dans la base"
        )
      ),
      column(
        3,
        metric_card(
          "Variables",
          profile$columns,
          paste(length(profile$numeric_columns), "numeriques")
        )
      ),
      column(
        3,
        metric_card(
          "Valeurs manquantes",
          format(profile$total_missing, big.mark = " "),
          "Toutes colonnes confondues"
        )
      ),
      column(
        3,
        metric_card(
          "Doublons",
          profile$duplicates,
          "Lignes strictement identiques"
        )
      )
    )
  })

  output$preview <- renderDT({
    datatable(
      dataset(),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$schema_table <- renderDT({
    datatable(
      round_df(dataset_profile()$schema, digits = 2),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$numeric_summary <- renderDT({
    data <- dataset()
    numeric_columns <- names(data)[vapply(data, is.numeric, logical(1))]

    validate(
      need(length(numeric_columns) > 0, "Aucune variable numerique detectee.")
    )

    summary_table <- do.call(
      rbind,
      lapply(numeric_columns, function(column) {
        values <- data[[column]]
        data.frame(
          variable = column,
          moyenne = mean(values, na.rm = TRUE),
          mediane = stats::median(values, na.rm = TRUE),
          ecart_type = stats::sd(values, na.rm = TRUE),
          minimum = min(values, na.rm = TRUE),
          q1 = stats::quantile(values, 0.25, na.rm = TRUE),
          q3 = stats::quantile(values, 0.75, na.rm = TRUE),
          maximum = max(values, na.rm = TRUE),
          stringsAsFactors = FALSE
        )
      })
    )

    datatable(
      round_df(summary_table),
      options = list(pageLength = 8, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$categorical_summary <- renderDT({
    data <- dataset()
    categorical_columns <- names(data)[vapply(
      data,
      function(x) is.factor(x) || is.character(x) || is.logical(x),
      logical(1)
    )]

    validate(
      need(length(categorical_columns) > 0, "Aucune variable categorielle detectee.")
    )

    summary_table <- do.call(
      rbind,
      lapply(categorical_columns, function(column) {
        values <- data[[column]]
        frequencies <- sort(table(values, useNA = "ifany"), decreasing = TRUE)
        top_level <- names(frequencies)[1]

        data.frame(
          variable = column,
          modalities = length(unique(values)),
          top_modalite = ifelse(length(top_level), top_level, NA_character_),
          effectif_top = ifelse(length(frequencies), as.numeric(frequencies[1]), NA_real_),
          stringsAsFactors = FALSE
        )
      })
    )

    datatable(
      summary_table,
      options = list(pageLength = 8, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$missing_plot <- renderPlot({
    plot_data <- dataset_profile()$missing_by_column

    ggplot(plot_data, aes(x = reorder(variable, missing_pct), y = missing_pct)) +
      geom_col(fill = "#d38731", width = 0.72) +
      coord_flip() +
      labs(
        x = NULL,
        y = "Pourcentage de valeurs manquantes",
        title = "Variables les plus incompletes"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", colour = "#0f3d3e"),
        axis.text.y = element_text(colour = "#1f2937")
      )
  })

  output$correlation_plot <- renderPlot({
    data <- dataset()
    numeric_columns <- names(data)[vapply(data, is.numeric, logical(1))]

    validate(
      need(
        length(numeric_columns) >= 2,
        "Il faut au moins deux variables numeriques pour calculer les correlations."
      )
    )

    correlation_matrix <- stats::cor(
      data[, numeric_columns, drop = FALSE],
      use = "pairwise.complete.obs"
    )
    correlation_df <- as.data.frame(as.table(correlation_matrix))

    ggplot(correlation_df, aes(x = Var1, y = Var2, fill = Freq)) +
      geom_tile(color = "white", linewidth = 0.4) +
      geom_text(aes(label = sprintf("%.2f", Freq)), size = 3.7, colour = "#0f172a") +
      scale_fill_gradient2(
        low = "#b45309",
        mid = "#fff7ed",
        high = "#0f766e",
        midpoint = 0,
        limits = c(-1, 1)
      ) +
      labs(x = NULL, y = NULL, fill = "Correlation") +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 35, hjust = 1),
        plot.title = element_text(face = "bold", colour = "#0f3d3e")
      )
  })

  output$main_plot <- renderPlot({
    data <- dataset()
    req(input$x_var)

    plot_type <- input$plot_type
    x_var <- input$x_var
    y_var <- input$y_var
    color_var <- input$color_var

    if (identical(plot_type, "histogram")) {
      validate(need(is.numeric(data[[x_var]]), "L'histogramme exige une variable X numerique."))

      if (nzchar(color_var)) {
        ggplot(data, aes(x = .data[[x_var]], fill = .data[[color_var]])) +
          geom_histogram(alpha = 0.7, bins = 25, position = "identity") +
          labs(x = x_var, y = "Effectif", fill = color_var) +
          theme_minimal(base_size = 13)
      } else {
        ggplot(data, aes(x = .data[[x_var]])) +
          geom_histogram(fill = "#14736a", color = "white", bins = 25) +
          labs(x = x_var, y = "Effectif") +
          theme_minimal(base_size = 13)
      }
    } else if (identical(plot_type, "bar")) {
      validate(
        need(
          !is.numeric(data[[x_var]]) || length(unique(data[[x_var]])) < 20,
          "Choisissez une variable qualitative ou peu modalisee pour le graphique en barres."
        )
      )

      if (nzchar(color_var)) {
        ggplot(data, aes(x = .data[[x_var]], fill = .data[[color_var]])) +
          geom_bar(position = "dodge") +
          labs(x = x_var, y = "Effectif", fill = color_var) +
          theme_minimal(base_size = 13) +
          theme(axis.text.x = element_text(angle = 25, hjust = 1))
      } else {
        ggplot(data, aes(x = .data[[x_var]])) +
          geom_bar(fill = "#d38731") +
          labs(x = x_var, y = "Effectif") +
          theme_minimal(base_size = 13) +
          theme(axis.text.x = element_text(angle = 25, hjust = 1))
      }
    } else if (identical(plot_type, "scatter")) {
      validate(
        need(is.numeric(data[[x_var]]), "Le nuage de points exige une variable X numerique."),
        need(nzchar(y_var), "Selectionnez une variable Y."),
        need(is.numeric(data[[y_var]]), "Le nuage de points exige une variable Y numerique.")
      )

      plot_object <- ggplot(
        data,
        aes(
          x = .data[[x_var]],
          y = .data[[y_var]],
          color = if (nzchar(color_var)) .data[[color_var]] else NULL
        )
      ) +
        geom_point(size = 2.6, alpha = 0.8) +
        labs(x = x_var, y = y_var, color = color_var) +
        theme_minimal(base_size = 13)

      if (isTRUE(input$show_trend)) {
        plot_object <- plot_object + geom_smooth(method = "lm", se = FALSE, color = "#b45309")
      }

      plot_object
    } else {
      validate(
        need(nzchar(y_var), "Selectionnez une variable Y."),
        need(is.numeric(data[[y_var]]), "Le boxplot exige une variable Y numerique.")
      )

      plot_x <- if (is.numeric(data[[x_var]])) {
        factor(data[[x_var]])
      } else {
        data[[x_var]]
      }

      ggplot(data.frame(x_value = plot_x, y_value = data[[y_var]], color_value = data[[color_var]]), aes(x = x_value, y = y_value)) +
        geom_boxplot(
          aes(fill = if (nzchar(color_var)) color_value else NULL),
          alpha = 0.75,
          outlier.color = "#b45309"
        ) +
        labs(x = x_var, y = y_var, fill = color_var) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle = 25, hjust = 1))
    }
  })

  model_result <- reactive({
    req(input$target, length(input$predictors) > 0)

    prepared <- prepare_model_data(
      data = dataset(),
      target = input$target,
      predictors = input$predictors
    )

    model_data <- prepared$data
    predictors <- prepared$predictors
    target <- input$target

    if (nrow(model_data) < 12) {
      stop("Il faut au moins 12 lignes completes pour lancer une modelisation fiable.")
    }

    set.seed(input$seed)
    train_size <- floor(nrow(model_data) * input$train_ratio)
    train_size <- max(2, min(train_size, nrow(model_data) - 1))
    train_index <- sample(seq_len(nrow(model_data)), size = train_size)
    train_data <- model_data[train_index, , drop = FALSE]
    test_data <- model_data[-train_index, , drop = FALSE]

    model_mode <- resolve_model_mode(model_data[[target]], input$model_mode)
    if (identical(model_mode, "unsupported")) {
      stop(
        "Le mode automatique ne gere ici que la regression numerique ",
        "et la classification binaire."
      )
    }

    formula <- build_formula(target, predictors)

    if (identical(model_mode, "regression")) {
      fit <- stats::lm(formula, data = train_data)
      predictions <- stats::predict(fit, newdata = test_data)
      observed <- test_data[[target]]
      residuals <- observed - predictions

      rmse <- sqrt(mean(residuals^2, na.rm = TRUE))
      mae <- mean(abs(residuals), na.rm = TRUE)
      total_variation <- sum((observed - mean(observed, na.rm = TRUE))^2, na.rm = TRUE)
      r_squared <- if (isTRUE(all.equal(total_variation, 0))) {
        NA_real_
      } else {
        1 - sum(residuals^2, na.rm = TRUE) / total_variation
      }

      return(
        list(
          type = "regression",
          fit = fit,
          formula = formula,
          reference_data = model_data,
          predictors = predictors,
          metrics = data.frame(
            metrique = c("RMSE", "MAE", "R2"),
            valeur = c(rmse, mae, r_squared),
            stringsAsFactors = FALSE
          ),
          performance_plot = data.frame(
            observed = observed,
            predicted = predictions,
            stringsAsFactors = FALSE
          ),
          positive_class = NULL
        )
      )
    }

    model_data[[target]] <- factor(model_data[[target]])
    train_data[[target]] <- factor(train_data[[target]], levels = levels(model_data[[target]]))
    test_data[[target]] <- factor(test_data[[target]], levels = levels(model_data[[target]]))

    fit <- stats::glm(formula, data = train_data, family = stats::binomial())
    probabilities <- stats::predict(fit, newdata = test_data, type = "response")
    classes <- levels(model_data[[target]])
    positive_class <- classes[2]
    predicted_class <- ifelse(probabilities >= 0.5, positive_class, classes[1])
    observed_class <- as.character(test_data[[target]])

    tp <- sum(predicted_class == positive_class & observed_class == positive_class)
    tn <- sum(predicted_class == classes[1] & observed_class == classes[1])
    fp <- sum(predicted_class == positive_class & observed_class == classes[1])
    fn <- sum(predicted_class == classes[1] & observed_class == positive_class)

    accuracy <- (tp + tn) / max(length(observed_class), 1)
    precision <- if ((tp + fp) == 0) NA_real_ else tp / (tp + fp)
    recall <- if ((tp + fn) == 0) NA_real_ else tp / (tp + fn)

    list(
      type = "classification",
      fit = fit,
      formula = formula,
      reference_data = model_data,
      predictors = predictors,
      metrics = data.frame(
        metrique = c("Accuracy", "Precision", "Recall"),
        valeur = c(accuracy, precision, recall),
        stringsAsFactors = FALSE
      ),
      performance_plot = data.frame(
        observed = observed_class,
        predicted = predicted_class,
        probability = probabilities,
        stringsAsFactors = FALSE
      ),
      positive_class = positive_class
    )
  })

  output$model_metrics <- renderTable({
    round_df(model_result()$metrics)
  }, striped = TRUE, bordered = TRUE, spacing = "m")

  output$model_plot <- renderPlot({
    result <- model_result()

    if (identical(result$type, "regression")) {
      ggplot(result$performance_plot, aes(x = observed, y = predicted)) +
        geom_point(color = "#14736a", size = 2.5, alpha = 0.85) +
        geom_abline(slope = 1, intercept = 0, color = "#b45309", linewidth = 1) +
        labs(
          x = "Valeurs observees",
          y = "Valeurs predites",
          title = "Calibration des predictions"
        ) +
        theme_minimal(base_size = 13)
    } else {
      ggplot(
        result$performance_plot,
        aes(x = observed, fill = predicted)
      ) +
        geom_bar(position = "fill") +
        scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
        labs(
          x = "Classe observee",
          y = "Part des predictions",
          fill = "Classe predite",
          title = "Qualite de la classification"
        ) +
        theme_minimal(base_size = 13)
    }
  })

  output$model_summary <- renderPrint({
    summary(model_result()$fit)
  })

  output$model_coefficients <- renderDT({
    summary_fit <- summary(model_result()$fit)
    coefficient_table <- as.data.frame(summary_fit$coefficients)
    coefficient_table$terme <- rownames(coefficient_table)
    rownames(coefficient_table) <- NULL
    coefficient_table <- coefficient_table[, c(ncol(coefficient_table), seq_len(ncol(coefficient_table) - 1))]

    datatable(
      round_df(coefficient_table),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$prediction_form <- renderUI({
    result <- model_result()
    reference_data <- result$reference_data

    tagList(
      lapply(result$predictors, function(predictor) {
        values <- reference_data[[predictor]]
        id <- input_id(predictor)

        if (is.factor(values)) {
          selectInput(id, predictor, choices = levels(values), selected = levels(values)[1])
        } else {
          numericInput(
            inputId = id,
            label = predictor,
            value = round(stats::median(values, na.rm = TRUE), 3)
          )
        }
      })
    )
  })

  prediction_data <- eventReactive(input$run_prediction, {
    result <- model_result()
    reference_data <- result$reference_data

    new_observation <- lapply(result$predictors, function(predictor) {
      values <- reference_data[[predictor]]
      user_value <- input[[input_id(predictor)]]

      if (is.factor(values)) {
        factor(user_value, levels = levels(values))
      } else if (is.integer(values)) {
        as.integer(user_value)
      } else {
        as.numeric(user_value)
      }
    })

    new_observation <- as.data.frame(
      setNames(new_observation, result$predictors),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    if (identical(result$type, "regression")) {
      prediction <- stats::predict(result$fit, newdata = new_observation)

      return(
        paste0(
          "Prediction numerique : ",
          round(prediction, 3)
        )
      )
    }

    probability <- stats::predict(result$fit, newdata = new_observation, type = "response")
    negative_class <- setdiff(levels(reference_data[[input$target]]), result$positive_class)[1]
    predicted_class <- ifelse(probability >= 0.5, result$positive_class, negative_class)

    paste0(
      "Probabilite de la classe positive ('",
      result$positive_class,
      "') : ",
      round(probability, 3),
      "\nClasse predite : ",
      predicted_class
    )
  })

  output$prediction_result <- renderText({
    req(prediction_data())
    prediction_data()
  })

  output$recommendations_ui <- renderUI({
    profile <- dataset_profile()
    data <- dataset()
    recommendations <- list()

    if (any(profile$schema$missing_pct >= 20)) {
      concerned <- profile$schema$variable[profile$schema$missing_pct >= 20]
      recommendations <- c(
        recommendations,
        list(
          list(
            title = "Nettoyage des valeurs manquantes",
            body = paste(
              "Plusieurs variables depassent 20% de valeurs manquantes :",
              paste(concerned, collapse = ", "),
              ". Envisagez une imputation, une suppression ciblee ou une meilleure collecte."
            )
          )
        )
      )
    }

    if (profile$duplicates > 0) {
      recommendations <- c(
        recommendations,
        list(
          list(
            title = "Dedoublonnage",
            body = paste(
              profile$duplicates,
              "lignes sont dupliquees. Un dedoublonnage peut ameliorer la fiabilite des statistiques et du modele."
            )
          )
        )
      )
    }

    if (length(profile$numeric_columns) >= 3) {
      recommendations <- c(
        recommendations,
        list(
          list(
            title = "Tester une segmentation",
            body = paste(
              "La base contient", length(profile$numeric_columns),
              "variables numeriques. Vous pouvez ajouter un clustering (k-means, CAH) ou une ACP pour trouver des profils."
            )
          )
        )
      )
    }

    if (length(profile$categorical_columns) >= 2) {
      recommendations <- c(
        recommendations,
        list(
          list(
            title = "Approfondir les variables qualitatives",
            body = "Une analyse croisee des variables qualitatives peut faire ressortir des segments metier, des profils clients ou des situations atypiques."
          )
        )
      )
    }

    if (any(vapply(data, function(x) inherits(x, c("Date", "POSIXct", "POSIXt")), logical(1)))) {
      recommendations <- c(
        recommendations,
        list(
          list(
            title = "Faire de la prevision temporelle",
            body = "La presence d'au moins une variable date ouvre la voie a des previsions chronologiques, a des alertes de tendance et a des analyses de saisonnalite."
          )
        )
      )
    }

    model_tip <- try(model_result(), silent = TRUE)
    if (!inherits(model_tip, "try-error")) {
      if (identical(model_tip$type, "regression")) {
        r2_value <- model_tip$metrics$valeur[model_tip$metrics$metrique == "R2"]
        if (length(r2_value) && !is.na(r2_value) && r2_value < 0.6) {
          recommendations <- c(
            recommendations,
            list(
              list(
                title = "Comparer avec des modeles non lineaires",
                body = "Le R2 reste modere. Essayez un random forest, du gradient boosting ou davantage de variables explicatives pour capter des relations non lineaires."
              )
            )
          )
        }
      } else {
        accuracy_value <- model_tip$metrics$valeur[model_tip$metrics$metrique == "Accuracy"]
        if (length(accuracy_value) && !is.na(accuracy_value) && accuracy_value < 0.75) {
          recommendations <- c(
            recommendations,
            list(
              list(
                title = "Renforcer la classification",
                body = "La precision globale peut etre amelioree avec un meilleur encodage des variables, un reequilibrage des classes ou des modeles plus robustes comme XGBoost."
              )
            )
          )
        }
      }
    }

    recommendations <- c(
      recommendations,
      list(
        list(
          title = "Autre solution : rapport automatique",
          body = "Vous pouvez completer Shiny par un rapport Quarto ou R Markdown qui genere un diagnostic PDF/HTML a partager apres chaque mise a jour de la base."
        ),
        list(
          title = "Autre solution : scoring en lot",
          body = "Si l'objectif est la prediction repetitive, un script R dedie ou une API plumber peut produire des scores batch sans ouvrir l'application."
        )
      )
    )

    if (!length(recommendations)) {
      recommendations <- list(
        list(
          title = "Base saine pour aller plus loin",
          body = "La qualite generale semble correcte. Vous pouvez maintenant pousser vers des analyses cibles metier, des tests statistiques ou des modeles avances."
        )
      )
    }

    tagList(
      lapply(recommendations, function(item) {
        tags$div(
          class = "recommendation-card",
          tags$h4(item$title),
          tags$p(item$body)
        )
      })
    )
  })
}

shinyApp(ui = ui, server = server)
