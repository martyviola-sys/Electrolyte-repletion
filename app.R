# Electrolyte Repletion Calculator - R Shiny App
# A clinical tool to calculate food-based electrolyte repletion

library(shiny)
library(DT)

# ============================================================================
# CLINICAL DATA FROM REFERENCE TABLES
# ============================================================================

# Conversion factors based on clinical guidelines (Table 2):
# - Potassium: 10 mEq K increases serum K by 0.1 mEq/L (normal kidney function)
# - Calcium: 1g Ca gluconate (93mg elemental Ca) increases serum Ca by 0.5 mg/dL
# - 1 mEq potassium = 39 mg

# Food items with repletion values (Table 1)
food_data <- list(
  potassium = list(
    # mEq conversion: 1 mEq K = 39 mg
    items = list(
      list(name = "Banana", serving = "1 medium (126g)", mg = 451, mEq = 11.6),
      list(name = "Orange juice", serving = "8 oz", mg = 451, mEq = 11.6),
      list(name = "Carrot juice", serving = "8 oz", mg = 590, mEq = 15.1),
      list(name = "Sundried tomatoes", serving = "1 cup (55g)", mg = 1880, mEq = 48.2),
      list(name = "Avocado", serving = "1 cup (150g)", mg = 728, mEq = 18.7)
    ),
    # 10 mEq raises serum K by 0.1 -> 100 mEq raises by 1.0
    mEq_per_unit_change = 100
  ),
  sodium = list(
    items = list(
      list(name = "Chicken bouillon", serving = "1 cube (10g)", mEq = 84),
      list(name = "Condensed chicken soup", serving = "1 L (prepared)", mEq = 160)
    ),
    # Sodium correction is complex; using simplified estimate
    # Approximate: 1 mEq/kg body weight raises Na by ~1 mEq/L
    # For 70kg patient: ~70 mEq per 1 mEq/L change
    mEq_per_unit_change = 70
  ),
  calcium = list(
    items = list(
      list(name = "Milk (skim preferred)", serving = "8 oz", mg = 300),
      list(name = "Yogurt (nonfat plain)", serving = "1 cup", mg = 488),
      list(name = "Raw tofu", serving = "0.5 cup (126g)", mg = 861)
    ),
    # 93 mg elemental Ca raises serum Ca by 0.5 mg/dL
    # So 186 mg raises by 1.0 mg/dL
    mg_per_unit_change = 186
  ),
  phosphorus = list(
    # Common high-phosphorus foods (general clinical knowledge)
    # Note: Table 1 doesn't list food items for phosphorus
    items = list(
      list(name = "Milk (any type)", serving = "8 oz (240mL)", mg = 250),
      list(name = "Yogurt", serving = "6 oz", mg = 220),
      list(name = "Cheese (cheddar)", serving = "1.5 oz", mg = 300),
      list(name = "Salmon (cooked)", serving = "3 oz", mg = 280),
      list(name = "Chicken breast", serving = "3 oz", mg = 200)
    ),
    # Approximate: 500 mg elemental phosphorus raises serum P by ~0.5 mg/dL
    # (varies significantly based on kidney function)
    mg_per_unit_change = 1000
  )
)

# Default clinical goals (from Table 2)
default_goals <- list(
  potassium = 4.0,    # CAD/arrhythmia: >=4, everyone else: >=3.5
  sodium = 140,       # Normal range: 135-145
  calcium = 9.0,      # Replete if <7.5 or symptoms
  phosphorus = 3.0    # Replete if <2
)

# Units for each electrolyte
units <- list(
  potassium = "mEq/L",
  sodium = "mEq/L",
  calcium = "mg/dL",
  phosphorus = "mg/dL"
)

# ============================================================================
# CALCULATION FUNCTIONS
# ============================================================================

calculate_repletion <- function(lab_value, goal, electrolyte) {
  if (is.na(lab_value) || is.na(goal) || lab_value >= goal) {
    return(NULL)
  }

  deficit <- goal - lab_value
  foods <- food_data[[electrolyte]]$items

  results <- lapply(foods, function(food) {
    if (electrolyte == "potassium") {
      # mEq needed = deficit * 100 (since 10 mEq raises by 0.1)
      mEq_needed <- deficit * food_data$potassium$mEq_per_unit_change
      servings_needed <- mEq_needed / food$mEq
    } else if (electrolyte == "sodium") {
      mEq_needed <- deficit * food_data$sodium$mEq_per_unit_change
      servings_needed <- mEq_needed / food$mEq
    } else if (electrolyte == "calcium") {
      mg_needed <- deficit * food_data$calcium$mg_per_unit_change
      servings_needed <- mg_needed / food$mg
    } else if (electrolyte == "phosphorus") {
      mg_needed <- deficit * food_data$phosphorus$mg_per_unit_change
      servings_needed <- mg_needed / food$mg
    }

    list(
      food = food$name,
      serving = food$serving,
      servings_needed = round(servings_needed, 1)
    )
  })

  return(results)
}

format_food_recommendations <- function(repletion_results) {
  if (is.null(repletion_results)) {
    return("No repletion needed (at or above goal)")
  }

  recommendations <- sapply(repletion_results, function(r) {
    sprintf("%s: %.1f servings (%s each)", r$food, r$servings_needed, r$serving)
  })

  paste(recommendations, collapse = "\n")
}

# ============================================================================
# UI
# ============================================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      .main-header {
        background-color: #2c3e50;
        color: white;
        padding: 20px;
        margin-bottom: 20px;
        border-radius: 5px;
      }
      .main-header h1 { margin: 0; }
      .main-header p { margin: 5px 0 0 0; opacity: 0.8; }

      .electrolyte-card {
        background: white;
        border: 1px solid #ddd;
        border-radius: 8px;
        padding: 20px;
        margin-bottom: 15px;
        box-shadow: 0 2px 4px rgba(0,0,0,0.1);
      }

      .electrolyte-title {
        font-size: 18px;
        font-weight: bold;
        color: #2c3e50;
        margin-bottom: 15px;
        padding-bottom: 10px;
        border-bottom: 2px solid #3498db;
      }

      .input-group {
        display: flex;
        gap: 20px;
        margin-bottom: 15px;
      }

      .input-box {
        flex: 1;
      }

      .input-box label {
        font-weight: 600;
        color: #555;
        display: block;
        margin-bottom: 5px;
      }

      .result-box {
        background: #f8f9fa;
        border-left: 4px solid #3498db;
        padding: 15px;
        border-radius: 0 5px 5px 0;
        min-height: 100px;
      }

      .result-title {
        font-weight: 600;
        color: #2c3e50;
        margin-bottom: 10px;
      }

      .food-item {
        padding: 5px 0;
        border-bottom: 1px dashed #ddd;
      }

      .food-item:last-child {
        border-bottom: none;
      }

      .deficit-display {
        background: #fff3cd;
        border: 1px solid #ffc107;
        padding: 8px 12px;
        border-radius: 4px;
        margin-bottom: 10px;
        font-weight: 500;
      }

      .no-deficit {
        background: #d4edda;
        border: 1px solid #28a745;
        color: #155724;
      }

      .warning-text {
        color: #856404;
        font-size: 12px;
        margin-top: 10px;
        font-style: italic;
      }

      .clinical-note {
        background: #e7f3ff;
        border: 1px solid #b8daff;
        padding: 15px;
        border-radius: 5px;
        margin-top: 20px;
      }

      .clinical-note h4 {
        margin-top: 0;
        color: #004085;
      }

      .clinical-note ul {
        margin-bottom: 0;
        padding-left: 20px;
      }
    "))
  ),

  div(class = "main-header",
      h1("Electrolyte Repletion Calculator"),
      p("Food-based electrolyte repletion guide for clinical use")
  ),

  fluidRow(
    column(12,
           div(class = "clinical-note",
               h4("Clinical Guidelines (from Reference Tables)"),
               tags$ul(
                 tags$li(strong("Potassium:"), " Goal ≥4 mEq/L for CAD/arrhythmia, ≥3.5 for others. PO preferred. 10 mEq K raises serum K by 0.1."),
                 tags$li(strong("Sodium:"), " Correction rate should not exceed 8-10 mEq/L per 24 hours to avoid osmotic demyelination.
"),
                 tags$li(strong("Calcium:"), " Replete if symptomatic, long QTc, Ca <7.5, or iCal <1.15. Correct low albumin first."),
                 tags$li(strong("Phosphorus:"), " Replete if <2 mg/dL. PO preferred. IV phosphorus can precipitate calcium causing hypocalcemia.")
               )
           )
    )
  ),

  br(),

  # Potassium Row
  div(class = "electrolyte-card",
      div(class = "electrolyte-title", "Potassium (K)"),
      div(class = "input-group",
          div(class = "input-box",
              tags$label("Patient Lab Value (mEq/L)"),
              numericInput("k_lab", NULL, value = NA, min = 0, max = 10, step = 0.1, width = "100%")
          ),
          div(class = "input-box",
              tags$label("Repletion Goal (mEq/L)"),
              numericInput("k_goal", NULL, value = 4.0, min = 0, max = 10, step = 0.1, width = "100%")
          )
      ),
      uiOutput("k_deficit"),
      div(class = "result-box",
          div(class = "result-title", "Food Items for Repletion:"),
          uiOutput("k_recommendations")
      ),
      div(class = "warning-text",
          "Note: Calculations assume normal kidney function. Re-check K every 40 mEq unless on stable daily dose. Correct hypoMg first.")
  ),

  # Sodium Row
  div(class = "electrolyte-card",
      div(class = "electrolyte-title", "Sodium (Na)"),
      div(class = "input-group",
          div(class = "input-box",
              tags$label("Patient Lab Value (mEq/L)"),
              numericInput("na_lab", NULL, value = NA, min = 100, max = 180, step = 1, width = "100%")
          ),
          div(class = "input-box",
              tags$label("Repletion Goal (mEq/L)"),
              numericInput("na_goal", NULL, value = 140, min = 100, max = 180, step = 1, width = "100%")
          )
      ),
      uiOutput("na_deficit"),
      div(class = "result-box",
          div(class = "result-title", "Food Items for Repletion:"),
          uiOutput("na_recommendations")
      ),
      div(class = "warning-text",
          "Caution: Sodium correction is complex. These are rough estimates. Limit correction to 8-10 mEq/L per 24h. Consult nephrology for severe cases.")
  ),

  # Calcium Row
  div(class = "electrolyte-card",
      div(class = "electrolyte-title", "Calcium (Ca)"),
      div(class = "input-group",
          div(class = "input-box",
              tags$label("Patient Lab Value (mg/dL)"),
              numericInput("ca_lab", NULL, value = NA, min = 0, max = 15, step = 0.1, width = "100%")
          ),
          div(class = "input-box",
              tags$label("Repletion Goal (mg/dL)"),
              numericInput("ca_goal", NULL, value = 9.0, min = 0, max = 15, step = 0.1, width = "100%")
          )
      ),
      uiOutput("ca_deficit"),
      div(class = "result-box",
          div(class = "result-title", "Food Items for Repletion:"),
          uiOutput("ca_recommendations")
      ),
      div(class = "warning-text",
          "Note: Correct for albumin (add 0.8 mg/dL for each 1 g/dL albumin below 4). OK for lower iCa in TLS as high Ca x Phos product can precipitate in tubules.")
  ),

  # Phosphorus Row
  div(class = "electrolyte-card",
      div(class = "electrolyte-title", "Phosphorus (Phos)"),
      div(class = "input-group",
          div(class = "input-box",
              tags$label("Patient Lab Value (mg/dL)"),
              numericInput("phos_lab", NULL, value = NA, min = 0, max = 10, step = 0.1, width = "100%")
          ),
          div(class = "input-box",
              tags$label("Repletion Goal (mg/dL)"),
              numericInput("phos_goal", NULL, value = 3.0, min = 0, max = 10, step = 0.1, width = "100%")
          )
      ),
      uiOutput("phos_deficit"),
      div(class = "result-box",
          div(class = "result-title", "Food Items for Repletion:"),
          uiOutput("phos_recommendations")
      ),
      div(class = "warning-text",
          "Note: Reduce/halve dose in CKD. IV Phosphorus can precipitate Ca causing hypocalcemia. Consider Phos-Nak or K-Phos-Neutral for medical repletion.")
  ),

  br(),

  div(style = "background: #f8d7da; border: 1px solid #f5c6cb; padding: 15px; border-radius: 5px; margin-top: 20px;",
      h4(style = "color: #721c24; margin-top: 0;", "Disclaimer"),
      p(style = "color: #721c24; margin-bottom: 0;",
        "This calculator is for educational purposes only and should not replace clinical judgment. ",
        "Food-based repletion is generally suitable for mild deficiencies in stable patients. ",
        "Severe electrolyte abnormalities require IV repletion and close monitoring. ",
        "Always consider underlying causes and patient-specific factors.")
  ),

  br()
)

# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {

  # --- Potassium ---
  output$k_deficit <- renderUI({
    if (is.na(input$k_lab) || is.na(input$k_goal)) {
      return(div(class = "deficit-display", "Enter lab value to calculate deficit"))
    }

    deficit <- input$k_goal - input$k_lab
    if (deficit <= 0) {
      return(div(class = "deficit-display no-deficit",
                 sprintf("No deficit - Current: %.1f mEq/L, Goal: %.1f mEq/L", input$k_lab, input$k_goal)))
    }

    mEq_needed <- deficit * 100
    div(class = "deficit-display",
        sprintf("Deficit: %.1f mEq/L | Estimated repletion needed: ~%.0f mEq potassium", deficit, mEq_needed))
  })

  output$k_recommendations <- renderUI({
    results <- calculate_repletion(input$k_lab, input$k_goal, "potassium")

    if (is.null(results)) {
      return(p("No repletion needed or enter lab values above"))
    }

    food_items <- lapply(results, function(r) {
      div(class = "food-item",
          sprintf("%s: %.1f servings (%s per serving)", r$food, r$servings_needed, r$serving))
    })

    do.call(tagList, food_items)
  })

  # --- Sodium ---
  output$na_deficit <- renderUI({
    if (is.na(input$na_lab) || is.na(input$na_goal)) {
      return(div(class = "deficit-display", "Enter lab value to calculate deficit"))
    }

    deficit <- input$na_goal - input$na_lab
    if (deficit <= 0) {
      return(div(class = "deficit-display no-deficit",
                 sprintf("No deficit - Current: %.0f mEq/L, Goal: %.0f mEq/L", input$na_lab, input$na_goal)))
    }

    mEq_needed <- deficit * 70  # Rough estimate for 70kg patient
    div(class = "deficit-display",
        sprintf("Deficit: %.0f mEq/L | Estimated repletion needed: ~%.0f mEq sodium (rough estimate for 70kg patient)", deficit, mEq_needed))
  })

  output$na_recommendations <- renderUI({
    results <- calculate_repletion(input$na_lab, input$na_goal, "sodium")

    if (is.null(results)) {
      return(p("No repletion needed or enter lab values above"))
    }

    food_items <- lapply(results, function(r) {
      div(class = "food-item",
          sprintf("%s: %.1f servings (%s per serving)", r$food, r$servings_needed, r$serving))
    })

    do.call(tagList, food_items)
  })

  # --- Calcium ---
  output$ca_deficit <- renderUI({
    if (is.na(input$ca_lab) || is.na(input$ca_goal)) {
      return(div(class = "deficit-display", "Enter lab value to calculate deficit"))
    }

    deficit <- input$ca_goal - input$ca_lab
    if (deficit <= 0) {
      return(div(class = "deficit-display no-deficit",
                 sprintf("No deficit - Current: %.1f mg/dL, Goal: %.1f mg/dL", input$ca_lab, input$ca_goal)))
    }

    mg_needed <- deficit * 186
    div(class = "deficit-display",
        sprintf("Deficit: %.1f mg/dL | Estimated repletion needed: ~%.0f mg elemental calcium", deficit, mg_needed))
  })

  output$ca_recommendations <- renderUI({
    results <- calculate_repletion(input$ca_lab, input$ca_goal, "calcium")

    if (is.null(results)) {
      return(p("No repletion needed or enter lab values above"))
    }

    food_items <- lapply(results, function(r) {
      div(class = "food-item",
          sprintf("%s: %.1f servings (%s per serving)", r$food, r$servings_needed, r$serving))
    })

    do.call(tagList, food_items)
  })

  # --- Phosphorus ---
  output$phos_deficit <- renderUI({
    if (is.na(input$phos_lab) || is.na(input$phos_goal)) {
      return(div(class = "deficit-display", "Enter lab value to calculate deficit"))
    }

    deficit <- input$phos_goal - input$phos_lab
    if (deficit <= 0) {
      return(div(class = "deficit-display no-deficit",
                 sprintf("No deficit - Current: %.1f mg/dL, Goal: %.1f mg/dL", input$phos_lab, input$phos_goal)))
    }

    mg_needed <- deficit * 1000
    div(class = "deficit-display",
        sprintf("Deficit: %.1f mg/dL | Estimated repletion needed: ~%.0f mg phosphorus", deficit, mg_needed))
  })

  output$phos_recommendations <- renderUI({
    results <- calculate_repletion(input$phos_lab, input$phos_goal, "phosphorus")

    if (is.null(results)) {
      return(p("No repletion needed or enter lab values above"))
    }

    food_items <- lapply(results, function(r) {
      div(class = "food-item",
          sprintf("%s: %.1f servings (%s per serving)", r$food, r$servings_needed, r$serving))
    })

    do.call(tagList, food_items)
  })
}

# Run the application
shinyApp(ui = ui, server = server)
