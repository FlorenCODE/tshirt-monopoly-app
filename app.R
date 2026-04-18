library(shiny)
library(ggplot2)
library(dplyr)
library(tibble)
install.packages(c("shinylive", "httpuv"))
shinylive::export(appdir = ".", destdir = "docs")

money_billions <- function(x) {
  paste0("$", format(round(x, 1), trim = TRUE, scientific = FALSE), "B")
}

qty_billions <- function(x) {
  paste0(format(round(x, 1), trim = TRUE, scientific = FALSE), "B")
}

solve_market <- function(a, b, mc) {
  q_comp <- max((a - mc) / b, 0)
  p_comp <- mc
  
  q_mon <- max((a - mc) / (2 * b), 0)
  p_mon <- a - b * q_mon
  mr_mon <- a - 2 * b * q_mon
  
  cs_comp <- 0.5 * max(a - p_comp, 0) * q_comp
  cs_mon  <- 0.5 * max(a - p_mon, 0) * q_mon
  
  profit_mon <- max((p_mon - mc) * q_mon, 0)
  dwl <- max(0.5 * (q_comp - q_mon) * (p_mon - mc), 0)
  
  list(
    q_comp = q_comp,
    p_comp = p_comp,
    q_mon = q_mon,
    p_mon = p_mon,
    mr_mon = mr_mon,
    cs_comp = cs_comp,
    cs_mon = cs_mon,
    profit_mon = profit_mon,
    dwl = dwl
  )
}

make_curves <- function(a, b, mc, q_max) {
  tibble(
    Q = seq(0, q_max, length.out = 500)
  ) %>%
    mutate(
      Demand = pmax(a - b * Q, 0),
      MR = a - 2 * b * Q,
      MC = mc
    )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background-color: #f6f4ef;
        font-family: Arial, sans-serif;
        color: #1f1f1f;
      }
      .big-title {
        color: #1f3320;
        font-weight: 800;
        font-size: 34px;
        margin-bottom: 4px;
      }
      .small-kicker {
        color: #586b28;
        font-weight: 800;
        letter-spacing: 2px;
        font-size: 13px;
        text-transform: uppercase;
        margin-bottom: 8px;
      }
      .note-box {
        background: #f7f2d7;
        border: 1px solid #bcae67;
        border-radius: 8px;
        padding: 12px 14px;
        font-size: 14px;
        color: #2b2b2b;
        margin-top: 12px;
        line-height: 1.45;
      }
      .tutorial-box {
        background: #ffffff;
        border: 1px solid #cfcfcf;
        border-radius: 10px;
        padding: 16px 18px;
        margin-bottom: 16px;
        line-height: 1.55;
      }
      .section-title {
        font-weight: 800;
        color: #1f4a27;
        font-size: 21px;
        margin-bottom: 10px;
      }
      .subsection-title {
        font-weight: 800;
        color: #173b63;
        font-size: 18px;
        margin-bottom: 8px;
        margin-top: 10px;
      }
      .explain-title {
        font-weight: 800;
        color: #4c2251;
        font-size: 17px;
        margin-bottom: 6px;
        margin-top: 8px;
      }
      .step-title {
        font-weight: 800;
        color: #173b63;
        font-size: 18px;
        margin-bottom: 6px;
      }
      .footer-line {
        margin-top: 12px;
        font-style: italic;
        font-weight: 700;
        color: #4c2251;
        font-size: 18px;
      }
      .quiz-answer {
        background: #eef6ea;
        border: 1px solid #a8c89f;
        border-radius: 8px;
        padding: 12px 14px;
        margin-top: 12px;
        color: #1f1f1f;
      }
      .mistake-box {
        background: #fff3e8;
        border: 1px solid #d9a46e;
        border-radius: 8px;
        padding: 12px 14px;
        margin-top: 12px;
      }
      .activity-box {
        background: #edf4ff;
        border: 1px solid #98b5df;
        border-radius: 8px;
        padding: 12px 14px;
        margin-top: 12px;
      }
      .answer-box {
        background: #eef6ea;
        border: 1px solid #a8c89f;
        border-radius: 8px;
        padding: 12px 14px;
        margin-top: 12px;
      }
      .nav-tabs > li > a {
        font-size: 15px;
        font-weight: 700;
        color: #243424;
      }
      table {
        width: 100%;
        font-size: 15px;
      }
      th {
        background-color: #244626;
        color: white;
        text-align: center;
        font-size: 15px;
      }
      td {
        text-align: center;
        color: #1f1f1f;
        font-size: 15px;
      }
      .control-label {
        font-size: 15px;
        font-weight: 700;
        color: #1f1f1f;
      }
      .shiny-input-container {
        font-size: 15px;
      }
    "))
  ),
  
  fluidRow(
    column(
      12,
      div(class = "small-kicker", "COMPARISON LEARNING APP"),
      div(class = "big-title", "Side by side. What monopoly costs the T-shirt economy")
    )
  ),
  
  br(),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      selectInput(
        "scenario",
        "Scenario preset",
        choices = c(
          "Baseline slide values",
          "Higher demand",
          "Higher marginal cost",
          "Flatter demand",
          "Steeper demand"
        ),
        selected = "Baseline slide values"
      ),
      
      sliderInput("a", "Demand intercept", min = 10, max = 40, value = 24, step = 1),
      sliderInput("b", "Demand slope", min = 0.5, max = 5, value = 2, step = 0.1),
      sliderInput("mc", "Marginal cost", min = 1, max = 25, value = 12, step = 1),
      sliderInput("q_max", "Max quantity shown", min = 6, max = 20, value = 12, step = 1),
      
      checkboxInput("show_competitive_reference", "Show competitive quantity on monopoly chart", TRUE),
      checkboxInput("show_labels", "Show labels on charts", TRUE),
      checkboxInput("tutorial_mode", "Tutorial mode", TRUE),
      
      selectInput(
        "highlight_region",
        "Highlight one concept",
        choices = c(
          "Show all",
          "Consumer surplus only",
          "Profit only",
          "Deadweight loss only"
        ),
        selected = "Show all"
      ),
      
      actionButton("reset_slide", "Reset to baseline"),
      
      div(
        class = "note-box",
        "Baseline slide match uses demand intercept = 24, demand slope = 2, and marginal cost = 12. In that case, competition gives Q = 6 and P = 12, while monopoly gives Q = 3 and P = 18."
      )
    ),
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        tabPanel(
          "1. Guided Overview",
          br(),
          uiOutput("guided_path"),
          fluidRow(
            column(6, plotOutput("competition_plot", height = "450px")),
            column(6, plotOutput("monopoly_plot", height = "450px"))
          ),
          br(),
          tableOutput("summary_table"),
          div(class = "footer-line", textOutput("bottom_note")),
          br(),
          uiOutput("plain_language_summary")
        ),
        
        tabPanel(
          "2. Step by Step",
          br(),
          uiOutput("live_equations"),
          uiOutput("step_by_step"),
          uiOutput("what_changed_box"),
          uiOutput("guided_activity")
        ),
        
        tabPanel(
          "3. Concepts and Mistakes",
          br(),
          uiOutput("concept_explainer"),
          uiOutput("common_mistakes")
        ),
        
        tabPanel(
          "4. Check Your Understanding",
          br(),
          div(
            class = "tutorial-box",
            div(class = "section-title", "Predict first, then reveal the answer."),
            
            div(class = "subsection-title", "Level 1. Outcomes."),
            radioButtons(
              "quiz_q1",
              "Compared with perfect competition, monopoly quantity is.",
              choices = c("Higher", "Lower", "The same"),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q2",
              "Compared with perfect competition, monopoly price is.",
              choices = c("Higher", "Lower", "The same"),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q3",
              "Deadweight loss under monopoly is.",
              choices = c("Zero", "Positive", "Negative"),
              selected = character(0)
            ),
            
            div(class = "subsection-title", "Level 2. Mechanism."),
            radioButtons(
              "quiz_q4",
              "When choosing monopoly output, the monopolist sets which equality.",
              choices = c("Demand = MC", "MR = MC", "Price = MR", "Demand = Price"),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q5",
              "After finding monopoly quantity, monopoly price is read from which curve.",
              choices = c("Demand", "Marginal revenue", "Marginal cost", "Average cost"),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q6",
              "Why does marginal revenue lie below demand for a monopolist.",
              choices = c(
                "Because the monopolist must lower price to sell more output",
                "Because marginal cost is rising",
                "Because consumers stop buying at high prices",
                "Because monopoly profit is always zero"
              ),
              selected = character(0)
            ),
            
            div(class = "subsection-title", "Level 3. Welfare and interpretation."),
            radioButtons(
              "quiz_q7",
              "Which statement is correct.",
              choices = c(
                "Monopoly profit is deadweight loss",
                "Deadweight loss is transferred to the monopolist",
                "Monopoly profit is a transfer, but deadweight loss is lost surplus",
                "Consumer surplus and deadweight loss are the same thing"
              ),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q8",
              "Which outcome maximizes total surplus in this model.",
              choices = c("Competition", "Monopoly", "Both are equally efficient", "Cannot be determined"),
              selected = character(0)
            ),
            radioButtons(
              "quiz_q9",
              "Why does monopoly create deadweight loss.",
              choices = c(
                "Because it blocks some mutually beneficial trades",
                "Because all profit is socially wasted",
                "Because consumers stop valuing the product",
                "Because marginal cost becomes negative"
              ),
              selected = character(0)
            ),
            
            actionButton("reveal_answers", "Reveal answers"),
            uiOutput("quiz_feedback")
          )
        ),
        
        tabPanel(
          "5. Practice Exercises",
          br(),
          div(
            class = "tutorial-box",
            div(class = "section-title", "Mini exercises."),
            selectInput(
              "practice_case",
              "Choose a practice case",
              choices = c(
                "Raise demand",
                "Raise marginal cost",
                "Flatten demand",
                "Steepen demand"
              ),
              selected = "Raise demand"
            ),
            actionButton("show_practice_answer", "Show explanation"),
            uiOutput("practice_explanation")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$reset_slide, {
    updateSelectInput(session, "scenario", selected = "Baseline slide values")
    updateSliderInput(session, "a", value = 24)
    updateSliderInput(session, "b", value = 2)
    updateSliderInput(session, "mc", value = 12)
    updateSliderInput(session, "q_max", value = 12)
    updateSelectInput(session, "highlight_region", selected = "Show all")
  })
  
  observeEvent(input$scenario, {
    if (input$scenario == "Baseline slide values") {
      updateSliderInput(session, "a", value = 24)
      updateSliderInput(session, "b", value = 2)
      updateSliderInput(session, "mc", value = 12)
      updateSliderInput(session, "q_max", value = 12)
    }
    if (input$scenario == "Higher demand") {
      updateSliderInput(session, "a", value = 30)
      updateSliderInput(session, "b", value = 2)
      updateSliderInput(session, "mc", value = 12)
      updateSliderInput(session, "q_max", value = 15)
    }
    if (input$scenario == "Higher marginal cost") {
      updateSliderInput(session, "a", value = 24)
      updateSliderInput(session, "b", value = 2)
      updateSliderInput(session, "mc", value = 16)
      updateSliderInput(session, "q_max", value = 12)
    }
    if (input$scenario == "Flatter demand") {
      updateSliderInput(session, "a", value = 24)
      updateSliderInput(session, "b", value = 1)
      updateSliderInput(session, "mc", value = 12)
      updateSliderInput(session, "q_max", value = 18)
    }
    if (input$scenario == "Steeper demand") {
      updateSliderInput(session, "a", value = 24)
      updateSliderInput(session, "b", value = 3)
      updateSliderInput(session, "mc", value = 12)
      updateSliderInput(session, "q_max", value = 10)
    }
  }, ignoreInit = TRUE)
  
  results <- reactive({
    solve_market(
      a = input$a,
      b = input$b,
      mc = input$mc
    )
  })
  
  curves <- reactive({
    make_curves(
      a = input$a,
      b = input$b,
      mc = input$mc,
      q_max = input$q_max
    )
  })
  
  output$guided_path <- renderUI({
    if (!isTRUE(input$tutorial_mode)) {
      return(NULL)
    }
    
    div(
      class = "tutorial-box",
      div(class = "section-title", "Learning path."),
      tags$ol(
        tags$li("Read the demand curve and marginal cost line."),
        tags$li("Find the competitive outcome where price equals marginal cost."),
        tags$li("Find marginal revenue for monopoly."),
        tags$li("Find monopoly quantity where marginal revenue equals marginal cost."),
        tags$li("Move up to the demand curve to read monopoly price."),
        tags$li("Compare consumer surplus, monopoly profit, and deadweight loss.")
      )
    )
  })
  
  output$competition_plot <- renderPlot({
    r <- results()
    df <- curves()
    
    demand_label <- paste0("Demand. P = ", round(input$a, 1), " - ", round(input$b, 1), "Q")
    mc_label <- paste0("MC = ", round(input$mc, 1))
    
    show_cs <- input$highlight_region %in% c("Show all", "Consumer surplus only")
    
    cs_poly <- tibble(
      Q = c(0, r$q_comp, r$q_comp),
      P = c(input$a, r$p_comp, input$a - input$b * r$q_comp)
    )
    
    y_top <- max(df$Demand, input$mc, na.rm = TRUE) * 1.16
    
    p <- ggplot(df, aes(x = Q)) +
      geom_line(aes(y = Demand, color = demand_label), linewidth = 1.5) +
      geom_hline(aes(yintercept = input$mc, color = mc_label), linewidth = 1.5) +
      geom_point(aes(x = r$q_comp, y = r$p_comp), size = 4.2, color = "black") +
      geom_vline(xintercept = r$q_comp, linetype = "dotted", color = "gray30", linewidth = 1) +
      labs(
        title = "Long-Run Perfect Competition",
        subtitle = "Step 1 and Step 2. Price equals marginal cost.",
        x = "Quantity of T-Shirts, billions",
        y = "Price, dollars",
        color = NULL
      ) +
      scale_color_manual(
        values = setNames(
          c("firebrick4", "black"),
          c(demand_label, mc_label)
        )
      ) +
      coord_cartesian(
        xlim = c(0, input$q_max),
        ylim = c(0, y_top)
      ) +
      theme_minimal(base_size = 16) +
      theme(
        legend.position = "top",
        legend.text = element_text(size = 13, face = "bold", color = "#111111"),
        plot.title = element_text(face = "bold", size = 20, color = "#111111"),
        plot.subtitle = element_text(face = "bold", size = 14, color = "#222222"),
        axis.title = element_text(size = 15, face = "bold", color = "#111111"),
        axis.text = element_text(size = 13, face = "bold", color = "#111111")
      )
    
    if (show_cs) {
      p <- p +
        geom_polygon(
          data = cs_poly,
          aes(x = Q, y = P),
          fill = "#b9d0dc",
          color = NA,
          alpha = 0.95
        )
    }
    
    if (input$show_labels) {
      p <- p +
        annotate(
          "text",
          x = max(r$q_comp / 3, 0.9),
          y = min(r$p_comp + max(input$a - r$p_comp, 0) / 2, y_top - 1.8),
          label = paste0("CONSUMER SURPLUS\n", money_billions(r$cs_comp)),
          size = 5.1,
          fontface = "bold",
          color = "#112a34"
        ) +
        annotate(
          "label",
          x = min(r$q_comp + 1.6, input$q_max - 0.8),
          y = min(r$p_comp + 4.2, y_top - 2),
          label = paste0(
            "Competitive equilibrium\n",
            "Q = ", qty_billions(r$q_comp), "\n",
            "P = $", round(r$p_comp, 1)
          ),
          size = 4.7,
          fontface = "bold",
          label.size = 0.5
        )
    }
    
    p
  })
  
  output$monopoly_plot <- renderPlot({
    r <- results()
    df <- curves()
    
    demand_label <- paste0("Demand. P = ", round(input$a, 1), " - ", round(input$b, 1), "Q")
    mr_label <- paste0("MR = ", round(input$a, 1), " - ", round(2 * input$b, 1), "Q")
    mc_label <- paste0("MC = ", round(input$mc, 1))
    
    show_cs <- input$highlight_region %in% c("Show all", "Consumer surplus only")
    show_profit <- input$highlight_region %in% c("Show all", "Profit only")
    show_dwl <- input$highlight_region %in% c("Show all", "Deadweight loss only")
    
    cs_poly <- tibble(
      Q = c(0, r$q_mon, r$q_mon),
      P = c(input$a, r$p_mon, input$a - input$b * r$q_mon)
    )
    
    profit_poly <- tibble(
      Q = c(0, r$q_mon, r$q_mon, 0),
      P = c(input$mc, input$mc, r$p_mon, r$p_mon)
    )
    
    dwl_poly <- tibble(
      Q = c(r$q_mon, r$q_comp, r$q_mon),
      P = c(r$p_mon, input$mc, input$mc)
    )
    
    y_top <- max(df$Demand, df$MR, input$mc, na.rm = TRUE) * 1.16
    
    p <- ggplot(df, aes(x = Q)) +
      geom_line(aes(y = Demand, color = demand_label), linewidth = 1.5) +
      geom_line(aes(y = MR, color = mr_label), linewidth = 1.4, linetype = "dashed") +
      geom_hline(aes(yintercept = input$mc, color = mc_label), linewidth = 1.5) +
      geom_point(aes(x = r$q_mon, y = r$p_mon), size = 4.2, color = "black") +
      geom_point(aes(x = r$q_mon, y = r$mr_mon), size = 4.2, shape = 1, stroke = 1.4, color = "black") +
      geom_vline(xintercept = r$q_mon, linetype = "dotted", color = "gray30", linewidth = 1) +
      geom_hline(yintercept = r$p_mon, linetype = "dotted", color = "gray30", linewidth = 1) +
      labs(
        title = "Monopoly",
        subtitle = "Step 3 through Step 5. Use MR = MC, then move up to demand for price.",
        x = "Quantity of T-Shirts, billions",
        y = "Price, dollars",
        color = NULL
      ) +
      scale_color_manual(
        values = setNames(
          c("firebrick4", "purple4", "black"),
          c(demand_label, mr_label, mc_label)
        )
      ) +
      coord_cartesian(
        xlim = c(0, input$q_max),
        ylim = c(0, y_top)
      ) +
      theme_minimal(base_size = 16) +
      theme(
        legend.position = "top",
        legend.text = element_text(size = 13, face = "bold", color = "#111111"),
        plot.title = element_text(face = "bold", size = 20, color = "#111111"),
        plot.subtitle = element_text(face = "bold", size = 14, color = "#222222"),
        axis.title = element_text(size = 15, face = "bold", color = "#111111"),
        axis.text = element_text(size = 13, face = "bold", color = "#111111")
      )
    
    if (show_cs) {
      p <- p +
        geom_polygon(
          data = cs_poly,
          aes(x = Q, y = P),
          fill = "#c9d7f2",
          color = NA,
          alpha = 0.97
        )
    }
    
    if (show_profit) {
      p <- p +
        geom_polygon(
          data = profit_poly,
          aes(x = Q, y = P),
          fill = "#b7cb8f",
          color = NA,
          alpha = 0.97
        )
    }
    
    if (show_dwl) {
      p <- p +
        geom_polygon(
          data = dwl_poly,
          aes(x = Q, y = P),
          fill = "#efb07d",
          color = NA,
          alpha = 0.97
        )
    }
    
    if (input$show_competitive_reference) {
      p <- p +
        geom_vline(xintercept = r$q_comp, linetype = "dotted", color = "gray55", linewidth = 1) +
        annotate(
          "text",
          x = min(r$q_comp + 0.7, input$q_max - 0.7),
          y = max(input$mc - 2.1, 1.2),
          label = paste0("Competitive quantity\n", qty_billions(r$q_comp)),
          size = 4.6,
          fontface = "bold",
          color = "gray20"
        )
    }
    
    if (input$show_labels) {
      if (show_cs) {
        p <- p +
          annotate(
            "text",
            x = max(r$q_mon / 2, 0.7),
            y = min(r$p_mon + max(input$a - r$p_mon, 0) / 2, y_top - 1.8),
            label = paste0("CS\n", money_billions(r$cs_mon)),
            size = 5,
            fontface = "bold",
            color = "#112a34"
          )
      }
      
      if (show_profit) {
        p <- p +
          annotate(
            "text",
            x = max(r$q_mon / 2, 0.7),
            y = max((r$p_mon + input$mc) / 2, 1.5),
            label = paste0("PROFIT\n", money_billions(r$profit_mon)),
            size = 5,
            fontface = "bold",
            color = "#1d3414"
          )
      }
      
      if (show_dwl) {
        p <- p +
          annotate(
            "text",
            x = max(r$q_mon + (r$q_comp - r$q_mon) / 2, 0.9),
            y = max(input$mc + (r$p_mon - input$mc) / 2, 1.5),
            label = paste0("DWL\n", money_billions(r$dwl)),
            size = 5,
            fontface = "bold",
            color = "#7a3f07"
          )
      }
      
      p <- p +
        annotate(
          "label",
          x = min(r$q_mon + 1.7, input$q_max - 0.8),
          y = min(r$p_mon + 4.2, y_top - 2),
          label = paste0(
            "Monopoly outcome\n",
            "Q = ", qty_billions(r$q_mon), "\n",
            "P = $", round(r$p_mon, 1)
          ),
          size = 4.7,
          fontface = "bold",
          label.size = 0.5
        ) +
        annotate(
          "label",
          x = max(r$q_mon - 0.2, 0.9),
          y = max(r$mr_mon - 2.8, 1.6),
          label = paste0(
            "MR = MC\n",
            "Monopoly chooses Q = ", qty_billions(r$q_mon)
          ),
          size = 4.3,
          fontface = "bold",
          label.size = 0.5
        )
    }
    
    p
  })
  
  output$summary_table <- renderTable({
    r <- results()
    
    qty_change_pct <- if (r$q_comp > 0) {
      pct <- round(100 * (r$q_mon - r$q_comp) / r$q_comp, 0)
      paste0(qty_billions(r$q_comp), " to ", qty_billions(r$q_mon), " (", pct, "%)")
    } else {
      "NA"
    }
    
    price_ratio <- if (r$p_comp > 0) {
      pct <- round(100 * (r$p_mon - r$p_comp) / r$p_comp, 0)
      paste0("$", round(r$p_comp, 1), " to $", round(r$p_mon, 1), " (", pct, "%)")
    } else {
      "NA"
    }
    
    tibble(
      Measure = c("Quantity", "Price", "Consumer surplus", "Monopoly profit", "Deadweight loss"),
      Competition = c(
        qty_billions(r$q_comp),
        paste0("$", round(r$p_comp, 1)),
        money_billions(r$cs_comp),
        money_billions(0),
        money_billions(0)
      ),
      Monopoly = c(
        qty_billions(r$q_mon),
        paste0("$", round(r$p_mon, 1)),
        money_billions(r$cs_mon),
        money_billions(r$profit_mon),
        money_billions(r$dwl)
      ),
      Change = c(
        qty_change_pct,
        price_ratio,
        money_billions(r$cs_mon - r$cs_comp),
        money_billions(r$profit_mon),
        money_billions(r$dwl)
      ),
      Interpretation = c(
        "Monopoly restricts output.",
        "Consumers pay more under monopoly.",
        "Buyers lose value.",
        "Part of lost consumer surplus becomes profit.",
        "This is pure lost surplus."
      )
    )
  }, striped = TRUE, bordered = TRUE, spacing = "m", sanitize.text.function = function(x) x)
  
  output$bottom_note <- renderText({
    r <- results()
    cs_loss <- abs(r$cs_mon - r$cs_comp)
    
    paste0(
      "Same demand and same marginal cost. The only change is market structure. Consumer surplus falls by ",
      money_billions(cs_loss),
      ". Of that amount, ",
      money_billions(r$profit_mon),
      " becomes monopoly profit and ",
      money_billions(r$dwl),
      " is lost as deadweight loss."
    )
  })
  
  output$plain_language_summary <- renderUI({
    r <- results()
    
    div(
      class = "tutorial-box",
      div(class = "section-title", "Why this matters."),
      p(
        paste0(
          "Compared with perfect competition, monopoly reduces output from ",
          qty_billions(r$q_comp),
          " to ",
          qty_billions(r$q_mon),
          " and raises price from $",
          round(r$p_comp, 1),
          " to $",
          round(r$p_mon, 1),
          ". Consumers lose ",
          money_billions(abs(r$cs_mon - r$cs_comp)),
          " in surplus. Part of that loss becomes monopoly profit, equal to ",
          money_billions(r$profit_mon),
          ", while the rest, equal to ",
          money_billions(r$dwl),
          ", disappears because some mutually beneficial trades no longer happen."
        )
      )
    )
  })
  
  output$live_equations <- renderUI({
    div(
      class = "tutorial-box",
      div(class = "section-title", "1. Live equations."),
      p(paste0("Demand. P = ", round(input$a, 2), " - ", round(input$b, 2), "Q.")),
      p(paste0("Marginal revenue. MR = ", round(input$a, 2), " - ", round(2 * input$b, 2), "Q.")),
      p(paste0("Marginal cost. MC = ", round(input$mc, 2), ".")),
      p(paste0(
        "Competition rule. Set P = MC. So ",
        round(input$a, 2), " - ", round(input$b, 2), "Q = ", round(input$mc, 2), "."
      )),
      p(paste0(
        "Monopoly rule. Set MR = MC. So ",
        round(input$a, 2), " - ", round(2 * input$b, 2), "Q = ", round(input$mc, 2), "."
      ))
    )
  })
  
  output$step_by_step <- renderUI({
    r <- results()
    
    div(
      class = "tutorial-box",
      div(class = "section-title", "2. Step-by-step reasoning."),
      div(class = "step-title", "Step 1."),
      p(paste0(
        "Start with demand. The current demand curve is P = ",
        round(input$a, 2), " - ", round(input$b, 2), "Q."
      )),
      div(class = "step-title", "Step 2."),
      p(paste0(
        "Find the competitive outcome. In the long-run competitive model, price equals marginal cost. Solve ",
        round(input$a, 2), " - ", round(input$b, 2), "Q = ", round(input$mc, 2),
        ". This gives Qc = ", round(r$q_comp, 2), "."
      )),
      div(class = "step-title", "Step 3."),
      p(paste0(
        "Read competitive price. Pc = MC = ", round(r$p_comp, 2), "."
      )),
      div(class = "step-title", "Step 4."),
      p(paste0(
        "Find the monopoly quantity. Monopoly uses marginal revenue, not demand. Solve ",
        round(input$a, 2), " - ", round(2 * input$b, 2), "Q = ", round(input$mc, 2),
        ". This gives Qm = ", round(r$q_mon, 2), "."
      )),
      div(class = "step-title", "Step 5."),
      p(paste0(
        "Read monopoly price from demand. Pm = ",
        round(input$a, 2), " - ", round(input$b, 2), "(", round(r$q_mon, 2), ") = ",
        round(r$p_mon, 2), "."
      )),
      div(class = "step-title", "Step 6."),
      p("Compare the outcomes. Monopoly produces less, charges more, transfers some consumer surplus into profit, and creates deadweight loss.")
    )
  })
  
  output$what_changed_box <- renderUI({
    r <- results()
    
    msgs <- c()
    
    if (r$q_mon < r$q_comp) {
      msgs <- c(msgs, "Monopoly quantity is lower than competitive quantity because the monopolist stops where marginal revenue equals marginal cost.")
    }
    if (r$p_mon > r$p_comp) {
      msgs <- c(msgs, "Monopoly price is higher because monopoly output is lower, which pushes the chosen point up the demand curve.")
    }
    if (r$dwl > 0) {
      msgs <- c(msgs, "Deadweight loss is positive because some units that would be traded under competition are no longer sold under monopoly.")
    }
    if (input$a > 24) {
      msgs <- c(msgs, "Demand is above the baseline case, so buyers are willing to pay more and output tends to be higher.")
    }
    if (input$mc > 12) {
      msgs <- c(msgs, "Marginal cost is above the baseline case, so output tends to fall and price pressure rises.")
    }
    if (input$b < 2) {
      msgs <- c(msgs, "Demand is flatter than in the baseline case, which means quantity is more responsive to price.")
    }
    if (input$b > 2) {
      msgs <- c(msgs, "Demand is steeper than in the baseline case, which means quantity is less responsive to price.")
    }
    
    div(
      class = "tutorial-box",
      div(class = "section-title", "3. What changed and why."),
      tags$ul(lapply(msgs, tags$li))
    )
  })
  
  output$guided_activity <- renderUI({
    div(
      class = "activity-box",
      div(class = "section-title", "4. Try one change."),
      p("Move one slider and predict the result before looking at the graph."),
      tags$ul(
        tags$li("Raise demand intercept and predict what happens to quantity and price."),
        tags$li("Raise marginal cost and predict what happens to competitive quantity and monopoly quantity."),
        tags$li("Make demand flatter and predict how the gap between monopoly and competition changes.")
      )
    )
  })
  
  output$concept_explainer <- renderUI({
    div(
      class = "tutorial-box",
      div(class = "section-title", "Core ideas."),
      div(class = "explain-title", "Demand."),
      p("The demand curve shows the highest price consumers are willing to pay for each quantity. It slopes downward because buyers value additional units less."),
      div(class = "explain-title", "Perfect competition."),
      p("In the long-run textbook model used here, price equals marginal cost. That is why the competitive outcome is where the demand curve intersects MC."),
      div(class = "explain-title", "Monopoly."),
      p("A monopolist knows that selling more forces price down, so the relevant decision curve is marginal revenue. That is why monopoly chooses quantity where MR equals MC."),
      div(class = "explain-title", "Consumer surplus."),
      p("Consumer surplus is the area between the demand curve and the market price, up to the quantity sold. It measures how much value buyers receive above what they pay."),
      div(class = "explain-title", "Monopoly profit."),
      p("Monopoly profit is the area between monopoly price and marginal cost, up to monopoly quantity. In this simplified comparison, it is the transferred part of lost consumer surplus."),
      div(class = "explain-title", "Deadweight loss."),
      p("Deadweight loss is the surplus that disappears entirely because monopoly prevents some trades that would have helped both buyers and sellers."),
      div(class = "explain-title", "Why MR is below demand."),
      p("Demand tells you the price consumers will pay for a given quantity. Marginal revenue is lower because selling one more unit forces the monopolist to lower price on earlier units too.")
    )
  })
  
  output$common_mistakes <- renderUI({
    div(
      class = "mistake-box",
      div(class = "section-title", "Common mistakes."),
      tags$ul(
        tags$li("Mistake 1. Using demand instead of marginal revenue to choose monopoly quantity."),
        tags$li("Mistake 2. Forgetting that monopoly price is read from the demand curve after quantity is found."),
        tags$li("Mistake 3. Confusing transferred surplus with deadweight loss."),
        tags$li("Mistake 4. Assuming monopoly profit and deadweight loss are the same thing."),
        tags$li("Mistake 5. Forgetting that in this app the competitive benchmark is the long-run textbook case where price equals marginal cost.")
      )
    )
  })
  
  observeEvent(input$reveal_answers, {
    output$quiz_feedback <- renderUI({
      q1_correct <- identical(input$quiz_q1, "Lower")
      q2_correct <- identical(input$quiz_q2, "Higher")
      q3_correct <- identical(input$quiz_q3, "Positive")
      q4_correct <- identical(input$quiz_q4, "MR = MC")
      q5_correct <- identical(input$quiz_q5, "Demand")
      q6_correct <- identical(input$quiz_q6, "Because the monopolist must lower price to sell more output")
      q7_correct <- identical(input$quiz_q7, "Monopoly profit is a transfer, but deadweight loss is lost surplus")
      q8_correct <- identical(input$quiz_q8, "Competition")
      q9_correct <- identical(input$quiz_q9, "Because it blocks some mutually beneficial trades")
      
      score <- sum(
        q1_correct, q2_correct, q3_correct,
        q4_correct, q5_correct, q6_correct,
        q7_correct, q8_correct, q9_correct
      )
      
      div(
        class = "quiz-answer",
        p(paste0("Score. ", score, " out of 9.")),
        
        div(class = "subsection-title", "Level 1 feedback."),
        p(if (q1_correct) {
          "Question 1 is correct. Monopoly quantity is lower."
        } else {
          "Question 1 is not correct. Monopoly quantity is lower because the monopolist chooses output where MR equals MC, which occurs at a smaller quantity than the competitive outcome."
        }),
        p(if (q2_correct) {
          "Question 2 is correct. Monopoly price is higher."
        } else {
          "Question 2 is not correct. Monopoly price is higher because monopoly restricts output and then reads price from the demand curve."
        }),
        p(if (q3_correct) {
          "Question 3 is correct. Deadweight loss is positive."
        } else {
          "Question 3 is not correct. Deadweight loss is positive because some beneficial trades that would occur under competition disappear under monopoly."
        }),
        
        div(class = "subsection-title", "Level 2 feedback."),
        p(if (q4_correct) {
          "Question 4 is correct. A monopolist chooses quantity where MR equals MC."
        } else {
          "Question 4 is not correct. Demand does not determine monopoly quantity directly. The monopolist uses MR = MC to choose output."
        }),
        p(if (q5_correct) {
          "Question 5 is correct. After quantity is found, price is read from the demand curve."
        } else {
          "Question 5 is not correct. Students often confuse MR with demand here. MR is used to choose quantity, but price is read from demand."
        }),
        p(if (q6_correct) {
          "Question 6 is correct. MR lies below demand because selling an extra unit requires lowering price on earlier units too."
        } else {
          "Question 6 is not correct. MR is below demand because the monopolist must lower price to sell more output, and that lower price affects previous units as well."
        }),
        
        div(class = "subsection-title", "Level 3 feedback."),
        p(if (q7_correct) {
          "Question 7 is correct. Monopoly profit is a transfer from consumers, while deadweight loss is surplus that disappears entirely."
        } else {
          "Question 7 is not correct. Profit is not the same as deadweight loss. Profit is transferred surplus, while deadweight loss is pure lost surplus."
        }),
        p(if (q8_correct) {
          "Question 8 is correct. Competition maximizes total surplus in this model."
        } else {
          "Question 8 is not correct. In this textbook setup, the competitive outcome is the efficient benchmark because price equals marginal cost."
        }),
        p(if (q9_correct) {
          "Question 9 is correct. Monopoly creates deadweight loss by blocking some mutually beneficial trades."
        } else {
          "Question 9 is not correct. Deadweight loss comes from trades that no longer happen, not from profit itself."
        })
      )
    })
  })
  
  observeEvent(input$show_practice_answer, {
    output$practice_explanation <- renderUI({
      txt <- switch(
        input$practice_case,
        "Raise demand" = "When demand rises, both competition and monopoly typically sell more output. Prices also tend to rise. Monopoly still restricts output relative to competition.",
        "Raise marginal cost" = "When marginal cost rises, both competitive and monopoly quantity usually fall. Price pressure rises, and welfare shrinks.",
        "Flatten demand" = "When demand is flatter, quantity becomes more sensitive to price. The monopolist still restricts output, but the exact welfare effects depend on how much price changes.",
        "Steepen demand" = "When demand is steeper, buyers are less responsive to price. That can allow monopoly to maintain a larger price increase from restricting output."
      )
      
      div(
        class = "answer-box",
        p(txt)
      )
    })
  })
}

shinyApp(ui, server)