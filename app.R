
# ══════════════════════════════════════
#  Student Performance Predictor
#  Simple · Pastel UI · Downloadable Report
# ══════════════════════════════════════

library(shiny)
library(randomForest)
library(dplyr)
library(ggplot2)

# ── Load models & data ─────────────────
model_reg <- readRDS("student_model_regression.rds")
model_cls <- readRDS("student_model_classification.rds")
feat_list <- readRDS("model_features.rds")

raw_data <- read.table("student-mat.csv", sep = ";",
                       header = TRUE, stringsAsFactors = TRUE)

app_data <- raw_data %>%
  mutate(
    pass          = factor(ifelse(G3 >= 10, "Pass", "Fail"), levels = c("Fail", "Pass")),
    alcohol_total = Dalc + Walc,
    parent_edu_avg = (Medu + Fedu) / 2,
    any_failure   = factor(ifelse(failures > 0, "Yes", "No"), levels = c("No", "Yes")),
    grade_trend   = G2 - G1
  )

# ── Build prediction row ───────────────
make_row <- function(input) {
  df <- app_data[1, feat_list, drop = FALSE]

  df$studytime   <- as.integer(input$studytime)
  df$failures    <- as.integer(input$failures)
  df$absences    <- as.integer(input$absences)
  df$traveltime  <- as.integer(input$traveltime)
  df$G1          <- as.integer(input$G1)
  df$G2          <- as.integer(input$G2)
  df$Medu        <- as.integer(input$Medu)
  df$Fedu        <- as.integer(input$Fedu)
  df$famrel      <- as.integer(input$famrel)
  df$freetime    <- as.integer(input$freetime)
  df$goout       <- as.integer(input$goout)
  df$Dalc        <- as.integer(input$Dalc)
  df$Walc        <- as.integer(input$Walc)
  df$health      <- as.integer(input$health)
  df$age         <- as.integer(input$age)

  sf <- function(col, val) factor(val, levels = levels(app_data[[col]]))
  df$sex       <- sf("sex",       input$sex)
  df$higher    <- sf("higher",    input$higher)
  df$internet  <- sf("internet",  input$internet)
  df$romantic  <- sf("romantic",  input$romantic)
  df$schoolsup <- sf("schoolsup", input$schoolsup)
  df$famsup    <- sf("famsup",    input$famsup)
  df$Mjob      <- sf("Mjob",      input$Mjob)
  df$Fjob      <- sf("Fjob",      input$Fjob)

  df$alcohol_total  <- as.integer(input$Dalc) + as.integer(input$Walc)
  df$parent_edu_avg <- (as.integer(input$Medu) + as.integer(input$Fedu)) / 2
  df$any_failure    <- factor(ifelse(as.integer(input$failures) > 0, "Yes", "No"),
                              levels = levels(app_data$any_failure))
  df$grade_trend    <- as.integer(input$G2) - as.integer(input$G1)
  df
}

# ── CSS ────────────────────────────────
css <- "
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600&display=swap');

* { box-sizing: border-box; margin: 0; padding: 0; }
body { background: #F0F4FF; font-family: 'Inter', sans-serif; color: #2D3748; }

.wrapper { max-width: 980px; margin: 32px auto; padding: 0 16px 60px; }

/* HEADER */
.header { text-align: center; margin-bottom: 32px; }
.header h1 { font-size: 24px; font-weight: 600; color: #3D4F7C; margin-bottom: 6px; }
.header p  { font-size: 13px; color: #7B8EBD; }

/* CARD */
.card {
  background: #fff;
  border-radius: 16px;
  padding: 24px 28px;
  box-shadow: 0 2px 12px rgba(100,120,180,0.08);
  margin-bottom: 20px;
}
.card-title {
  font-size: 13px; font-weight: 600;
  color: #5A6FA8; letter-spacing: .04em;
  text-transform: uppercase; margin-bottom: 18px;
  padding-bottom: 10px; border-bottom: 1.5px solid #EEF1FB;
}

/* GRID */
.grid-2 { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; }
.grid-3 { display: grid; grid-template-columns: 1fr 1fr 1fr; gap: 14px; }

/* TWO-COLUMN LAYOUT FIX */
.main-layout {
  display: grid;
  grid-template-columns: 360px 1fr;
  gap: 20px;
  align-items: start;
}
.main-layout > * {
  min-width: 0;
}

/* SHINY INPUTS */
.form-group { margin-bottom: 0 !important; }
.form-group label {
  font-size: 11px !important; font-weight: 500 !important;
  color: #8896BB !important; margin-bottom: 4px !important;
  display: block;
}
.form-control {
  background: #F7F9FF !important;
  border: 1.5px solid #DDE3F5 !important;
  border-radius: 10px !important;
  color: #2D3748 !important;
  font-size: 12px !important;
  height: 36px !important;
  padding: 4px 12px !important;
  transition: border .15s;
}
.form-control:focus {
  border-color: #A5B4E8 !important;
  outline: none !important;
  box-shadow: 0 0 0 3px rgba(165,180,232,0.18) !important;
}
select.form-control { padding: 4px 10px !important; }

/* SLIDERS — constrain to parent width */
.irs { width: 100% !important; }
.irs--shiny .irs-bar       { background: #A5B4E8; }
.irs--shiny .irs-handle    { background: #fff; border: 2px solid #7B8EBD; width: 18px; height: 18px; top: 22px; }
.irs--shiny .irs-single    { background: #7B8EBD; font-size: 10px; }
.irs--shiny .irs-line      { background: #DDE3F5; }
.irs--shiny .irs-min,
.irs--shiny .irs-max       { color: #B0BAD6; font-size: 9px; }
.irs                       { margin-bottom: 6px; }

/* Prevent slider widget from overflowing grid cells */
.shiny-input-container { width: 100% !important; max-width: 100% !important; }

/* RUN BUTTON */
.btn-run {
  background: linear-gradient(135deg, #7B8EBD, #A5B4E8) !important;
  color: #fff !important;
  border: none !important;
  border-radius: 12px !important;
  padding: 12px 0 !important;
  font-size: 14px !important;
  font-weight: 600 !important;
  width: 100% !important;
  cursor: pointer !important;
  letter-spacing: .02em;
  margin-top: 6px !important;
}
.btn-run:hover { opacity: .9; }

/* RESULT CARDS */
.result-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 16px; margin-bottom: 20px; }

.result-box {
  border-radius: 14px;
  padding: 20px 22px;
  text-align: center;
}
.result-box .r-label { font-size: 11px; font-weight: 500; margin-bottom: 8px; opacity: .75; }
.result-box .r-value { font-size: 36px; font-weight: 700; line-height: 1; }
.result-box .r-sub   { font-size: 11px; margin-top: 6px; opacity: .7; }

.box-blue   { background: #EEF2FF; color: #3D4F7C; }
.box-green  { background: #E8FBF3; color: #1E7A52; }
.box-red    { background: #FFF0F0; color: #B94040; }
.box-peach  { background: #FFF4EC; color: #9B5E2A; }

/* PROGRESS BAR */
.prog-wrap { margin-top: 14px; }
.prog-label {
  display: flex; justify-content: space-between;
  font-size: 11px; color: #8896BB; margin-bottom: 5px;
}
.prog-bg { background: #EEF1FB; border-radius: 99px; height: 8px; overflow: hidden; }
.prog-fill { height: 8px; border-radius: 99px; transition: width .4s ease; }
.prog-blue  { background: linear-gradient(90deg, #A5B4E8, #7B8EBD); }
.prog-green { background: linear-gradient(90deg, #6EE7B7, #34D399); }
.prog-red   { background: linear-gradient(90deg, #FCA5A5, #EF4444); }

/* DETAIL TABLE */
.dtable { width: 100%; border-collapse: collapse; font-size: 12px; }
.dtable td { padding: 7px 10px; border-bottom: 1px solid #EEF1FB; }
.dtable tr:last-child td { border-bottom: none; }
.dtable td:first-child { color: #8896BB; font-weight: 500; width: 45%; }
.dtable td:last-child  { color: #2D3748; font-weight: 500; }

/* DOWNLOAD */
.btn-dl {
  background: #fff !important;
  border: 1.5px solid #A5B4E8 !important;
  border-radius: 10px !important;
  color: #5A6FA8 !important;
  font-size: 12px !important;
  font-weight: 600 !important;
  padding: 10px 20px !important;
  cursor: pointer !important;
  display: inline-flex !important;
  align-items: center !important;
  gap: 6px !important;
  transition: background .15s !important;
}
.btn-dl:hover { background: #EEF2FF !important; }

/* BADGE */
.badge-pass { background:#E8FBF3; color:#1E7A52; padding:3px 12px;
              border-radius:99px; font-size:11px; font-weight:600; }
.badge-fail { background:#FFF0F0; color:#B94040; padding:3px 12px;
              border-radius:99px; font-size:11px; font-weight:600; }
.badge-na   { background:#F0F4FF; color:#7B8EBD; padding:3px 12px;
              border-radius:99px; font-size:11px; font-weight:600; }

/* PLACEHOLDER */
.placeholder {
  text-align: center; padding: 40px 0;
  color: #B0BAD6; font-size: 13px;
}
.placeholder .ph-icon { font-size: 40px; margin-bottom: 10px; }
"

# ── UI ─────────────────────────────────
ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  tags$div(class = "wrapper",

    # Header
    tags$div(class = "header",
      tags$h1("Student Performance Predictor"),
      tags$p("Enter student details below and click Predict to get the result")
    ),

    # ── FIXED: use class instead of inline style, add min-width:0 via CSS
    tags$div(class = "main-layout",

      # ── LEFT: Input form ──────────────
      tags$div(
        tags$div(class = "card",
          tags$div(class = "card-title", "Academic"),
          tags$div(class = "grid-2",
            sliderInput("G1", "G1 Score", 0, 20, 12, step=1, ticks=FALSE),
            sliderInput("G2", "G2 Score", 0, 20, 13, step=1, ticks=FALSE)
          ),
          tags$div(class = "grid-2",
            sliderInput("studytime", "Study Time (1–4)", 1, 4, 2, step=1, ticks=FALSE),
            sliderInput("failures",  "Past Failures",    0, 4, 0, step=1, ticks=FALSE)
          ),
          sliderInput("absences", "Absences", 0, 40, 4, step=1, ticks=FALSE),
          tags$div(class = "grid-2",
            selectInput("higher",    "Wants Higher Edu", c("yes","no"), "yes"),
            selectInput("schoolsup", "School Support",   c("no","yes"), "no")
          )
        ),

        tags$div(class = "card",
          tags$div(class = "card-title", "Family & Social"),
          tags$div(class = "grid-2",
            sliderInput("Medu", "Mother Edu (0–4)", 0, 4, 3, step=1, ticks=FALSE),
            sliderInput("Fedu", "Father Edu (0–4)", 0, 4, 3, step=1, ticks=FALSE)
          ),
          tags$div(class = "grid-2",
            selectInput("Mjob", "Mother Job",
              c("other","at_home","health","services","teacher"), "other"),
            selectInput("Fjob", "Father Job",
              c("other","at_home","health","services","teacher"), "other")
          ),
          tags$div(class = "grid-2",
            selectInput("famsup",   "Family Support",   c("yes","no"), "yes"),
            selectInput("romantic", "Romantic Relship",  c("no","yes"), "no")
          ),
          tags$div(class = "grid-2",
            sliderInput("famrel", "Family Relation (1–5)", 1, 5, 4, step=1, ticks=FALSE),
            sliderInput("goout",  "Going Out (1–5)",        1, 5, 3, step=1, ticks=FALSE)
          )
        ),

        tags$div(class = "card",
          tags$div(class = "card-title", "Lifestyle & Demographics"),
          tags$div(class = "grid-2",
            selectInput("sex",      "Sex",            c("F","M"),  "F"),
            selectInput("internet", "Internet",       c("yes","no"), "yes")
          ),
          tags$div(class = "grid-2",
            sliderInput("age",       "Age",            15, 22, 17, step=1, ticks=FALSE),
            sliderInput("traveltime","Travel Time (1–4)", 1, 4, 1, step=1, ticks=FALSE)
          ),
          tags$div(class = "grid-2",
            sliderInput("Dalc", "Workday Alcohol (1–5)", 1, 5, 1, step=1, ticks=FALSE),
            sliderInput("Walc", "Weekend Alcohol (1–5)", 1, 5, 1, step=1, ticks=FALSE)
          ),
          tags$div(class = "grid-2",
            sliderInput("freetime", "Free Time (1–5)", 1, 5, 3, step=1, ticks=FALSE),
            sliderInput("health",   "Health (1–5)",    1, 5, 4, step=1, ticks=FALSE)
          ),
          actionButton("predict", "Predict", class = "btn-run")
        )
      ),

      # ── RIGHT: Results ────────────────
      tags$div(
        uiOutput("results_panel")
      )
    )
  )
)

# ── SERVER ─────────────────────────────
server <- function(input, output, session) {

  result <- eventReactive(input$predict, {
    tryCatch({
      df      <- make_row(input)
      g3      <- round(predict(model_reg, newdata = df), 1)
      prob    <- round(predict(model_cls, newdata = df, type = "prob")[, "Pass"] * 100, 1)
      verdict <- ifelse(g3 >= 10, "Pass", "Fail")
      list(g3 = g3, prob = prob, verdict = verdict, ok = TRUE)
    }, error = function(e) {
      list(ok = FALSE, msg = conditionMessage(e))
    })
  })

  output$results_panel <- renderUI({

    # Before first click
    if (!isTruthy(input$predict)) {
      return(tags$div(class = "card",
        tags$div(class = "placeholder",
          tags$div(class = "ph-icon", "🎓"),
          tags$div("Fill in the student details on the left"),
          tags$div(style="margin-top:4px;font-size:12px;", "and click Predict to see results")
        )
      ))
    }

    r <- result()

    if (!r$ok) {
      return(tags$div(class = "card",
        tags$div(style="color:#B94040;font-size:13px;padding:20px 0;",
          paste("Error:", r$msg))
      ))
    }

    g3      <- r$g3
    prob    <- r$prob
    verdict <- r$verdict
    trend   <- as.integer(input$G2) - as.integer(input$G1)
    trend_lbl <- if (trend > 0) paste0("+", trend, " ↑") else if (trend < 0) paste0(trend, " ↓") else "0 →"

    box_verdict <- if (verdict == "Pass") "box-green" else "box-red"
    box_prob    <- if (prob >= 50) "box-green" else "box-red"
    badge_cls   <- if (verdict == "Pass") "badge-pass" else "badge-fail"
    prog_cls    <- if (prob >= 50) "prog-green" else "prog-red"

    tagList(

      # ── Top result boxes
      tags$div(class = "result-grid",
        tags$div(class = paste("result-box box-blue"),
          tags$div(class="r-label", "PREDICTED G3 SCORE"),
          tags$div(class="r-value", g3),
          tags$div(class="r-sub", "out of 20")
        ),
        tags$div(class = paste("result-box", box_verdict),
          tags$div(class="r-label", "VERDICT"),
          tags$div(class="r-value", verdict),
          tags$div(class="r-sub", paste0("threshold G3 ≥ 10"))
        )
      ),

      # ── Pass probability bar
      tags$div(class = "card",
        tags$div(class="card-title", "Pass Probability"),
        tags$div(class="prog-label",
          tags$span("0%"),
          tags$span(style="font-weight:600;font-size:13px;", paste0(prob, "%")),
          tags$span("100%")
        ),
        tags$div(class="prog-bg",
          tags$div(class=paste("prog-fill", prog_cls),
            style=paste0("width:", prob, "%;"))
        ),
        tags$div(style="margin-top:10px;font-size:11px;color:#8896BB;text-align:center;",
          paste0("The model estimates a ", prob, "% chance of passing the final exam"))
      ),

      # ── Student summary table
      tags$div(class = "card",
        tags$div(class="card-title", "Student Summary"),
        tags$table(class="dtable",
          tags$tr(tags$td("Name / ID"), tags$td("—")),
          tags$tr(tags$td("Sex"),        tags$td(input$sex)),
          tags$tr(tags$td("Age"),        tags$td(input$age)),
          tags$tr(tags$td("G1 Score"),   tags$td(input$G1)),
          tags$tr(tags$td("G2 Score"),   tags$td(input$G2)),
          tags$tr(tags$td("Grade Trend (G1→G2)"), tags$td(trend_lbl)),
          tags$tr(tags$td("Study Time"), tags$td(input$studytime, " / 4")),
          tags$tr(tags$td("Past Failures"), tags$td(input$failures)),
          tags$tr(tags$td("Absences"),   tags$td(input$absences)),
          tags$tr(tags$td("Higher Edu"), tags$td(input$higher)),
          tags$tr(tags$td("Internet"),   tags$td(input$internet)),
          tags$tr(tags$td("Mother Edu"), tags$td(input$Medu, " / 4")),
          tags$tr(tags$td("Father Edu"), tags$td(input$Fedu, " / 4")),
          tags$tr(tags$td("Family Rel."), tags$td(input$famrel, " / 5")),
          tags$tr(tags$td("Alcohol (wk)"), tags$td(input$Dalc, " / 5")),
          tags$tr(tags$td("Health"),     tags$td(input$health, " / 5")),
          tags$tr(
            tags$td("Predicted G3"),
            tags$td(tags$strong(style="font-size:15px;", g3))
          ),
          tags$tr(
            tags$td("Pass Probability"),
            tags$td(tags$strong(paste0(prob, "%")))
          ),
          tags$tr(
            tags$td("Result"),
            tags$td(tags$span(class=badge_cls, verdict))
          )
        ),
        tags$div(style="margin-top:16px;",
          downloadButton("dl_report", "Download PDF Report (with Charts)", class="btn-dl")
        )
      ),

      # ── Chart 1: Feature Importance
      tags$div(class = "card",
        tags$div(class="card-title", "📊 Top 10 Feature Importances"),
        plotOutput("plot_importance", height="280px")
      ),

      # ── Chart 2: G3 Score Distribution
      tags$div(class = "card",
        tags$div(class="card-title", "📈 G3 Score Distribution"),
        plotOutput("plot_dist", height="260px")
      ),

      # ── Chart 3: Student Profile vs Class Average
      tags$div(class = "card",
        tags$div(class="card-title", "🧑‍🎓 Student Profile vs Class Average"),
        plotOutput("plot_profile", height="260px")
      )
    )
  })

  # ── Helper: build the 3 ggplots ──────
  make_plots <- function(r_list, inp) {
    g3      <- r_list$g3
    prob    <- r_list$prob
    verdict <- r_list$verdict

    pal <- c("#A5B4E8", "#7B8EBD", "#DDE3F5")
    base_theme <- theme_minimal(base_family = "sans") +
      theme(plot.title   = element_text(size=11, face="bold", color="#3D4F7C"),
            axis.text    = element_text(size=9,  color="#5A6FA8"),
            axis.title   = element_text(size=9,  color="#7B8EBD"),
            panel.grid.major = element_line(color="#EEF1FB"),
            panel.grid.minor = element_blank())

    # Chart 1 – Feature Importance
    imp     <- importance(model_reg)
    imp_col <- if ("IncNodePurity" %in% colnames(imp)) "IncNodePurity" else colnames(imp)[1]
    imp_df  <- data.frame(Feature    = rownames(imp),
                          Importance = imp[, imp_col],
                          stringsAsFactors = FALSE)
    imp_df  <- imp_df[order(imp_df$Importance, decreasing=TRUE)[1:10], ]
    p1 <- ggplot(imp_df, aes(x=reorder(Feature, Importance), y=Importance)) +
      geom_col(fill=pal[1], width=0.65) +
      coord_flip() +
      labs(title="Top 10 Feature Importances (Random Forest)",
           x=NULL, y="Importance") +
      base_theme

    # Chart 2 – G3 Score Distribution with predicted score
    p2 <- ggplot(app_data, aes(x=G3)) +
      geom_histogram(binwidth=1, fill=pal[3], color=pal[2], boundary=0) +
      geom_vline(xintercept=g3, color="#E05C5C", linewidth=1.2, linetype="dashed") +
      annotate("label", x=g3, y=Inf, label=paste0("Predicted: ", g3),
               vjust=1.4, size=3, color="#E05C5C", fill="white", label.size=0.3) +
      labs(title="G3 Score Distribution (Training Data)",
           x="G3 Score", y="Count") +
      base_theme

    # Chart 3 – Student profile vs class average (normalised)
    metrics  <- c("Study Time","Absences","Failures","Health","Go Out","Free Time")
    s_vals   <- c(inp$studytime/4, min(inp$absences,40)/40,
                  inp$failures/4,  inp$health/5,
                  inp$goout/5,     inp$freetime/5)
    a_vals   <- c(mean(app_data$studytime)/4, mean(app_data$absences)/40,
                  mean(app_data$failures)/4,  mean(app_data$health)/5,
                  mean(app_data$goout)/5,     mean(app_data$freetime)/5)
    prof_df  <- data.frame(
      Metric = rep(metrics, 2),
      Value  = c(s_vals, a_vals),
      Group  = rep(c("This Student","Class Avg"), each=6)
    )
    p3 <- ggplot(prof_df, aes(x=Metric, y=Value, fill=Group)) +
      geom_col(position="dodge", width=0.6) +
      scale_fill_manual(values=c("This Student"=pal[1], "Class Avg"=pal[3])) +
      scale_y_continuous(labels=scales::percent_format(accuracy=1), limits=c(0,1)) +
      labs(title="Student Profile vs Class Average (Normalised)",
           x=NULL, y="Normalised Value", fill=NULL) +
      base_theme +
      theme(legend.position="top")

    list(p1=p1, p2=p2, p3=p3)
  }

  # ── Render plots on screen ───────────
  output$plot_importance <- renderPlot({
    req(input$predict, result()$ok)
    make_plots(result(), input)$p1
  }, bg="white")

  output$plot_dist <- renderPlot({
    req(input$predict, result()$ok)
    make_plots(result(), input)$p2
  }, bg="white")

  output$plot_profile <- renderPlot({
    req(input$predict, result()$ok)
    make_plots(result(), input)$p3
  }, bg="white")

  # ── Download PDF report with charts ──
  output$dl_report <- downloadHandler(
    filename = function() {
      paste0("student_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf")
    },
    content = function(file) {
      r         <- result()
      g3        <- r$g3
      prob      <- r$prob
      verdict   <- r$verdict
      trend     <- as.integer(input$G2) - as.integer(input$G1)
      trend_lbl <- if (trend > 0) paste0("+", trend) else as.character(trend)
      plots     <- make_plots(r, input)

      pdf(file, width=10, height=7.5, title="Student Performance Report")

      # ── Page 1: Text summary
      plot.new()
      txt <- c(
        "STUDENT PERFORMANCE PREDICTION REPORT",
        paste0("Generated : ", format(Sys.time(), "%d %B %Y, %H:%M:%S")),
        "Model     : Random Forest (ntree=500, mtry=10)",
        "",
        "--- STUDENT DETAILS ---",
        paste0("Sex: ", input$sex, "   Age: ", input$age,
               "   Internet: ", input$internet,
               "   Higher Edu: ", input$higher),
        "",
        "--- ACADEMIC PROFILE ---",
        paste0("G1: ", input$G1, "/20   G2: ", input$G2,
               "/20   Trend: ", trend_lbl,
               "   Study Time: ", input$studytime, "/4"),
        paste0("Past Failures: ", input$failures,
               "   Absences: ", input$absences,
               "   School Support: ", input$schoolsup),
        "",
        "--- FAMILY BACKGROUND ---",
        paste0("Mother Edu: ", input$Medu, "/4   Father Edu: ", input$Fedu,
               "/4   Mother Job: ", input$Mjob, "   Father Job: ", input$Fjob),
        paste0("Family Support: ", input$famsup,
               "   Family Rel: ", input$famrel, "/5"),
        "",
        "--- LIFESTYLE ---",
        paste0("Romantic: ", input$romantic,
               "   Going Out: ", input$goout, "/5",
               "   Free Time: ", input$freetime, "/5"),
        paste0("Workday Alcohol: ", input$Dalc, "/5",
               "   Weekend Alcohol: ", input$Walc, "/5",
               "   Health: ", input$health, "/5"),
        "",
        "==============================",
        "PREDICTION RESULTS",
        "==============================",
        paste0("Predicted G3   : ", g3, " / 20"),
        paste0("Pass Probability: ", prob, "%"),
        paste0("Verdict        : ", verdict, "   (threshold: G3 >= 10)"),
        "",
        if (verdict == "Pass")
          ">> This student is predicted to PASS the final exam."
        else
          ">> This student is AT RISK of failing. Early intervention recommended."
      )
      y_pos <- seq(0.97, 0.97 - (length(txt)-1)*0.042, length.out=length(txt))
      for (i in seq_along(txt)) {
        bold <- grepl("^(STUDENT|Generated|Model|---|====|Predicted|Pass Prob|Verdict|>>)", txt[i])
        text(0.05, y_pos[i], txt[i], adj=c(0,1), cex=0.78,
             font=if(bold) 2 else 1,
             col=if(grepl("^>>", txt[i])) "#3D4F7C" else "#2D3748")
      }

      # ── Pages 2-4: Charts
      print(plots$p1)
      print(plots$p2)
      print(plots$p3)

      dev.off()
    }
  )
}

shinyApp(ui = ui, server = server)