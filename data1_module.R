# =============================================================================
# Data1 tab - "Beyond Genres: Full analysis" (Shiny module)
# MovieLens 32M | Genre vs. audience tags | Per-user Ridge prediction
#
#   source("data1_module.R")   # also sources data1_findings_module.R
#   UI    : data1_ui("data1")
#   Server: data1_server("data1")
#
# Reads ONLY pre-computed small files from data1/ (CSV + RDS). No model is
# re-fitted inside the app.
# Packages: shiny, data.table, ggplot2, scales
# =============================================================================
library(shiny); library(data.table); library(ggplot2); library(scales)
source("data1_findings_module.R")

d1_col <- list(red = "#CC2027", green = "#48945C", yellow = "#F9C63D",
               brown = "#70483C", grey = "#D1D5DB", ink = "#1F2937")
d1_model_cols <- c(Baseline = "#9CA3AF", Genre = "#F9C63D",
                   Tag = "#CC2027", `Genre + Tag` = "#70483C")
d1_fmt <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")

d1_css <- "
.d1-root{font-family:inherit;color:#1F2937}
.d1-root .nav-tabs{border-bottom:2px solid #E5E7EB;margin-bottom:18px}
.d1-root .nav-tabs>li>a{color:#6B7280;font-weight:600;border:none;border-radius:8px 8px 0 0;padding:8px 14px}
.d1-root .nav-tabs>li.active>a,.d1-root .nav-tabs>li.active>a:hover{color:#CC2027;background:#fff;border:none;border-bottom:3px solid #CC2027}
.d1-root h3{font-weight:800;margin:6px 0 10px}
.d1-root h4{font-weight:700;margin:18px 0 8px;color:#70483C}
.d1-lead{font-size:15px;color:#4B5563;line-height:1.6;margin-bottom:14px}
.d1-cards{display:flex;gap:12px;flex-wrap:wrap;margin:12px 0}
.d1-card{flex:1;min-width:150px;background:#fff;border:1px solid #E5E7EB;border-radius:12px;padding:12px 16px;border-top:4px solid #CC2027}
.d1-card.g{border-top-color:#48945C}.d1-card.y{border-top-color:#F9C63D}.d1-card.b{border-top-color:#70483C}
.d1-card .l{font-size:12px;color:#6B7280}.d1-card .v{font-size:26px;font-weight:800;line-height:1.2}.d1-card .s{font-size:12px;color:#6B7280}
.d1-rq{display:flex;gap:12px;flex-wrap:wrap}
.d1-rq>div{flex:1;min-width:220px;background:#FAFAFA;border:1px solid #E5E7EB;border-radius:12px;padding:12px 14px}
.d1-rq b{color:#CC2027}
.d1-box{background:#FFFBEB;border-left:4px solid #F9C63D;border-radius:6px;padding:10px 14px;margin:10px 0;font-size:14px}
.d1-flow{display:flex;gap:8px;flex-wrap:wrap;align-items:stretch;margin:10px 0}
.d1-step{flex:1;min-width:140px;text-align:center;background:#fff;border:1px solid #E5E7EB;border-radius:12px;padding:12px 8px}
.d1-step .v{font-size:22px;font-weight:800;color:#CC2027}.d1-step .l{font-size:12px;color:#6B7280}
.d1-arrow{align-self:center;color:#9CA3AF;font-size:20px}
.d1-foot{font-size:12px;color:#6B7280;margin-top:6px}
.d1-take{background:#fff;border:1px solid #E5E7EB;border-left:6px solid #CC2027;border-radius:10px;padding:12px 16px;margin:10px 0}
.d1-take b{color:#CC2027}
.d1-root table.d1-tbl{width:100%;border-collapse:collapse;font-size:13px}
.d1-root table.d1-tbl th{background:#F3F4F6;text-align:left;padding:6px 10px;border-bottom:2px solid #E5E7EB}
.d1-root table.d1-tbl td{padding:6px 10px;border-bottom:1px solid #E5E7EB}
"

d1_card <- function(l, v, s = NULL, cls = "") div(class = paste("d1-card", cls),
  div(class = "l", l), div(class = "v", v), if (!is.null(s)) div(class = "s", s))
d1_theme <- function() theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"),
        legend.position = "bottom")
d1_tbl <- function(df) {
  tags$table(class = "d1-tbl",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i)
      tags$tr(lapply(df[i, ], function(x) tags$td(as.character(x)))))))
}

d1_env <- new.env(parent = emptyenv())
d1_load <- function(dir = "data1") {
  if (!is.null(d1_env$d) && identical(d1_env$dir, dir)) return(d1_env$d)
  rd <- function(f) { p <- file.path(dir, f)
    if (file.exists(p)) as.data.frame(fread(p)) else NULL }
  d <- list(summary = rd("step11_model_summary.csv"),
            boot = rd("step11_bootstrap_intervals.csv"),
            strata = rd("step11_strata_summary.csv"),
            paired = rd("step11_paired_differences.csv"),
            cfg10 = rd("step10_config_summary.csv"),
            lam = rd("step10_lambda_boundary_frequency.csv"),
            val91 = rd("step91_candidate_validation_summary.csv"),
            pareto = rd("pareto_results.csv"),
            conc = rd("concentration_summary.csv"),
            feat = rd("final_feature_summary.csv"),
            split = rd("step78_split_summary.csv"),
            genre = rd("genre_summary.csv"))
  d1_env$d <- d; d1_env$dir <- dir; d
}

d1_missing <- function(msg) div(class = "d1-box", msg)

# ------------------------------------------------------------------ UI -----
data1_ui <- function(id, data_dir = "data1") {
  ns <- NS(id); d <- d1_load(data_dir)
  pc <- if (!is.null(d$pareto)) d$pareto else NULL
  tagList(tags$style(HTML(d1_css)),
  div(class = "d1-root",
  tabsetPanel(id = ns("sec"),
  # 01 -----------------------------------------------------------------------
  tabPanel("01 Overview",
    h3("Do audience tags predict taste better than genres?"),
    p(class = "d1-lead", "Genres are broad labels set by the platform. Tags are words that real viewers attach to movies. Using MovieLens 32M, we test whether tag features predict an individual user's ratings better than genre features, and whether tags add anything on top of genre."),
    div(class = "d1-cards",
      d1_card("Movies", "87,585"), d1_card("Ratings", "32,000,204", cls = "g"),
      d1_card("Users", "200,948", cls = "y"), d1_card("Unique tags", "131,664", "~2M tag records", cls = "b")),
    h4("Research questions"),
    div(class = "d1-rq",
      div(tags$b("RQ1 "), "How do genres relate to ratings?"),
      div(tags$b("RQ2 "), "How do audience tags describe movies within a genre?"),
      div(tags$b("RQ3 "), "How do tags relate to ratings?"),
      div(tags$b("RQ4 "), "Does Tag / Genre + Tag predict a user's ratings better than Genre alone?")),
    div(class = "d1-box", "Sections 02-03 explore the data (RQ1-RQ3). Sections 04-06 answer RQ4 with a fair, per-user prediction experiment. Section 07 summarizes.")),
  # 02 -----------------------------------------------------------------------
  tabPanel("02 Genres & Tags", findings_ui(ns("find"), data_dir)),
  # 03 -----------------------------------------------------------------------
  tabPanel("03 Tag Features",
    h3("Turning raw tags into usable features"),
    p(class = "d1-lead", "Most of the 131,664 tags are rare and often written by one person. We keep tags used on enough movies by enough different authors, then compare 30 filter candidates."),
    h4("Rare tags and single-author tags"),
    selectInput(ns("conc_x"), "Show", c("Tag retention (% of tags kept)" = "tag_retention",
      "Mean share of one user's tag uses" = "mean_user_share",
      "% of tags with one author > 50%" = "pct_share_above_50"), width = "340px"),
    plotOutput(ns("conc_plot"), height = 300),
    p(class = "d1-foot", "x = minimum number of movies a tag must appear on."),
    h4("30 filter candidates (min movies x min authors)"),
    fluidRow(
      column(4, sliderInput(ns("f_mov"), "Min movies per tag", min = 10, max = 100, value = 30, step = 10, ticks = FALSE),
             selectInput(ns("f_usr"), "Min authors per tag", c(5, 10, 20, 30, 50, 100), selected = 5)),
      column(8, uiOutput(ns("f_cards")))),
    plotOutput(ns("pareto_plot"), height = 360),
    p(class = "d1-foot", "Each dot is a candidate. Red = non-dominated (27 of 30); grey = dominated (N02, N04, N08). Dominated = another candidate keeps more tags and has more concentrated authors at no cost.")),
  # 04 -----------------------------------------------------------------------
  tabPanel("04 Fair Experiment",
    h3("A fair comparison for every user"),
    p(class = "d1-lead", "All models see the same movies, the same users and the same split; only the features differ."),
    h4("Common sample"), uiOutput(ns("funnel")),
    h4("Three feature sets"),
    div(class = "d1-rq",
      div(tags$b("Genre "), "19 binary genre flags"),
      div(tags$b("Tag "), "4,185 binary tag flags (candidate N13)"),
      div(tags$b("Genre + Tag "), "4,204 features combined")),
    h4("Prediction target and split"),
    div(class = "d1-box", "Each user's ratings are centered by that user's own Train mean, so models only learn what is above or below the user's usual taste. Ratings are split 60 / 20 / 20 into Train / Validation / Test."),
    plotOutput(ns("split_plot"), height = 260),
    h4("Model"),
    div(class = "d1-box", "One Ridge regression per user (glmnet, alpha = 0, binary raw features, no standardization). The penalty lambda is chosen on Validation from an 80-point grid between 1e-6 and 1e3. Baseline = predict the user's Train mean (centered value 0).")),
  # 05 -----------------------------------------------------------------------
  tabPanel("05 Model Selection",
    h3("Choosing the tag filter"),
    p(class = "d1-lead", "Selection used only Validation data. The Test set stayed untouched until the final run."),
    uiOutput(ns("sel_flow")),
    h4("Validation RMSE by tag filter"),
    plotOutput(ns("val_plot"), height = 320),
    h4("Validation comparison (100 pilot users)"),
    plotOutput(ns("cfg_plot"), height = 300),
    tags$details(tags$summary("Lambda boundary audit"),
      p(class = "d1-foot", "Share of per-user fits whose chosen lambda hit the lower or upper edge of the grid."),
      plotOutput(ns("lam_plot"), height = 260))),
  # 06 -----------------------------------------------------------------------
  tabPanel("06 Final Results",
    h3("Frozen Test evaluation (1,000 users)"),
    fluidRow(
      column(3, radioButtons(ns("metric"), "Metric",
        c("User-macro RMSE (primary)" = "user_macro_rmse", "Pooled RMSE" = "pooled_rmse",
          "User-macro MAE" = "user_macro_mae", "Pooled MAE" = "pooled_mae"))),
      column(9, plotOutput(ns("final_plot"), height = 320))),
    uiOutput(ns("final_cards")),
    h4("How each user changed"),
    fluidRow(
      column(4, selectInput(ns("cmp"), "Comparison", NULL)),
      column(8, plotOutput(ns("paired_plot"), height = 280))),
    uiOutput(ns("win_text")),
    h4("Bootstrap 95% intervals"),
    plotOutput(ns("boot_plot"), height = 220),
    p(class = "d1-foot", "Paired bootstrap, 2,000 resamples within five activity strata. Exploratory; no multiplicity adjustment."),
    h4("By user activity"),
    plotOutput(ns("strata_plot"), height = 320),
    p(class = "d1-foot", "Q1 = least active users, Q5 = most active.")),
  # 07 -----------------------------------------------------------------------
  tabPanel("07 Conclusion",
    h3("What we learned"),
    p(class = "d1-lead", "Short answer: yes. What viewers say about a movie in tags predicts an individual's ratings better than the platform's genre labels do."),
    uiOutput(ns("concl_cards")),
    h4("Answers to the research questions"),
    d1_tbl(data.frame(
      Question = c("RQ1 Genre and ratings", "RQ2 Tags within a genre", "RQ3 Tags and ratings", "RQ4 Prediction"),
      Answer = c("Genre differences exist, but users vary: about 73% of users rated their own favorite genre higher in Test (Finding A).",
                 "Movies of the same genre are described by very different tags, so tags add detail genres miss (Finding B).",
                 "Movies with a given tag tend to differ in average rating from those without it, even after accounting for popularity (Finding C).",
                 "Tag features beat Genre by 5.9% in user-macro RMSE; Genre + Tag adds only 0.34% over Tag."))),
    h4("The result in one picture"),
    fluidRow(
      column(6, plotOutput(ns("concl_red"), height = 280)),
      column(6, plotOutput(ns("concl_strata"), height = 280))),
    p(class = "d1-foot", "Left: error reduction vs the user-mean baseline. Right: how much Tag beats Genre, by user activity (Q1 least active, Q5 most active)."),
    h4("Three takeaways"),
    div(class = "d1-take", tags$b("1. Tags beat genres. "), "78% of users got better predictions with tags than with genres, and the paired 95% interval stays below zero."),
    div(class = "d1-take", tags$b("2. Tags carry most of the signal. "), "Tag-only reaches roughly 95% of the gain that Genre + Tag achieves over Genre."),
    div(class = "d1-take", tags$b("3. Heavy users gain most. "), "More ratings let a user's model learn more from tags: the Tag-vs-Genre gain grows from about 5% to 7.7%."),
    h4("Why it matters"),
    tags$ul(
      tags$li("Recommenders and catalog pages could use audience tags as richer descriptors than a few fixed genres."),
      tags$li("Filtering rare and single-author tags is enough to keep a compact, useful feature set (4,185 tags)."),
      tags$li("A simple, interpretable per-user model is already enough to show the effect.")),
    h4("Limitations"),
    tags$ul(
      tags$li("Only movies with both genre and tag records, and users with enough ratings, are compared; cold-start cases are not covered."),
      tags$li("Tags are user-written and noisy; the filter choice (N13) shapes the result."),
      tags$li("1,000 sampled users; bootstrap intervals are exploratory with no multiplicity adjustment."),
      tags$li("Prediction accuracy here is not causal evidence that tags change how people rate.")),
    h4("Future work"),
    tags$ul(
      tags$li("Handle new users and untagged movies."),
      tags$li("Try non-linear models and tag embeddings."),
      tags$li("Combine with subtitle/dialogue signals from the Data2 tab."))))))
}

# --------------------------------------------------------------- server ----
data1_server <- function(id, data_dir = "data1") {
  moduleServer(id, function(input, output, session) {
    findings_server("find", data_dir)
    d <- d1_load(data_dir)
    need <- function(x) shiny::validate(shiny::need(!is.null(x), "Data file not found in data1/."))

    # 03
    output$conc_plot <- renderPlot({ need(d$conc)
      df <- d$conc; y <- input$conc_x; df$y <- df[[y]]
      ggplot(df, aes(factor(min_movies), y)) +
        geom_col(fill = d1_col$red, width = .6) +
        geom_text(aes(label = round(y, 1)), vjust = -.4, size = 3.6) +
        labs(x = "Minimum movies per tag", y = NULL) + d1_theme() })
    sel_cand <- reactive({ need(d$pareto)
      p <- d$pareto; p[p$min_movies == input$f_mov & p$min_users == as.numeric(input$f_usr), ][1, ] })
    output$f_cards <- renderUI({ s <- sel_cand()
      div(class = "d1-cards", d1_card("Candidate", s$candidate),
        d1_card("Tags kept", d1_fmt(s$remaining_tags), paste0(round(s$tag_retention, 1), "% of tags")),
        d1_card("Movies kept", paste0(round(s$movie_retention, 1), "%"), cls = "g"),
        d1_card("Status", ifelse(isTRUE(as.logical(s$is_pareto)), "Non-dominated", "Dominated"), cls = "y")) })
    output$pareto_plot <- renderPlot({ need(d$pareto)
      p <- d$pareto; s <- sel_cand()
      p$dom <- ifelse(as.logical(p$is_pareto), "Non-dominated", "Dominated")
      ggplot(p, aes(application_retention, pct_share_above_50 / 100)) +
        geom_point(aes(color = dom), size = 3, alpha = .85) +
        geom_point(data = s, shape = 21, size = 7, stroke = 1.5, color = d1_col$ink, fill = NA) +
        geom_text(aes(label = candidate), vjust = -1, size = 3) +
        scale_color_manual(values = c(`Non-dominated` = d1_col$red, Dominated = d1_col$grey), name = NULL) +
        scale_y_continuous(labels = percent) +
        labs(x = "Tag applications kept (%)", y = "Tags with one author > 50% of uses") + d1_theme() })

    # 04
    output$funnel <- renderUI({ need(d$feat); need(d$split)
      f <- d$feat[d$feat$candidate == "N13", ]
      st <- function(v, l) div(class = "d1-step", div(class = "v", v), div(class = "l", l))
      div(class = "d1-flow", st("87,585", "movies in MovieLens"), div(class = "d1-arrow", "→"),
        st(d1_fmt(f$movies_with_both), "have genre and tag (N13)"), div(class = "d1-arrow", "→"),
        st("38,560", "common movies (N30 tag ∩ genre)"), div(class = "d1-arrow", "→"),
        st(d1_fmt(d$split$users[1]), "users with enough ratings")) })
    output$split_plot <- renderPlot({ need(d$split)
      s <- d$split; s$split <- factor(tools::toTitleCase(s$split), c("Train", "Validation", "Test"))
      ggplot(s, aes(split, ratings, fill = split)) + geom_col(width = .6) +
        geom_text(aes(label = d1_fmt(ratings)), vjust = -.4) +
        scale_fill_manual(values = c(Train = d1_col$red, Validation = d1_col$yellow, Test = d1_col$green), guide = "none") +
        scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M"), expand = expansion(mult = c(0, .12))) +
        labs(x = NULL, y = "Ratings") + d1_theme() })

    # 05
    output$sel_flow <- renderUI({
      st <- function(v, l) div(class = "d1-step", div(class = "v", v), div(class = "l", l))
      div(class = "d1-flow", st("30", "filter candidates"), div(class = "d1-arrow", "→"),
        st("4", "shortlisted (N01, N05, N07, N13)"), div(class = "d1-arrow", "→"),
        st("N13", "selected: 30 movies, 5 authors, 4,185 tags")) })
    output$val_plot <- renderPlot({ need(d$val91)
      v <- d$val91; v <- v[order(v$user_macro_rmse), ]; v$candidate <- factor(v$candidate, rev(v$candidate))
      v$sel <- v$candidate == "N13"
      ggplot(v, aes(user_macro_rmse, candidate, fill = sel)) + geom_col() +
        scale_fill_manual(values = c(`TRUE` = d1_col$red, `FALSE` = d1_col$grey), guide = "none") +
        coord_cartesian(xlim = c(min(v$user_macro_rmse) - .002, max(v$user_macro_rmse) + .001)) +
        labs(x = "Validation user-macro RMSE (lower is better)", y = NULL) + d1_theme() })
    output$cfg_plot <- renderPlot({ need(d$cfg10)
      v <- d$cfg10; v$fam <- sub("GenrePlusTag", "Genre + Tag", v$family)
      v$fam <- factor(v$fam, c("Genre", "Tag", "Genre + Tag"))
      ggplot(v, aes(reorder(config, -user_macro_rmse), user_macro_rmse, fill = fam)) + geom_col() + coord_flip() +
        scale_fill_manual(values = d1_model_cols[c("Genre", "Tag", "Genre + Tag")], name = NULL) +
        coord_flip(ylim = c(min(v$user_macro_rmse) - .005, max(v$user_macro_rmse) + .002)) +
        labs(x = NULL, y = "Validation user-macro RMSE") + d1_theme() })
    output$lam_plot <- renderPlot({ need(d$lam)
      l <- melt(as.data.table(d$lam), id.vars = "config", measure.vars = c("lower_boundary_pct", "upper_boundary_pct"))
      ggplot(l, aes(config, value, fill = variable)) + geom_col(position = "dodge") +
        scale_fill_manual(values = c(lower_boundary_pct = d1_col$yellow, upper_boundary_pct = d1_col$brown),
                          labels = c("Lower edge", "Upper edge"), name = NULL) +
        labs(x = NULL, y = "% of fits") + d1_theme() + theme(axis.text.x = element_text(angle = 30, hjust = 1)) })

    # 06
    long_sum <- reactive({ need(d$summary); s <- d$summary
      m <- input$metric; b <- s[[paste0("baseline_", m)]][1]
      data.frame(model = factor(c("Baseline", "Genre", "Tag", "Genre + Tag"), names(d1_model_cols)),
                 value = c(b, s[[m]][s$config == "Genre"], s[[m]][s$config == "Tag_N13"],
                           s[[m]][s$config == "GenrePlusTag_N13"])) })
    output$final_plot <- renderPlot({ v <- long_sum()
      ggplot(v, aes(model, value, fill = model)) + geom_col(width = .65) +
        geom_text(aes(label = sprintf("%.4f", value)), vjust = -.4, fontface = "bold") +
        scale_fill_manual(values = d1_model_cols, guide = "none") +
        coord_cartesian(ylim = c(min(v$value) * .8, max(v$value) * 1.03)) +
        labs(x = NULL, y = "Test error (lower is better)") + d1_theme() })
    output$final_cards <- renderUI({ v <- long_sum(); g <- v$value[2]
      pct <- function(x) paste0(sprintf("%.2f", (g - x) / g * 100), "% lower")
      div(class = "d1-cards", d1_card("Genre vs Baseline", paste0(sprintf("%.2f", (v$value[1] - g) / v$value[1] * 100), "%"), "error reduction", cls = "y"),
        d1_card("Tag vs Genre", pct(v$value[3]), cls = ""), d1_card("Genre + Tag vs Genre", pct(v$value[4]), cls = "b"),
        d1_card("Test rows", "46,371", "1,000 users", cls = "g")) })
    observe({ req(d$paired)
      ch <- unique(d$paired$comparison); updateSelectInput(session, "cmp", choices = ch, selected = ch[1]) })
    pdat <- reactive({ req(input$cmp, d$paired); p <- d$paired; p[p$comparison == input$cmp, ] })
    output$paired_plot <- renderPlot({ p <- pdat()
      ggplot(p, aes(rmse_difference)) +
        geom_histogram(bins = 50, fill = d1_col$red, color = "white") +
        geom_vline(xintercept = 0, linetype = "dashed") +
        geom_vline(xintercept = mean(p$rmse_difference), color = d1_col$brown, linewidth = 1) +
        labs(x = "Per-user RMSE difference (negative = first model better)", y = "Users") + d1_theme() })
    output$win_text <- renderUI({ p <- pdat(); n <- nrow(p); w <- sum(p$rmse_difference < 0)
      div(class = "d1-box", sprintf("%s of %s users (%.1f%%) improved. Mean difference %.4f.",
        d1_fmt(w), d1_fmt(n), w / n * 100, mean(p$rmse_difference))) })
    output$boot_plot <- renderPlot({ need(d$boot); b <- d$boot
      ggplot(b, aes(mean_difference, comparison)) +
        geom_vline(xintercept = 0, linetype = "dashed") +
        geom_errorbarh(aes(xmin = lower_95, xmax = upper_95), height = .2, linewidth = 1, color = d1_col$red) +
        geom_point(size = 3.5, color = d1_col$brown) +
        labs(x = "Mean user-macro RMSE difference (95% CI)", y = NULL) + d1_theme() })
    output$strata_plot <- renderPlot({ need(d$strata); s <- d$strata
      s$model <- factor(c(Genre = "Genre", Tag_N13 = "Tag", GenrePlusTag_N13 = "Genre + Tag")[s$config], names(d1_model_cols))
      s$q <- paste0("Q", s$stratum)
      ggplot(s, aes(q, user_macro_rmse, fill = model)) + geom_col(position = "dodge") +
        scale_fill_manual(values = d1_model_cols, name = NULL) +
        coord_cartesian(ylim = c(min(s$user_macro_rmse) - .05, max(s$user_macro_rmse) + .01)) +
        labs(x = "Activity stratum", y = "User-macro RMSE") + d1_theme() })
    # 07
    output$concl_cards <- renderUI({ need(d$summary); s <- d$summary
      g <- s$user_macro_rmse[s$config == "Genre"]; t <- s$user_macro_rmse[s$config == "Tag_N13"]
      c2 <- s$user_macro_rmse[s$config == "GenrePlusTag_N13"]
      div(class = "d1-cards",
        d1_card("Tag vs Genre", sprintf("-%.1f%%", (g - t) / g * 100), "user-macro RMSE"),
        d1_card("Users improved", "78.1%", "781 of 1,000", cls = "g"),
        d1_card("Tag + Genre vs Tag", sprintf("-%.2f%%", (t - c2) / t * 100), "small extra gain", cls = "y"),
        d1_card("Most active users", "-7.7%", "Tag vs Genre, Q5", cls = "b")) })
    output$concl_red <- renderPlot({ need(d$summary); s <- d$summary; b <- s$baseline_user_macro_rmse[1]
      v <- data.frame(model = factor(c("Genre", "Tag", "Genre + Tag"), names(d1_model_cols)),
        red = (b - c(s$user_macro_rmse[s$config == "Genre"], s$user_macro_rmse[s$config == "Tag_N13"],
                     s$user_macro_rmse[s$config == "GenrePlusTag_N13"])) / b)
      ggplot(v, aes(model, red, fill = model)) + geom_col(width = .6) +
        geom_text(aes(label = percent(red, .1)), vjust = -.4, fontface = "bold") +
        scale_fill_manual(values = d1_model_cols, guide = "none") +
        scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .15))) +
        labs(x = NULL, y = "Error reduction vs baseline") + d1_theme() })
    output$concl_strata <- renderPlot({ need(d$strata); s <- d$strata
      g <- s[s$config == "Genre", ]; t <- s[s$config == "Tag_N13", ]
      v <- data.frame(q = paste0("Q", g$stratum), red = (g$user_macro_rmse - t$user_macro_rmse[match(g$stratum, t$stratum)]) / g$user_macro_rmse)
      ggplot(v, aes(q, red)) + geom_col(fill = d1_col$red, width = .6) +
        geom_text(aes(label = percent(red, .1)), vjust = -.4, fontface = "bold") +
        scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .15))) +
        labs(x = "Activity stratum", y = "Tag vs Genre error reduction") + d1_theme() })
  })
}
