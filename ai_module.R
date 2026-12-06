# =============================================================================
# AI tab (Shiny module)  -  ethics statement, AI vs. us, reflections, contribution
#
#   source("ai_module.R")
#   UI    : ai_ui("ai")
#   Server: ai_server("ai")      (nothing reactive; kept for a uniform module API)
#
# HOW TO FILL IT IN: every member edits ONLY the "CONTENT" block below.
# Empty strings ("") are shown as blank boxes in the app.
# =============================================================================
library(shiny)

# ----------------------------- CONTENT (edit here) ----------------------------
ai_members <- c("Kim Seoyun", "Kim Tae Eun", "Lee Eunseo",
                "Yang Yoonyeong", "Keng Kit Wayne Wee")

# Signature text per member (typed name)
ai_signature <- setNames(ai_members, ai_members)

# What AI did / what we did, per app and per tab
ai_apps <- c("App 1: R Shiny", "App 2: Python")
ai_tabs <- c("PCA", "Data1", "Data2", "AI")
ai_summary <- lapply(setNames(ai_apps, ai_apps), function(a)
  lapply(setNames(ai_tabs, ai_tabs), function(t) list(ai = "", we = "")))
# example of filling one in:
# ai_summary[["App 1: R Shiny"]][["Data1"]] <- list(ai = "...", we = "...")

# Reflection (1-2 paragraphs each) and contribution, per member
ai_reflection   <- setNames(rep("", 5), ai_members)
ai_contribution <- setNames(rep("", 5), ai_members)
# -----------------------------------------------------------------------------

ai_statement <- paste(
  "We understand the rules on data and AI use for this project, including following the license and privacy rules of",
  "every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work",
  "may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility,",
  "and we agree to receive an F in this course if we have not.")

ai_css <- "
.ai-root{color:#1F2937}
.ai-root .nav-tabs{border-bottom:2px solid #E5E7EB;margin-bottom:18px}
.ai-root .nav-tabs>li>a{color:#6B7280;font-weight:600;border:none;padding:8px 14px}
.ai-root .nav-tabs>li.active>a,.ai-root .nav-tabs>li.active>a:hover{color:#70483C;background:#fff;border:none;border-bottom:3px solid #70483C}
.ai-root h3{font-weight:800;margin:6px 0 10px}
.ai-root h4{font-weight:700;margin:16px 0 8px;color:#70483C}
.ai-lead{font-size:15px;color:#4B5563;line-height:1.6;margin-bottom:14px}
.ai-quote{background:#FAFAFA;border:1px solid #E5E7EB;border-left:6px solid #70483C;border-radius:10px;padding:16px 20px;font-size:15px;line-height:1.7;font-style:italic}
.ai-sigs{display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px;margin-top:16px}
.ai-sig{background:#fff;border:1px solid #E5E7EB;border-radius:12px;padding:14px 16px}
.ai-sig .n{font-weight:700;margin-bottom:10px}
.ai-field{margin-top:10px}
.ai-field .k{font-size:11px;letter-spacing:.06em;text-transform:uppercase;color:#6B7280}
.ai-line{min-height:30px;border-bottom:1.5px solid #9CA3AF;padding:4px 2px;font-family:'Brush Script MT',cursive,serif;font-size:19px}
.ai-line.plain{font-family:inherit;font-size:14px}
.ai-grid{display:grid;grid-template-columns:1fr 1fr;gap:14px}
@media(max-width:700px){.ai-grid{grid-template-columns:1fr}}
.ai-col{background:#fff;border:1px solid #E5E7EB;border-radius:12px;padding:14px 16px;border-top:4px solid #F9C63D}
.ai-col.we{border-top-color:#48945C}
.ai-col .k{font-weight:700;margin-bottom:8px}
.ai-box{min-height:110px;border:1px dashed #D1D5DB;border-radius:8px;padding:10px;font-size:14px;line-height:1.6;white-space:pre-wrap;background:#FAFAFA}
.ai-box.empty:before{content:'To be written by the team';color:#9CA3AF}
.ai-member{background:#fff;border:1px solid #E5E7EB;border-radius:12px;padding:14px 18px;margin-bottom:14px;border-left:6px solid #70483C}
.ai-member .n{font-weight:700;margin-bottom:8px}
.ai-note{background:#FFFBEB;border-left:4px solid #F9C63D;border-radius:6px;padding:10px 14px;font-size:13px;margin:10px 0}
"

ai_box <- function(txt, extra = "") div(class = paste("ai-box", if (!nzchar(txt)) "empty", extra), txt)

ai_ui <- function(id) {
  ns <- NS(id)
  tagList(tags$style(HTML(ai_css)),
  div(class = "ai-root",
  tabsetPanel(id = ns("sec"),
    tabPanel("Ethics",
      h3("Ethics statement"),
      p(class = "ai-lead", "AI use is allowed in this project. Every member certifies the following statement by signing below."),
      div(class = "ai-quote", paste0("“", ai_statement, "”")),
      div(class = "ai-sigs", lapply(ai_members, function(m)
        div(class = "ai-sig", div(class = "n", m),
          div(class = "ai-field", div(class = "k", "Signature"),
              div(class = "ai-line plain", ai_signature[[m]])))))),
    tabPanel("What AI did / What we did",
      h3("AI vs. our own work"),
      p(class = "ai-lead", "A short summary for every tab of both apps: what AI helped with, and what we did ourselves."),
      lapply(ai_apps, function(a) tagList(
        h4(a),
        lapply(ai_tabs, function(t) tagList(
          tags$b(t),
          div(class = "ai-grid", style = "margin:6px 0 14px;",
            div(class = "ai-col", div(class = "k", "What AI did"), ai_box(ai_summary[[a]][[t]]$ai)),
            div(class = "ai-col we", div(class = "k", "What we did"), ai_box(ai_summary[[a]][[t]]$we)))))))),
    tabPanel("Reflection",
      h3("Reflections"),
      p(class = "ai-lead", "Each member writes one or two paragraphs: what AI helped with, where it failed, and what they learned."),
      lapply(ai_members, function(m)
        div(class = "ai-member", div(class = "n", m), ai_box(ai_reflection[[m]], "tall")))),
    tabPanel("Contribution",
      h3("Individual contributions"),
      p(class = "ai-lead", "Each member states exactly what they did."),
      lapply(ai_members, function(m)
        div(class = "ai-member", div(class = "n", m), ai_box(ai_contribution[[m]])))))))
}

ai_server <- function(id) moduleServer(id, function(input, output, session) invisible(NULL))
