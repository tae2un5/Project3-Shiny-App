# =============================================================================
# AI tab (Shiny module)  -  ethics statement, AI vs. us, reflections, contribution
#
#   source("ai_module.R")
#   UI    : ai_ui("ai")
#   Server: ai_server("ai")      (nothing reactive; kept for a uniform module API)
#
# Content for each member lives in the "CONTENT" block below.
# =============================================================================
library(shiny)

# ----------------------------- CONTENT (edit here) ----------------------------
ai_members <- c("Kim Seoyun", "Kim Tae Eun", "Lee Eunseo",
                "Yang Yoonyeong", "Keng Kit Wayne Wee")

# Signature text per member (typed name)
ai_signature <- setNames(ai_members, ai_members)

# What AI did / what we did, per member (each member's own words)
ai_did <- c(
  "Kim Seoyun" = paste("AI served as a technical support tool throughout the project. It helped generate and modify R code, explore possible analytical approaches, and implement interactive features in the Shiny application. It also assisted with identifying coding errors, improving visualizations, and developing the title-similarity robustness check."),
  "Kim Tae Eun" = paste("AI assisted with movie data preprocessing, refining analytical methodologies, and generating R code for statistical analysis and visualization. It also supported the interpretation of analytical results, debugging, and the implementation of the Shiny application's UI and interactive features."),
  "Lee Eunseo" = paste("AI supported the process by explaining how to download and preprocess the big data, identifying potential issues, and providing explanations and solutions when errors occurred. It also reviewed the EDA process and wrote code."),
  "Yang Yoonyeong" = paste("AI checked whether my ideas for the PCA analysis were feasible, drew several candidate versions of the 3D score maps I asked for, and checked whether the visualizations captured the analysis well enough."),
  "Keng Kit Wayne Wee" = paste("AI helped me to work through unfamiliar aspects of Streamlit, understanding and applying the Shiny implementations and identifying technical issues during the implementation.")
)
ai_we_did <- c(
  "Kim Seoyun" = paste("I took responsibility for shaping the research direction and making key analytical decisions throughout the project. I assessed whether the suggested methods were suitable for our data and research objectives, interpreted the findings beyond numerical results, and considered potential limitations in the analysis. I also reviewed and modified AI-generated code rather than relying on it directly. In addition, I decided how to present the findings, organized the analytical sections, and designed the overall user experience of the Shiny application."),
  "Kim Tae Eun" = paste("I refined the research questions and designed the overall analytical pipeline. I evaluated the validity of the criteria and methodologies used at each stage, considering not only quantitative results but also the meanings of the actual tags and the context in which the data was generated. I critically reviewed AI-generated outputs, refined the analytical direction, and determined the visualization strategies, application structure, and design to communicate the key findings effectively."),
  "Lee Eunseo" = paste("What I did was to design the overall EDA questions and analysis process, carry out the data download and preprocessing myself, and review and apply the AI's code and suggestions to fit our project."),
  "Yang Yoonyeong" = paste("I revised the PCA model and planned the new analysis: the three-part structure and the question of variance versus how well each PC separates the shoes. I generated the graphs in code, chose among the candidate versions, and checked the results and explanations against the real numbers."),
  "Keng Kit Wayne Wee" = paste("I worked on translating the analyses and Shiny application into the Python Streamlit application. I reviewed the existing Shiny implementations to better understand its analyses, interactions and visualisations to review and implement the code used to develop the Streamlit application. I made necessary adjustments across platforms to maintain consistency in the result, functionality and overall user experience.")
)

# Reflection (1-2 paragraphs each)
ai_reflection <- c(
  "Kim Seoyun" = paste("Working on this project helped me understand that meaningful data analysis involves more than applying statistical methods or creating visualizations. I learned to question whether the analytical methods were appropriate for the data and whether the results genuinely supported our research questions. I also experienced the importance of balancing analytical accuracy with practical constraints, particularly when adjusting the robustness check due to computation time. Most importantly, I developed a better understanding of how to turn complex analytical results into clear and meaningful insights through interactive visualizations."),
  "Kim Tae Eun" = paste("Through this project, I learned the importance of the entire analytical process, from defining research questions and designing appropriate methodologies to interpreting results, rather than simply visualizing data. I realized that instead of accepting AI-generated code and results without question, it is essential to understand and continuously evaluate the purpose and validity of each analytical step. I also learned that effectively communicating analytical findings requires considering not only the quality of individual visualizations but also the overall logical flow and the user's perspective."),
  "Lee Eunseo" = paste("AI was useful for saving time on technical obstacles. Furthermore, by asking the AI questions about parts I didn't understand, I felt that I was learning on my own. I found it beneficial to receive assistance from AI in the process of materializing ideas when I knew what I needed to do and had established them myself."),
  "Yang Yoonyeong" = paste(
    "AI helped me turn ideas into working plots quickly. When I wanted to see whether a 3D score map separates the shoes better than PC1 and PC2, it drew several candidate versions for me to compare, and it set up the train/test split and the accuracy checks. It also failed in ways I had to catch. Its first version was much more complicated than I could explain, with LDA and many sub-tabs, so I cut it back to what our PCA analysis needed. Some of its explanations did not match the numbers at first, and its first guess about which photos the new method fixed turned out to be wrong, so I learned to check every claim against the actual results.",
    "On the PCA side, I learned that keeping PC1 is not automatically the best or most accurate choice. PC1 explains the most variance, but it mostly measures how dark a shoe is, and the best three-axis map (PC2, PC3, PC6) did not use it at all. Choosing PCs by how well they separate the categories, not by variance alone, raised test accuracy from 74.0% to 79.0%, and there is still room to improve. Applying PCA to real data took more flexibility than the theory suggested: I had to keep questioning the default choice and try other ways of using the same components.",
    sep = "\n\n"),
  "Keng Kit Wayne Wee" = paste("I learned through this project that building an interactive data application involves way more than just simply reproducing the outputs of an analysis. Working on the Streamlit implementation made me think about how the same analysis and visualisations are maintained on different frameworks to preserve the intended functionality and UI. I also gained a deeper understanding of how different parts of analysis: PCA, data processing, visualisation and app design fits in a complete app.")
)

# Individual contributions
ai_contribution <- c(
  "Kim Seoyun" = paste(
    "- Examined relationships between movie dialogue, genre classifications, and tags to derive key findings.",
    "- Designed and implemented a robustness check to investigate the potential influence of title similarity on genre agreement.",
    "- Evaluated analytical outcomes and identified limitations to strengthen the interpretation of results.",
    sep = "\n"),
  "Kim Tae Eun" = paste(
    "- Led the in-depth analysis of the Beyond Genre movie data project and refined its research questions.",
    "- Designed data preprocessing criteria and analytical methodologies.",
    "- Reviewed and interpreted analytical results and identified key insights.",
    "- Designed interactive visualizations and structured the Full Analysis page to communicate findings.",
    "- Designed the overall Shiny application UI/UX and ensured visual consistency across tabs.",
    sep = "\n"),
  "Lee Eunseo" = paste("I was responsible for Data 2 (movie subtitles). I chose subtitles as the additional text dataset and linked it to MovieLens through IMDb IDs. I then ran the analysis (TF-IDF and SVD, an EDA of which movies have subtitles, and a comparison of genre, tags and dialogue against what viewers like together) and prepared the Data 2 tab."),
  "Yang Yoonyeong" = paste("Built the PCA tab of the R Shiny app and added its explanations and analysis."),
  "Keng Kit Wayne Wee" = paste(
    "- Developed and integrated the Python Streamlit version of the project based on the team's completed analyses and Shiny application.",
    "- Reviewed the Shiny application and translated its structure, visualizations, and interactive features into Streamlit.",
    "- Tested the Streamlit application against the Shiny version to check the consistency of analytical results, visualizations, and interaction and did the final integration and deployment.",
    sep = "\n")
)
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
      p(class = "ai-lead", "For every member: what AI helped with, and what we did ourselves."),
      lapply(ai_members, function(m) tagList(
        h4(m),
        div(class = "ai-grid", style = "margin:6px 0 14px;",
          div(class = "ai-col", div(class = "k", "What AI did"), ai_box(ai_did[[m]])),
          div(class = "ai-col we", div(class = "k", "What we did"), ai_box(ai_we_did[[m]])))))),
    tabPanel("Reflection",
      h3("Reflections"),
      p(class = "ai-lead", "What AI helped with, where it failed, and what each member learned."),
      lapply(ai_members, function(m)
        div(class = "ai-member", div(class = "n", m), ai_box(ai_reflection[[m]], "tall")))),
    tabPanel("Contribution",
      h3("Individual contributions"),
      p(class = "ai-lead", "What each member did."),
      lapply(ai_members, function(m)
        div(class = "ai-member", div(class = "n", m), ai_box(ai_contribution[[m]])))))))
}

ai_server <- function(id) moduleServer(id, function(input, output, session) invisible(NULL))
