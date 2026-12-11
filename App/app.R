suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(bsicons)
  library(plotly)
  library(dplyr)
  library(caret)
  library(ranger)
})

read_asset <- function(f) read.csv(file.path("assets", f), check.names = FALSE, stringsAsFactors = FALSE)

eda_rates   <- read_asset("eda_rates.csv")
eda_dist    <- read_asset("eda_distribution.csv")
eda_pairs   <- read_asset("eda_pairs.csv")
level_order <- read_asset("eda_level_order.csv")
flow        <- read_asset("sample_flow.csv")

board    <- read_asset("stepC_cv_leaderboard.csv")
test_all <- read_asset("test_all_models.csv")
folds    <- read_asset("stepC_fold_auc.csv")
roc_pts  <- read_asset("test_roc_points.csv")
hist_tab <- read_asset("test_score_histogram.csv")
ci       <- read_asset("test_winner_metrics_ci.csv")
cm       <- read_asset("test_confusion_matrix.csv")
thr      <- read_asset("threshold_curve_oof.csv")
subg     <- read_asset("test_subgroups.csv")
imp      <- read_asset("permutation_importance.csv")
sens     <- read_asset("sensitivity_checks.csv")
diffs    <- read_asset("test_auc_differences.csv")
rel      <- read_asset("test_reliability.csv")
protocol <- read_asset("locked_protocol.csv")
members  <- if (file.exists("assets/group_members.csv")) read_asset("group_members.csv") else NULL

bundle <- readRDS("model/locked_model.rds")
for (p in bundle$model$modelInfo$library) suppressPackageStartupMessages(library(p, character.only = TRUE))

winner     <- bundle$winner
get_ci     <- function(m, col = "Estimate") ci[[col]][ci$Metric == m]
all_row    <- eda_rates[eda_rates$Sex == "All" & eda_rates$Residence == "All" & eda_rates$Age_group == "All", ]
overall_all <- all_row$Rate[all_row$Variable == "all"]

# Pages: machine learning (always visible) and data analysis (after "Show more")
ml_pages <- list(
  c("ml_overview",   "Model overview",              "cpu"),
  c("ml_compare",    "Compare 16 models",           "trophy"),
  c("ml_test",       "Locked test result",          "clipboard-check"),
  c("ml_threshold",  "Cut-off explorer",            "sliders"),
  c("ml_fair",       "Subgroups & importance",      "people"),
  c("predict_class", "Predict: employed or not",    "person-check"),
  c("predict_risk",  "Predict: unemployment risk",  "speedometer"),
  c("help",          "Method, limits & team",       "question-circle"))
ml_pages[[2]][2] <- paste("Compare", nrow(board), "models")
eda_pages <- list(
  c("exec",   "Executive summary",     "speedometer2"),
  c("who",    "Who is unemployed?",    "person-x"),
  c("skills", "Education & skills",    "mortarboard"),
  c("geo",    "Geography",             "geo-alt"),
  c("unemp",  "Unemployed youth",      "hourglass-split"),
  c("jobs",   "Employed youth",        "briefcase"),
  c("house",  "Household & time use",  "house-door"))

# Characteristics offered on "Who is unemployed?"
who_vars <- c("Sex" = "sex", "Age group" = "age_group", "Education level" = "education_level",
              "Residence" = "residence", "Province" = "province", "Marital status" = "marital_status",
              "Education track" = "education_track", "TVET training" = "tvet_training",
              "Relationship to head" = "household_relationship", "Currently a student" = "current_student",
              "Field of education" = "field_of_education", "Disability" = "disability",
              "Migration status" = "migration_status", "Lighting source" = "lighting_source")
pair_vars <- unique(eda_pairs$Variable_1)


# =============================================================================
# 2. Theme
# =============================================================================
app_theme <- bs_theme(version = 5, primary = "#2C7A7B", secondary = "#051650",
                      base_font = font_collection("Inter", "Segoe UI", "Roboto", "Arial", "sans-serif"),
                      "border-radius" = "8px")


# =============================================================================
# 3. User interface
# =============================================================================
filter_select <- function(id, label, choices) selectInput(id, label, choices = c("All", choices), selected = "All")

side_panel <- sidebar(
  width = 280, open = "desktop",
  div(class = "side-snapshot",
      div(class = "snap-head", bs_icon("cpu-fill"), " Locked model"),
      div(class = "snap-rate", winner),
      div(class = "snap-label", sprintf("test ROC AUC %s, threshold %s", f3(get_ci("ROC_AUC")), bundle$threshold))),
  div(class = "side-section", "Machine learning"),
  div(class = "nav-menu", lapply(seq_along(ml_pages), function(i)
    menu_item(ml_pages[[i]][1], ml_pages[[i]][2], ml_pages[[i]][3], active = i == 1))),
  tags$button(id = "btn-more", class = "btn btn-show-more", onclick = "toggleEda()",
              bs_icon("grid-3x3-gap-fill"), span(id = "btn-more-label", "Show more: data analysis")),
  div(id = "eda-section", style = "display:none",
      div(class = "side-section", "Data analysis"),
      div(class = "nav-menu", lapply(eda_pages, function(p) menu_item(p[1], p[2], p[3]))),
      div(class = "side-section", bs_icon("funnel-fill"), " Dashboard filters"),
      div(class = "filter-box",
          filter_select("f_sex", "Sex", level_order$Level[level_order$Variable == "sex"]),
          filter_select("f_res", "Residence", level_order$Level[level_order$Variable == "residence"]),
          filter_select("f_age", "Age group", level_order$Level[level_order$Variable == "age_group"]),
          div(class = "side-snapshot small-snap",
              div(class = "snap-rate", textOutput("snap_rate", inline = TRUE)),
              div(class = "snap-label", "unemployed in this selection"),
              div(class = "snap-label", textOutput("snap_n", inline = TRUE))),
          div(class = "filter-note", "Filters apply to the data-analysis pages only.")))
)

# ---- Machine-learning pages ---------------------------------------------------
page_ml_overview <- tagList(
  page_banner("Machine learning: overview", "Can routinely recorded characteristics tell unemployed from employed youth?"),
  page_intro(p(
    "We trained", tags$b(nrow(board) - 1, "algorithms"), "plus a majority-class baseline with", tags$b("caret"),
    "to classify youth (16-30) in the labour force as", tags$b("Employed"), "or", tags$b("Unemployed"), ".",
    "Households were never split between training and test data, and every choice (features, class balance,",
    "model, calibration, threshold) followed rules written before training and was locked before the test.")),
  div(class = "kpi-strip", layout_column_wrap(width = 1/4, fill = FALSE,
    kpi_hero("cpu-fill", "k_m_model", "Locked model"),
    kpi_hero("activity", "k_m_auc", "Test ROC AUC"),
    kpi_hero("person-check-fill", "k_m_recall", "Unemployed found (recall)"),
    kpi_hero("shield-check", "k_m_spec", "Employed correctly cleared"))),
  layout_columns(col_widths = c(7, 5),
    dash_box("How the data were used", "diagram-3", tags$img(src = "fig_validation_design.png", class = "img-fluid")),
    dash_box("The locked choices", "lock-fill", teal = TRUE, uiOutput("t_protocol"))),
  dash_box("The story in four lines", "journal-text", uiOutput("ml_story"))
)

page_ml_compare <- tagList(
  page_banner("Compare the models", "Every algorithm on the same household-grouped folds and the same test households"),
  page_intro(p("The winner was chosen on the", tags$b("training folds"), "(mean cross-validated ROC AUC; the most",
               "interpretable model within 0.005 of the best). The test columns are shown", tags$b("after"), "the lock and",
               "were not used to choose. Each model is scored at its own threshold (best F1 on its out-of-fold training scores).")),
  dash_box("Model comparison on the test set (PyCaret-style)", "table", uiOutput("t_compare"), insight_id = "i_compare"),
  layout_columns(col_widths = c(6, 6),
    dash_box("Cross-validation vs test ROC AUC", "bar-chart-steps", teal = TRUE, plotlyOutput("c_compare", height = 430)),
    dash_box("ROC AUC on each of the 5 CV folds", "arrow-repeat", plotlyOutput("c_folds", height = 430))),
  layout_columns(col_widths = c(6, 6),
    dash_box("ROC curves on the test set", "graph-up-arrow", teal = TRUE,
             selectizeInput("roc_models", NULL, choices = test_all$Model, multiple = TRUE, width = "100%",
                            selected = head(test_all$Model[test_all$Model != "Dummy (majority)"], 5),
                            options = list(placeholder = "Choose models")),
             plotlyOutput("c_roc_all", height = chart_h)),
    dash_box(paste("Is", winner, "really better? (paired bootstrap, Holm)"), "plus-slash-minus",
             uiOutput("t_diffs"), insight_id = "i_diffs"))
)

page_ml_test <- tagList(
  page_banner("Locked test result", paste("One evaluation of", winner, "on", format(sum(cm[, 2:3]), big.mark = ","), "held-out records")),
  page_intro(p("The test households were never used for training, tuning, calibration or the threshold.",
               "Intervals come from a household-cluster bootstrap (1,000 resamples of whole households).")),
  layout_columns(col_widths = c(5, 7),
    dash_box("Performance with 95% intervals", "clipboard-data", uiOutput("t_ci")),
    dash_box(paste("Confusion matrix at the locked threshold", bundle$threshold), "grid-fill", teal = TRUE,
             uiOutput("m_confusion"), insight_id = "i_confusion")),
  layout_columns(col_widths = c(4, 4, 4),
    dash_box("ROC curve", "graph-up-arrow", plotlyOutput("c_roc_win", height = 320)),
    dash_box("Test scores by actual status", "bar-chart-fill", teal = TRUE, plotlyOutput("c_hist", height = 320)),
    dash_box("Calibration: predicted vs observed", "bullseye", plotlyOutput("c_cal", height = 320)))
)

page_ml_threshold <- tagList(
  page_banner("Cut-off explorer", "What happens if the model flags more or fewer people?"),
  page_intro(p("Move the cut-off and see the trade-off between finding unemployed youth (recall) and raising false alarms.",
               "This page uses the", tags$b("out-of-fold training predictions"), "on purpose: choosing a cut-off by looking",
               "at the test set would make the test result optimistic. The locked cut-off", tags$b(bundle$threshold),
               "maximised F1 on these predictions.")),
  layout_columns(col_widths = c(6, 6),
    dash_box("Confusion matrix at your cut-off (training, out-of-fold)", "grid-fill",
             sliderInput("cut", "Cut-off: a risk at or above this means 'Unemployed'", min = min(thr$Threshold),
                         max = max(thr$Threshold), value = bundle$threshold, step = 0.005, width = "100%"),
             uiOutput("m_cut_confusion"), uiOutput("m_cut_chips"), insight_id = "i_cut"),
    dash_box("Recall, precision and F1 by cut-off", "graph-down", teal = TRUE, plotlyOutput("c_thr", height = 420)))
)

page_ml_fair <- tagList(
  page_banner("Subgroups & importance", "Does the model work equally well for everyone, and what does it rely on?"),
  layout_columns(col_widths = c(7, 5),
    dash_box("Test performance by sex and residence (95% intervals)", "people-fill", plotlyOutput("c_sub", height = 380),
             insight_id = "i_sub"),
    dash_box("Subgroup table", "table", teal = TRUE, uiOutput("t_sub"))),
  layout_columns(col_widths = c(7, 5),
    dash_box("Which variables matter most? (permutation importance)", "list-ol", teal = TRUE,
             plotlyOutput("c_imp", height = 440), insight_id = "i_imp"),
    dash_box("Sensitivity checks", "shield-shaded", uiOutput("t_sens"),
             p(class = "table-note", "Refits with the locked tuning: without sex, and with folds that hold out whole",
               "survey areas (PSUs).")))
)

predict_intro <- p(class = "muted", "Describe a young person in the labour force. The prediction updates as you change the profile.",
                   "This is an educational demonstration of the model, not a decision about a real person.")

page_predict_class <- tagList(
  page_banner("Predict: employed or unemployed?", paste("The locked", winner, "gives a yes/no answer at its locked cut-off")),
  card(class = "dash-box calc-box", full_screen = TRUE,
       card_header(bs_icon("person-check-fill"), "Enter the person's details"),
       card_body(layout_columns(col_widths = c(8, 4),
         div(predict_intro, profile_form("pc", bundle, eda_rates)),
         div(class = "calc-result", h6("Prediction"), uiOutput("pc_result"),
             h6(class = "mt-3", "Where this profile falls"), plotlyOutput("c_pc_bar", height = 150),
             uiOutput("pc_explain")))))
)

page_predict_risk <- tagList(
  page_banner("Predict: unemployment risk", "The probability that a person with this profile is unemployed"),
  card(class = "dash-box calc-box", full_screen = TRUE,
       card_header(bs_icon("speedometer"), "Enter the person's details"),
       card_body(layout_columns(col_widths = c(7, 5),
         div(predict_intro, profile_form("pr", bundle, eda_rates)),
         div(class = "calc-result", h6("Risk of unemployment"), plotlyOutput("c_gauge", height = 220),
             uiOutput("pr_verdict"))))),
  layout_columns(col_widths = c(6, 6),
    dash_box("Same profile at other ages", "graph-up", plotlyOutput("c_age_curve", height = 300)),
    dash_box("Same profile with another education level", "mortarboard", teal = TRUE,
             plotlyOutput("c_edu_whatif", height = 300)))
)

page_help <- tagList(
  page_banner("Method, limits & team", "How to read the results, what they cannot say, and who did the work"),
  layout_columns(col_widths = c(6, 6),
    dash_box("Glossary", "book", tags$dl(class = "glossary",
      tags$dt("ROC AUC"), tags$dd("Chance that the model scores a random unemployed record above a random employed one. 0.5 = guessing, 1 = perfect."),
      tags$dt("Recall (sensitivity)"), tags$dd("Share of unemployed records the model finds."),
      tags$dt("Specificity"), tags$dd("Share of employed records the model correctly leaves out."),
      tags$dt("Precision"), tags$dd("Of the records the model flags, the share that are really unemployed."),
      tags$dt("F1"), tags$dd("Balance of precision and recall (their harmonic mean)."),
      tags$dt("Kappa / MCC"), tags$dd("Agreement with the truth beyond chance; 0 = no better than chance."),
      tags$dt("Average precision"), tags$dd("Summary of the precision-recall curve. No skill = the share unemployed (about 15%)."),
      tags$dt("Calibration"), tags$dd("Whether a 20% risk really means about 20 unemployed out of 100 similar records."),
      tags$dt("Why is accuracy not the target?"), tags$dd("Saying 'employed' for everybody is 85% accurate but finds nobody."))),
    dash_box("Method and limits", "exclamation-triangle", teal = TRUE, tags$ul(
      tags$li("Data: NISR Rwanda Labour Force Survey 2025 (public-use file); youth 16-30 in the labour force."),
      tags$li("All numbers describe the", tags$b("analytical sample"), "(person-records), not national rates: no survey weights."),
      tags$li("Validation keeps households together; the test set is internal (same survey year)."),
      tags$li("Associations only: no variable is shown to", tags$i("cause"), "unemployment."),
      tags$li("The predictions are modest (ROC AUC about 0.67). Use them to understand groups, never to judge an individual."),
      tags$li("Two protocol amendments are disclosed in the report: province instead of district, and 15 instead of 8 algorithms."),
      tags$li("The app contains no record-level survey data.")))),
  dash_box("Group members", "people-fill", uiOutput("t_members"))
)

# ---- Data-analysis pages --------------------------------------------------------
page_exec <- tagList(
  page_banner("Executive summary", "Youth employment at a glance - Labour Force Survey 2025 (sample)"),
  page_intro(p("Shares of unemployed records in the analytical sample. Use the filters in the sidebar.",
               "Groups with fewer than 30 records are suppressed.")),
  div(class = "kpi-strip", layout_column_wrap(width = 1/4, fill = FALSE,
    kpi_hero("people-fill", "k_e_records", "Records in the selection"),
    kpi_hero("person-x-fill", "k_e_rate", "Share unemployed"),
    kpi_hero("gender-female", "k_e_female", "Women unemployed"),
    kpi_hero("gender-male", "k_e_male", "Men unemployed"))),
  layout_columns(col_widths = c(6, 6),
    dash_box("By education level", "mortarboard-fill", plotlyOutput("c_exec_edu", height = chart_h), insight_id = "i_exec_edu"),
    dash_box("By age group", "calendar3", teal = TRUE, plotlyOutput("c_exec_age", height = chart_h))),
  layout_columns(col_widths = c(6, 6),
    dash_box("By province", "geo-alt-fill", teal = TRUE, plotlyOutput("c_exec_prov", height = chart_h)),
    dash_box("By relationship to the household head", "house-fill", plotlyOutput("c_exec_rel", height = chart_h)))
)

page_who <- tagList(
  page_banner("Who is unemployed?", "Compare unemployment across any characteristic, alone or split by a second one"),
  layout_columns(col_widths = c(4, 4, 4),
    selectInput("who_x", "Characteristic", choices = who_vars, selected = "education_level"),
    selectInput("who_by", "Split by (optional)", choices = c("No split" = "none", who_vars[who_vars %in% pair_vars])),
    div(class = "filter-note muted", "A split uses all records (the sidebar filters do not apply to two-way tables).")),
  layout_columns(col_widths = c(7, 5),
    dash_box("Share unemployed", "bar-chart-fill", plotlyOutput("c_who", height = 400), insight_id = "i_who"),
    dash_box("Counts and margins", "table", teal = TRUE, uiOutput("t_who")))
)

page_skills <- tagList(
  page_banner("Education & skills", "Schooling, field of study and technical training (TVET)"),
  layout_columns(col_widths = c(6, 6),
    dash_box("Education level", "mortarboard-fill", plotlyOutput("c_sk_level", height = chart_h), insight_id = "i_sk_level"),
    dash_box("Education track", "signpost-split", teal = TRUE, plotlyOutput("c_sk_track", height = chart_h))),
  layout_columns(col_widths = c(6, 6),
    dash_box("Field of education", "book-half", teal = TRUE, plotlyOutput("c_sk_field", height = 420)),
    dash_box("TVET training", "tools", plotlyOutput("c_sk_tvet", height = 420))),
  layout_columns(col_widths = c(6, 6),
    dash_box("TVET completed (youth with TVET)", "patch-check", plotlyOutput("c_sk_tvetdone", height = chart_h)),
    dash_box("What they did after TVET", "arrow-right-circle", teal = TRUE, plotlyOutput("c_sk_after", height = chart_h)))
)

page_geo <- tagList(
  page_banner("Geography", "Where youth unemployment is highest (provinces and residence)"),
  layout_columns(col_widths = c(6, 6),
    dash_box("By province", "geo-alt-fill", plotlyOutput("c_geo_prov", height = chart_h), insight_id = "i_geo"),
    dash_box("Urban or rural", "buildings", teal = TRUE, plotlyOutput("c_geo_res", height = chart_h))),
  dash_box("Province split by residence (all records)", "grid-3x2", teal = TRUE, plotlyOutput("c_geo_pair", height = 380))
)

page_unemp <- tagList(
  page_banner("Unemployed youth", "How long they search, whether they worked before, how they live"),
  page_intro(p("These questions were asked only to unemployed youth, so this page describes the unemployed records.",
               "They are not used by the model, because they exist only after the outcome is known.")),
  layout_columns(col_widths = c(6, 6),
    dash_box("How long they have been unemployed", "hourglass-split", plotlyOutput("c_un_dur", height = chart_h),
             insight_id = "i_un_dur"),
    dash_box("Main source of income", "wallet2", teal = TRUE, plotlyOutput("c_un_inc", height = chart_h))),
  dash_box("Worked before?", "briefcase", plotlyOutput("c_un_worked", height = 220))
)

page_jobs <- tagList(
  page_banner("Employed youth", "The quality of the jobs young people hold"),
  page_intro(p("These questions were asked only to employed youth. Having a job is not the end of the story:",
               "most jobs are informal and many are short-hours.")),
  layout_columns(col_widths = c(6, 6),
    dash_box("Status in employment", "person-badge", plotlyOutput("c_jb_status", height = chart_h), insight_id = "i_jb"),
    dash_box("Economic sector", "diagram-2", teal = TRUE, plotlyOutput("c_jb_sector", height = chart_h))),
  layout_columns(col_widths = c(6, 6),
    dash_box("Formal or informal", "file-earmark-text", teal = TRUE, plotlyOutput("c_jb_formal", height = chart_h)),
    dash_box("Usual hours per week", "clock", plotlyOutput("c_jb_hours", height = chart_h))),
  layout_columns(col_widths = c(6, 6),
    dash_box("Monthly cash income", "cash-coin", plotlyOutput("c_jb_income", height = 400)),
    dash_box("How the job was found", "search", teal = TRUE, plotlyOutput("c_jb_found", height = 400))),
  layout_columns(col_widths = c(4, 4, 4),
    dash_box("Written contract", "pen", plotlyOutput("c_jb_contract", height = 220)),
    dash_box("Social security", "shield-plus", teal = TRUE, plotlyOutput("c_jb_social", height = 220)),
    dash_box("Time-related underemployment", "hourglass-bottom", plotlyOutput("c_jb_under", height = 220)))
)

page_house <- tagList(
  page_banner("Household & time use", "Living conditions, migration and unpaid work"),
  layout_columns(col_widths = c(6, 6),
    dash_box("Main lighting source (living standard)", "lightbulb", plotlyOutput("c_hh_light", height = chart_h),
             insight_id = "i_hh_light"),
    dash_box("Migration status", "signpost", teal = TRUE, plotlyOutput("c_hh_mig", height = chart_h))),
  layout_columns(col_widths = c(6, 6),
    dash_box("Reason for moving", "truck", teal = TRUE, plotlyOutput("c_hh_reason", height = 400)),
    dash_box("Relationship to the household head", "house-fill", plotlyOutput("c_hh_rel", height = 400))),
  layout_columns(col_widths = c(3, 3, 3, 3),
    dash_box("Fetches water", "droplet", plotlyOutput("c_hh_water", height = 200)),
    dash_box("Collects firewood", "tree", teal = TRUE, plotlyOutput("c_hh_wood", height = 200)),
    dash_box("Household chores", "basket", plotlyOutput("c_hh_chores", height = 200)),
    dash_box("Care work", "heart", teal = TRUE, plotlyOutput("c_hh_care", height = 200)))
)

ui <- page_sidebar(
  window_title = "Rwanda Youth Employment - Machine Learning",
  theme = app_theme,
  fillable = FALSE,
  title = div(class = "app-title",
              div(class = "brand-icon", bs_icon("cpu-fill")),
              span(class = "brand-name", "Rwanda Youth Employment"),
              span(class = "brand-sub", "Machine Learning - LFS 2025"),
              div(class = "spacer"),
              div(class = "top-switch", input_switch("labels", "Numbers on charts", value = TRUE)),
              div(class = "top-switch", input_switch("sort_bars", "Sort bars", value = TRUE)),
              input_dark_mode(id = "dark", mode = "light")),
  sidebar = side_panel,
  tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(HTML(sprintf("
      var edaPages = %s;
      var currentPage = 'ml_overview';
      // Open a page: tell the server and mark the menu item as active
      function goPage(id) {
        currentPage = id;
        Shiny.setInputValue('page', id, {priority: 'event'});
        document.querySelectorAll('.menu-item').forEach(function(a) {
          a.classList.toggle('active', a.getAttribute('data-page') === id);
        });
        window.scrollTo(0, 0);
        document.querySelectorAll('.bslib-page-main, .main').forEach(function(m) { m.scrollTop = 0; });
      }
      // 'Show more' shows or hides the data-analysis pages and their filters
      function toggleEda() {
        var box = document.getElementById('eda-section');
        var show = box.style.display === 'none';
        box.style.display = show ? 'block' : 'none';
        document.getElementById('btn-more-label').textContent = show ? 'Show less' : 'Show more: data analysis';
        if (show) goPage('exec');
        else if (edaPages.indexOf(currentPage) >= 0) goPage('ml_overview');
      }
      $(document).on('change', '#labels', function() {
        document.body.classList.toggle('no-labels', !this.checked);
      });", jsonlite::toJSON(sapply(eda_pages, `[`, 1)))))
  ),
  navset_hidden(
    id = "pages",
    nav_panel_hidden("ml_overview", page_ml_overview),
    nav_panel_hidden("ml_compare", page_ml_compare),
    nav_panel_hidden("ml_test", page_ml_test),
    nav_panel_hidden("ml_threshold", page_ml_threshold),
    nav_panel_hidden("ml_fair", page_ml_fair),
    nav_panel_hidden("predict_class", page_predict_class),
    nav_panel_hidden("predict_risk", page_predict_risk),
    nav_panel_hidden("help", page_help),
    nav_panel_hidden("exec", page_exec),
    nav_panel_hidden("who", page_who),
    nav_panel_hidden("skills", page_skills),
    nav_panel_hidden("geo", page_geo),
    nav_panel_hidden("unemp", page_unemp),
    nav_panel_hidden("jobs", page_jobs),
    nav_panel_hidden("house", page_house)
  )
)


# =============================================================================
# 4. Server
# =============================================================================

# Confusion-matrix tiles (used on the test page and the cut-off explorer)
cm_tiles <- function(tp, fn, fp, tn) {
  div(class = "cm-grid",
      div(), div(class = "cm-head", "Predicted unemployed"), div(class = "cm-head", "Predicted employed"),
      div(class = "cm-side", "Actually unemployed"),
      div(class = "cm-tile good", div(class = "cm-n", num(tp)), div(class = "cm-label", "Found"),
          div(class = "cm-share", paste(pct(tp / (tp + fn)), "of the unemployed"))),
      div(class = "cm-tile bad", div(class = "cm-n", num(fn)), div(class = "cm-label", "Missed"),
          div(class = "cm-share", paste(pct(fn / (tp + fn)), "of the unemployed"))),
      div(class = "cm-side", "Actually employed"),
      div(class = "cm-tile warn", div(class = "cm-n", num(fp)), div(class = "cm-label", "False alarm"),
          div(class = "cm-share", paste(pct(fp / (fp + tn)), "of the employed"))),
      div(class = "cm-tile good", div(class = "cm-n", num(tn)), div(class = "cm-label", "Correctly cleared"),
          div(class = "cm-share", paste(pct(tn / (fp + tn)), "of the employed"))))
}

server <- function(input, output, session) {

  observeEvent(input$page, nav_select("pages", input$page))
  sort_on <- reactive(isTRUE(input$sort_bars))

  # ---------------------------------------------------------------------------
  # Machine learning: overview
  # ---------------------------------------------------------------------------
  output$k_m_model  <- renderText(winner)
  output$k_m_auc    <- renderText(f3(get_ci("ROC_AUC")))
  output$k_m_recall <- renderText(pct(get_ci("Recall")))
  output$k_m_spec   <- renderText(pct(get_ci("Specificity")))
  output$t_protocol <- renderUI({
    keep <- c("Winner", "Tuning", "Imbalance strategy", "Calibration", "Threshold", "Locked at")
    d <- protocol[protocol$Item %in% keep, ]
    d$Value[d$Item == "Tuning"] <- board$Best_tuning[board$Winner]   # readable factor labels
    names(d) <- c("Choice", "Value")
    simple_table(d, num_cols = character(0))
  })
  output$ml_story <- renderUI(tags$ol(
    tags$li(sprintf("A model that says 'Employed' for everybody is %s accurate but finds no unemployed person, so accuracy is not the target.",
                    pct(1 - overall_all))),
    tags$li("Households (and even the same persons) repeat in the file, so all validation keeps households together."),
    tags$li(sprintf("%s algorithms were compared on the same folds; %s was locked by the pre-written rule before the test.",
                    nrow(board) - 1, winner)),
    tags$li(sprintf("On unseen households it ranks an unemployed record above an employed one %s of the time (ROC AUC %s) and finds %s of unemployed records, but only %s of its flags are correct: a real but modest signal.",
                    pct(get_ci("ROC_AUC"), 1), f3(get_ci("ROC_AUC")), pct(get_ci("Recall")), pct(get_ci("Precision"))))))

  # ---------------------------------------------------------------------------
  # Machine learning: model comparison
  # ---------------------------------------------------------------------------
  output$t_compare <- renderUI({
    d <- merge(test_all, board[, c("Model", "CV_ROC", "Winner")], by = "Model")
    d <- d[order(-d$CV_ROC), ]
    show <- data.frame(Model = d$Model, `CV AUC` = f3(d$CV_ROC), Accuracy = f3(d$Accuracy), AUC = f3(d$Test_ROC_AUC),
                       Recall = f3(d$Recall), Prec. = f3(d$Precision), F1 = f3(d$F1), Kappa = f3(d$Kappa),
                       MCC = f3(d$MCC), AP = f3(d$Test_AP), Cutoff = d$Threshold, `TT (s)` = d$Train_time_sec,
                       check.names = FALSE)
    tagList(simple_table(show, highlight = d$Winner),
            div(class = "table-note", "Sorted by cross-validated ROC AUC (the selection metric). Highlighted: the locked winner.",
                "Test columns use each model's own out-of-fold F1 cut-off. TT = training time in seconds."))
  })
  output$i_compare <- renderUI({
    best_test <- test_all[which.max(test_all$Test_ROC_AUC), ]
    w <- test_all[test_all$Model == winner, ]
    HTML(sprintf("Highest test AUC: <b>%s</b> (%s). Locked winner: <b>%s</b> (%s). Differences of this size are within the bootstrap uncertainty, so the locked choice is kept.",
                 best_test$Model, f3(best_test$Test_ROC_AUC), winner, f3(w$Test_ROC_AUC)))
  })
  output$c_compare <- renderPlotly({
    d <- merge(board[, c("Model", "CV_ROC", "CV_ROC_SD", "Winner")], test_all[, c("Model", "Test_ROC_AUC")], by = "Model")
    d <- d[order(d$CV_ROC), ]
    d$Model <- factor(d$Model, levels = d$Model)
    plot_ly(d, y = ~Model) %>%
      add_markers(x = ~CV_ROC, name = "CV mean (selection)", error_x = list(array = ~CV_ROC_SD, color = pal$grey),
                  marker = list(size = 11, color = ifelse(d$Winner, pal$navy, pal$teal)),
                  hovertemplate = "<b>%{y}</b><br>CV ROC AUC %{x:.3f}<extra></extra>") %>%
      add_markers(x = ~Test_ROC_AUC, name = "Test (after the lock)",
                  marker = list(symbol = "x", size = 10, color = pal$coral),
                  hovertemplate = "<b>%{y}</b><br>Test ROC AUC %{x:.3f}<extra></extra>") %>%
      style_plot(x_title = "ROC AUC")
  })
  output$c_folds <- renderPlotly({
    d <- folds
    d$Model <- factor(d$Model, levels = board$Model[order(board$CV_ROC)])
    plot_ly(d, x = ~ROC, y = ~Model, type = "box", orientation = "h", boxpoints = "all", jitter = 0.3,
            marker = list(color = pal$teal, size = 5), line = list(color = pal$navy), fillcolor = "rgba(44,122,123,.15)",
            hovertemplate = "<b>%{y}</b><br>Fold ROC AUC %{x:.3f}<extra></extra>") %>%
      style_plot(x_title = "ROC AUC on one CV fold", legend = FALSE)
  })
  output$c_roc_all <- renderPlotly({
    req(length(input$roc_models) > 0)
    p <- plot_ly() %>% add_lines(x = c(0, 1), y = c(0, 1), line = list(dash = "dash", color = pal$grey),
                                 name = "Random", hoverinfo = "skip")
    for (i in seq_along(input$roc_models)) {
      m <- input$roc_models[i]
      d <- roc_pts[roc_pts$Model == m, ]
      auc <- test_all$Test_ROC_AUC[test_all$Model == m]
      p <- p %>% add_lines(data = d, x = ~FPR, y = ~TPR, name = sprintf("%s (%s)", m, f3(auc)),
                           line = list(color = pal_series[i], width = if (m == winner) 4 else 2),
                           hovertemplate = paste0("<b>", m, "</b><br>FPR %{x:.2f}<br>Recall %{y:.2f}<extra></extra>"))
    }
    p %>% style_plot(x_title = "False-positive rate", y_title = "Recall (true-positive rate)")
  })
  output$t_diffs <- renderUI({
    d <- data.frame(Comparison = gsub(" minus ", " vs ", diffs$Comparison),
                    `AUC difference` = sprintf("%+.3f", diffs$AUC_difference),
                    `95% interval` = paste(sprintf("%+.3f", diffs$Lower_95), "to", sprintf("%+.3f", diffs$Upper_95)),
                    `Holm p` = sprintf("%.3f", diffs$p_Holm), check.names = FALSE)
    simple_table(d, highlight = diffs$p_Holm < 0.05)
  })
  output$i_diffs <- renderUI(HTML(sprintf(
    "<b>%d of %d</b> differences remain significant after Holm adjustment (highlighted). Not significant does not mean equal. These comparisons are exploratory: the winner was already locked.",
    sum(diffs$p_Holm < 0.05), nrow(diffs))))

  # ---------------------------------------------------------------------------
  # Machine learning: locked test result
  # ---------------------------------------------------------------------------
  output$t_ci <- renderUI({
    labels <- c(ROC_AUC = "ROC AUC", AP = "Average precision", Brier = "Brier score", Recall = "Recall",
                Specificity = "Specificity", Precision = "Precision", F1 = "F1",
                Balanced_accuracy = "Balanced accuracy", Accuracy = "Accuracy")
    as_pct <- !ci$Metric %in% c("ROC_AUC", "AP", "Brier")
    fmt <- function(x) ifelse(as_pct, pct(x), f3(x))
    simple_table(data.frame(Metric = labels[ci$Metric], Estimate = fmt(ci$Estimate),
                            `95% interval` = paste(fmt(ci$Lower_95), "-", fmt(ci$Upper_95)), check.names = FALSE))
  })
  output$m_confusion <- renderUI(cm_tiles(cm$Predicted_unemployed[1], cm$Predicted_employed[1],
                                          cm$Predicted_unemployed[2], cm$Predicted_employed[2]))
  output$i_confusion <- renderUI(HTML(sprintf(
    "When the model says <b>Unemployed</b> it is right <b>%s</b> of the time; when it says <b>Employed</b> it is right <b>%s</b> of the time. Useful for cheap outreach to groups, not for decisions about individuals.",
    pct(bundle$ppv), pct(bundle$npv))))
  output$c_roc_win <- renderPlotly({
    d <- roc_pts[roc_pts$Model == winner, ]
    plot_ly(d, x = ~FPR, y = ~TPR, type = "scatter", mode = "lines", fill = "tozeroy",
            fillcolor = "rgba(44,122,123,.15)", line = list(color = pal$navy, width = 3),
            hovertemplate = "FPR %{x:.2f}<br>Recall %{y:.2f}<extra></extra>") %>%
      add_lines(x = c(0, 1), y = c(0, 1), line = list(dash = "dash", color = pal$grey), hoverinfo = "skip") %>%
      style_plot(x_title = "False-positive rate", y_title = "Recall", legend = FALSE)
  })
  output$c_hist <- renderPlotly({
    d <- hist_tab
    d$Share <- d$Freq / ave(d$Freq, d$Actual, FUN = sum)
    plot_ly(d, x = ~Bin_start + 0.01, y = ~Share, color = ~Actual, colors = c(Employed = pal$teal, Unemployed = pal$coral),
            type = "bar", hovertemplate = "Risk %{x:.2f}<br>%{y:.1%} of the group<extra></extra>") %>%
      layout(barmode = "overlay", shapes = list(dashed_line(bundle$threshold))) %>%
      style(opacity = 0.7) %>%
      style_plot(x_title = "Predicted risk (dashed = locked cut-off)", y_title = "Share of the group", y_pct = TRUE)
  })
  output$c_cal <- renderPlotly({
    d <- rel[rel$Version == if (bundle$calibration$method == "none") "Uncalibrated" else "Calibrated", ]
    lim <- max(d$Mean_predicted, d$Observed) * 1.1
    plot_ly(d, x = ~Mean_predicted, y = ~Observed, type = "scatter", mode = "lines+markers",
            marker = list(size = 9, color = pal$navy), line = list(color = pal$navy),
            hovertemplate = "Predicted %{x:.1%}<br>Observed %{y:.1%}<extra></extra>") %>%
      add_lines(x = c(0, lim), y = c(0, lim), line = list(dash = "dash", color = pal$grey), hoverinfo = "skip") %>%
      style_plot(x_title = "Mean predicted risk", y_title = "Observed share unemployed", x_pct = TRUE, y_pct = TRUE, legend = FALSE)
  })

  # ---------------------------------------------------------------------------
  # Machine learning: cut-off explorer (training out-of-fold predictions)
  # ---------------------------------------------------------------------------
  cut_row <- reactive(thr[which.min(abs(thr$Threshold - input$cut)), ])
  output$m_cut_confusion <- renderUI({ r <- cut_row(); cm_tiles(r$TP, r$FN, r$FP, r$TN) })
  output$m_cut_chips <- renderUI({
    r <- cut_row()
    chip <- function(v, l) div(class = "chip", span(class = "chip-v", v), span(class = "chip-l", l))
    div(class = "chips", chip(pct(r$Recall), "Recall"), chip(pct(r$Specificity), "Specificity"),
        chip(pct(r$Precision), "Precision"), chip(pct(r$F1), "F1"), chip(pct((r$TP + r$FP) / (r$TP + r$FP + r$FN + r$TN)), "Flagged"))
  })
  output$i_cut <- renderUI({
    r <- cut_row()
    HTML(sprintf("At cut-off <b>%.3f</b> the model would flag <b>%s</b> people to find <b>%s</b> unemployed ones: about <b>%.1f</b> flags per person found.",
                 r$Threshold, num(r$TP + r$FP), num(r$TP), (r$TP + r$FP) / max(r$TP, 1)))
  })
  output$c_thr <- renderPlotly({
    plot_ly(thr, x = ~Threshold) %>%
      add_lines(y = ~Recall, name = "Recall", line = list(color = pal$navy, width = 3)) %>%
      add_lines(y = ~Precision, name = "Precision", line = list(color = pal$coral, width = 3)) %>%
      add_lines(y = ~F1, name = "F1", line = list(color = pal$teal, width = 3)) %>%
      add_lines(y = ~Specificity, name = "Specificity", line = list(color = pal$gold, width = 2, dash = "dot")) %>%
      layout(shapes = list(dashed_line(input$cut), modifyList(dashed_line(bundle$threshold), list(line = list(color = pal$navy, width = 1))))) %>%
      style_plot(x_title = "Cut-off (dashed = your choice, thin = locked)", y_title = "Value", y_pct = TRUE)
  })

  # ---------------------------------------------------------------------------
  # Machine learning: subgroups and importance
  # ---------------------------------------------------------------------------
  output$c_sub <- renderPlotly({
    long <- rbind(data.frame(Group = subg$Group, Metric = "ROC AUC", V = subg$ROC_AUC, L = subg$AUC_low, H = subg$AUC_high),
                  data.frame(Group = subg$Group, Metric = "Recall", V = subg$Recall, L = subg$Recall_low, H = subg$Recall_high),
                  data.frame(Group = subg$Group, Metric = "Specificity", V = subg$Specificity, L = subg$Spec_low, H = subg$Spec_high))
    plot_ly(long, x = ~Group, y = ~V, color = ~Metric, colors = c(pal$navy, pal$coral, pal$teal), type = "bar",
            error_y = list(type = "data", symmetric = FALSE, array = ~H - V, arrayminus = ~V - L, color = pal$grey),
            text = ~pct(V, 1), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "<b>%{x}</b><br>%{fullData.name}: %{y:.1%}<extra></extra>") %>%
      layout(barmode = "group", yaxis = list(range = c(0, 1.05))) %>%
      style_plot(y_title = "Value on the test set", y_pct = TRUE)
  })
  output$i_sub <- renderUI({
    f <- subg[subg$Group == "Female", ]; m <- subg[subg$Group == "Male", ]
    u <- subg[subg$Group == "Urban", ]; r <- subg[subg$Group == "Rural", ]
    HTML(sprintf("With one shared cut-off the model finds <b>%s</b> of unemployed women but <b>%s</b> of unemployed men. It ranks urban records better than rural ones (AUC <b>%s</b> vs <b>%s</b>).",
                 pct(f$Recall), pct(m$Recall), f3(u$ROC_AUC), f3(r$ROC_AUC)))
  })
  output$t_sub <- renderUI(simple_table(data.frame(
    Group = subg$Group, Records = num(subg$N), Unemployed = pct(subg$Prevalence), AUC = f3(subg$ROC_AUC),
    Recall = pct(subg$Recall), Specificity = pct(subg$Specificity), Precision = pct(subg$Precision))))
  output$c_imp <- renderPlotly({
    d <- imp[order(imp$AUC_drop), ]
    d$Label <- factor(pretty_name(d$Predictor), levels = pretty_name(d$Predictor))
    plot_ly(d, x = ~AUC_drop, y = ~Label, type = "bar", orientation = "h", marker = list(color = pal$teal),
            error_x = list(array = ~SD, color = pal$grey),
            hovertemplate = "<b>%{y}</b><br>AUC drop %{x:.3f}<extra></extra>") %>%
      style_plot(x_title = "Drop in test ROC AUC when the variable is shuffled", legend = FALSE)
  })
  output$i_imp <- renderUI(HTML(sprintf(
    "The model relies most on <b>%s</b>, then <b>%s</b> and <b>%s</b>. This shows what the model uses, not what causes unemployment.",
    pretty_name(imp$Predictor[1]), pretty_name(imp$Predictor[2]), pretty_name(imp$Predictor[3]))))
  output$t_sens <- renderUI(simple_table(data.frame(Check = sens$Check, `Mean CV AUC` = f3(sens$Mean_CV_ROC),
                                                    Difference = sprintf("%+.3f", sens$Difference_vs_locked), check.names = FALSE)))

  # ---------------------------------------------------------------------------
  # Prediction 1: employed or unemployed (class at the locked cut-off)
  # ---------------------------------------------------------------------------
  pc_profile <- reactive(read_profile(input, "pc", bundle))
  pc_risk <- reactive({
    prof <- pc_profile(); req(prof)
    list(problems = check_profile(prof, bundle), risk = predict_risk(prof, bundle))
  })
  output$pc_result <- renderUI({
    r <- pc_risk()
    if (length(r$problems) > 0)
      return(div(class = "verdict mid", div(class = "verdict-title", "Profile outside the training data"),
                 tags$ul(lapply(r$problems, tags$li))))
    cls <- predict_class(r$risk, bundle)
    div(class = paste("class-badge", if (cls == "Unemployed") "risk" else "safe"),
        div(class = "class-icon", bs_icon(if (cls == "Unemployed") "person-x-fill" else "person-check-fill")),
        div(class = "class-label", paste("Predicted:", cls)),
        div(class = "class-sub", sprintf("risk %s vs cut-off %s", pct(r$risk), pct(bundle$threshold, 0.1))))
  })
  output$c_pc_bar <- renderPlotly({
    r <- pc_risk(); req(length(r$problems) == 0)
    plot_ly(x = r$risk, y = "Risk", type = "bar", orientation = "h",
            marker = list(color = if (r$risk >= bundle$threshold) pal$coral else pal$teal),
            text = pct(r$risk), textposition = "outside", cliponaxis = FALSE, hoverinfo = "skip") %>%
      layout(xaxis = list(range = c(0, max(0.5, r$risk * 1.2))),
             shapes = list(dashed_line(bundle$threshold), modifyList(dashed_line(bundle$base_rate), list(line = list(color = pal$gold, dash = "dot", width = 2)))),
             annotations = list(list(x = bundle$threshold, y = 1.15, yref = "paper", text = "cut-off", showarrow = FALSE),
                                list(x = bundle$base_rate, y = -0.35, yref = "paper", text = "average", showarrow = FALSE,
                                     font = list(color = pal$gold)))) %>%
      style_plot(x_pct = TRUE, legend = FALSE)
  })
  output$pc_explain <- renderUI({
    r <- pc_risk(); req(length(r$problems) == 0)
    cls <- predict_class(r$risk, bundle)
    right <- if (cls == "Unemployed") bundle$ppv else bundle$npv
    tagList(
      p(class = "mt-2", HTML(sprintf("The model says <b>%s</b> when the risk is %s %s (the locked cut-off).",
                                     cls, if (cls == "Unemployed") "at or above" else "below", pct(bundle$threshold)))),
      p(HTML(sprintf("On the test households, an '%s' prediction was right <b>%s</b> of the time.", cls, pct(right)))),
      p(class = "muted", "The cut-off is low on purpose: it was chosen to find as many unemployed youth as possible (maximum F1), so 'Unemployed' is predicted often and about four in five of those answers are false alarms."))
  })

  # ---------------------------------------------------------------------------
  # Prediction 2: unemployment risk (probability)
  # ---------------------------------------------------------------------------
  pr_profile <- reactive(read_profile(input, "pr", bundle))
  pr_risk <- reactive({
    prof <- pr_profile(); req(prof)
    list(problems = check_profile(prof, bundle), risk = predict_risk(prof, bundle), profile = prof)
  })
  output$c_gauge <- renderPlotly({ r <- pr_risk(); req(length(r$problems) == 0); risk_gauge(r$risk, bundle) })
  output$pr_verdict <- renderUI({
    r <- pr_risk()
    if (length(r$problems) > 0)
      return(div(class = "verdict mid", div(class = "verdict-title", "Profile outside the training data"),
                 tags$ul(lapply(r$problems, tags$li))))
    band <- risk_band(r$risk, bundle)
    div(class = paste("verdict", band$class),
        div(class = "verdict-title", band$label),
        p(sprintf("About %d in 100 people with this profile would be unemployed, against %d in 100 on average.",
                  round(100 * r$risk), round(100 * bundle$base_rate))),
        p(class = "muted", "Bands: below 0.75x, 0.75-1.25x or above 1.25x the average. An estimate for similar profiles in the sample, not a fact about one person."))
  })
  output$c_age_curve <- renderPlotly({
    r <- pr_risk(); req(r$profile, "age" %in% bundle$predictors)
    ages <- seq(bundle$ranges$age[1], bundle$ranges$age[2])
    profiles <- r$profile[rep(1, length(ages)), ]
    profiles$age <- ages
    risk <- predict_risk(profiles, bundle)
    ok <- sapply(seq_along(ages), function(i) length(check_profile(profiles[i, ], bundle)) == 0)
    risk[!ok] <- NA
    plot_ly(x = ages, y = risk, type = "scatter", mode = "lines+markers", line = list(color = pal$navy, width = 3),
            marker = list(color = ifelse(ages == r$profile$age, pal$coral, pal$navy), size = ifelse(ages == r$profile$age, 12, 6)),
            hovertemplate = "Age %{x}<br>Risk %{y:.1%}<extra></extra>") %>%
      layout(shapes = list(dashed_line(bundle$base_rate, axis = "y"))) %>%
      style_plot(x_title = "Age (gaps: profile not in training data)", y_title = "Risk", y_pct = TRUE, legend = FALSE) %>%
      layout(xaxis = list(title = list(font = list(size = 11))))
  })
  output$c_edu_whatif <- renderPlotly({
    r <- pr_risk(); req(r$profile)
    v <- if ("education_level" %in% bundle$predictors) "education_level" else "years_of_schooling"
    if (v == "years_of_schooling") values <- seq(bundle$ranges[[v]][1], bundle$ranges[[v]][2]) else values <- bundle$levels[[v]]
    profiles <- r$profile[rep(1, length(values)), ]
    profiles[[v]] <- if (v == "education_level") factor(values, levels = values) else values
    risk <- predict_risk(profiles, bundle)
    ok <- sapply(seq_along(values), function(i) length(check_profile(profiles[i, ], bundle)) == 0)
    d <- data.frame(Level = factor(values, levels = values), Risk = ifelse(ok, risk, NA))
    current <- as.character(d$Level) == as.character(r$profile[[v]])
    plot_ly(d, x = ~Level, y = ~Risk, type = "bar", marker = list(color = ifelse(current, pal$coral, pal$teal)),
            text = ~ifelse(is.na(Risk), "not seen", pct(Risk)), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "<b>%{x}</b><br>Risk %{y:.1%}<extra></extra>") %>%
      layout(shapes = list(dashed_line(bundle$base_rate, axis = "y"))) %>%
      style_plot(y_title = "Risk", y_pct = TRUE, legend = FALSE)
  })

  output$t_members <- renderUI({
    if (is.null(members)) return(p(class = "muted", "Add the group members in group_members.csv."))
    names(members) <- gsub("_", " ", names(members))
    simple_table(members, num_cols = character(0))
  })

  # ---------------------------------------------------------------------------
  # Data analysis: filtered aggregated tables
  # ---------------------------------------------------------------------------
  rates_f <- reactive(eda_rates[eda_rates$Sex == input$f_sex & eda_rates$Residence == input$f_res &
                                  eda_rates$Age_group == input$f_age, ])
  dist_f  <- reactive(eda_dist[eda_dist$Sex == input$f_sex & eda_dist$Residence == input$f_res &
                                 eda_dist$Age_group == input$f_age, ])
  overall_f <- reactive({ d <- rates_f(); d$Rate[d$Variable == "all"] })
  var_rates <- function(v) { d <- rates_f(); d[d$Variable == v, ] }
  var_dist  <- function(pop, v) { d <- dist_f(); d[d$Population == pop & d$Variable == v, ] }

  output$snap_rate <- renderText(pct(overall_f()))
  output$snap_n    <- renderText({ d <- rates_f(); paste(num(d$Records[d$Variable == "all"]), "records") })

  output$k_e_records <- renderText({ d <- rates_f(); num(d$Records[d$Variable == "all"]) })
  output$k_e_rate    <- renderText(pct(overall_f()))
  output$k_e_female  <- renderText({ d <- var_rates("sex"); pct(d$Rate[d$Level == "Female"]) })
  output$k_e_male    <- renderText({ d <- var_rates("sex"); pct(d$Rate[d$Level == "Male"]) })

  # Rate charts: output id -> variable
  rate_outputs <- c(c_exec_edu = "education_level", c_exec_age = "age_group", c_exec_prov = "province",
                    c_exec_rel = "household_relationship",
                    c_sk_level = "education_level", c_sk_track = "education_track", c_sk_field = "field_of_education",
                    c_sk_tvet = "tvet_training", c_sk_tvetdone = "tvet_completed", c_sk_after = "activity_after_tvet",
                    c_geo_prov = "province", c_geo_res = "residence",
                    c_hh_light = "lighting_source", c_hh_mig = "migration_status", c_hh_reason = "reason_for_moving",
                    c_hh_rel = "household_relationship", c_hh_water = "fetches_water", c_hh_wood = "collects_firewood",
                    c_hh_chores = "household_chores", c_hh_care = "care_work")
  for (id in names(rate_outputs)) {
    local({
      out_id <- id; v <- rate_outputs[[id]]
      output[[out_id]] <- renderPlotly(rate_chart(var_rates(v), v, overall_f(), level_order, sort_on()))
    })
  }
  # Distribution charts (questions asked to one group): output id -> group, variable, natural order?
  share_outputs <- list(c_un_dur = c("Unemployed", "unemployment_duration", "ordered"),
                        c_un_inc = c("Unemployed", "main_income_source", ""),
                        c_un_worked = c("Unemployed", "ever_worked_before", ""),
                        c_jb_status = c("Employed", "status_in_employment", ""),
                        c_jb_sector = c("Employed", "economic_sector", ""),
                        c_jb_formal = c("Employed", "formal_informal_work", ""),
                        c_jb_hours = c("Employed", "usual_hours", "ordered"),
                        c_jb_income = c("Employed", "income_band", "ordered"),
                        c_jb_found = c("Employed", "how_job_found", ""),
                        c_jb_contract = c("Employed", "contract_type", ""),
                        c_jb_social = c("Employed", "social_security", ""),
                        c_jb_under = c("Employed", "time_underemployment", ""))
  for (id in names(share_outputs)) {
    local({
      out_id <- id; s <- share_outputs[[id]]
      output[[out_id]] <- renderPlotly(share_chart(var_dist(s[1], s[2]), s[2], level_order,
                                                   colour = if (s[1] == "Unemployed") pal$coral else pal$teal,
                                                   sort = sort_on() && s[3] != "ordered", ordered = s[3] == "ordered"))
    })
  }

  output$i_exec_edu <- renderUI(insight_rate(var_rates("education_level"), "education", overall_f()))
  output$i_sk_level <- renderUI(insight_rate(var_rates("education_level"), "education", overall_f()))
  output$i_geo      <- renderUI(insight_rate(var_rates("province"), "province", overall_f()))
  output$i_hh_light <- renderUI(insight_rate(var_rates("lighting_source"), "lighting", overall_f()))
  output$i_un_dur   <- renderUI(insight_share(var_dist("Unemployed", "unemployment_duration"), "unemployed records"))
  output$i_jb       <- renderUI(insight_share(var_dist("Employed", "status_in_employment"), "employed records"))

  output$c_geo_pair <- renderPlotly({
    d <- eda_pairs[eda_pairs$Variable_1 == "province" & eda_pairs$Variable_2 == "residence", ]
    pair_chart(d, "province", "residence", level_order, sort_on())
  })

  # "Who is unemployed?"
  output$c_who <- renderPlotly({
    if (input$who_by == "none" || input$who_by == input$who_x)
      return(rate_chart(var_rates(input$who_x), input$who_x, overall_f(), level_order, sort_on()))
    d <- eda_pairs[eda_pairs$Variable_1 == input$who_x & eda_pairs$Variable_2 == input$who_by, ]
    if (nrow(d) == 0) return(empty_chart("This pair is not available; choose another split"))
    pair_chart(d, input$who_x, input$who_by, level_order, sort_on())
  })
  output$t_who <- renderUI({
    d <- rates_f()
    margin_table(var_rates(input$who_x), d[d$Variable == "all", ], input$who_x, level_order)
  })
  output$i_who <- renderUI(insight_rate(var_rates(input$who_x), names(who_vars)[who_vars == input$who_x], overall_f()))
}

shinyApp(ui, server)
