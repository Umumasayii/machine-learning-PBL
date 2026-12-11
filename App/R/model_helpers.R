# =============================================================================
#  Model helpers: the profile form, input checks and the two predictions
#    1. Class prediction  : "Employed" or "Unemployed" at the LOCKED threshold
#    2. Risk prediction   : the probability of being unemployed (0-100%)
#  The model file (model/locked_model.rds) is the locked model from
#  03_modelling.R with every training record removed.
# =============================================================================

# Readable labels for the predictors
predictor_label <- c(
  age = "Age", sex = "Sex", current_student = "Currently a student", residence = "Residence",
  marital_status = "Marital status", tvet_training = "TVET training", disability = "Disability",
  household_size = "Household size", household_relationship = "Relationship to household head",
  field_of_education = "Field of education", education_track = "Education track",
  lived_outside_district = "Ever lived outside this district", migration_status = "Migration status",
  lighting_source = "Main lighting source", education_level = "Highest education level completed",
  years_of_schooling = "Years of schooling", province = "Province", district = "District")

# Inputs are grouped in three columns, like the original calculator
predictor_group <- function(v) {
  if (v %in% c("age", "sex", "marital_status", "disability", "household_relationship", "household_size")) return("Person")
  if (v %in% c("education_level", "years_of_schooling", "education_track", "field_of_education",
               "current_student", "tvet_training")) return("Education")
  "Place & household"
}

# Default value of each input: the most common level in the sample (from the
# aggregated EDA table), or the middle of the range for numbers
default_value <- function(v, bundle, eda_rates) {
  if (!is.null(bundle$ranges[[v]])) return(round(mean(bundle$ranges[[v]])))
  d <- eda_rates[eda_rates$Sex == "All" & eda_rates$Residence == "All" & eda_rates$Age_group == "All" &
                   eda_rates$Variable == v & !is.na(eda_rates$Records), ]
  lv <- bundle$levels[[v]]
  if (nrow(d) > 0 && any(d$Level %in% lv)) return(d$Level[which.max(d$Records)])
  lv[1]
}

# The input controls for one predictor; `prefix` keeps the two forms apart
predictor_input <- function(prefix, v, bundle, eda_rates) {
  id <- paste0(prefix, "_", v)
  label <- if (is.na(predictor_label[v])) pretty_name(v) else predictor_label[[v]]
  if (!is.null(bundle$ranges[[v]])) {
    r <- bundle$ranges[[v]]
    sliderInput(id, label, min = r[1], max = r[2], value = default_value(v, bundle, eda_rates),
                step = 1, ticks = FALSE)
  } else {
    selectInput(id, label, choices = bundle$levels[[v]], selected = default_value(v, bundle, eda_rates))
  }
}

profile_form <- function(prefix, bundle, eda_rates) {
  groups <- c("Person" = "person", "Education" = "mortarboard", "Place & household" = "geo-alt")
  cols <- lapply(names(groups), function(g) {
    vars <- bundle$predictors[sapply(bundle$predictors, predictor_group) == g]
    div(class = "calc-group", h6(bs_icon(groups[[g]]), " ", g),
        lapply(vars, function(v) predictor_input(prefix, v, bundle, eda_rates)))
  })
  do.call(layout_columns, c(list(col_widths = c(4, 4, 4)), cols))
}

# Read the form into a one-row data frame with the model's factor levels
read_profile <- function(input, prefix, bundle) {
  row <- list()
  for (v in bundle$predictors) {
    value <- input[[paste0(prefix, "_", v)]]
    if (is.null(value)) return(NULL)
    if (!is.null(bundle$ranges[[v]])) row[[v]] <- as.numeric(value)
    else row[[v]] <- factor(value, levels = bundle$levels[[v]])
  }
  as.data.frame(row)
}

# Checks before predicting: inside the ranges, known levels, and an
# age-education combination that exists in the training data
check_profile <- function(profile, bundle) {
  problems <- character(0)
  for (v in names(bundle$ranges)) {
    if (is.null(bundle$ranges[[v]])) next
    if (profile[[v]] < bundle$ranges[[v]][1] || profile[[v]] > bundle$ranges[[v]][2])
      problems <- c(problems, paste(predictor_label[[v]], "is outside the range seen in the data."))
  }
  for (v in names(bundle$levels)) {
    if (is.null(bundle$levels[[v]])) next
    if (is.na(profile[[v]])) problems <- c(problems, paste("Unknown value for", predictor_label[[v]]))
  }
  if (all(c("age", "education_level") %in% names(profile))) {
    s <- bundle$support
    ok <- s$Allowed[as.character(s$Age) == as.character(profile$age) &
                      as.character(s$Education) == as.character(profile$education_level)]
    if (length(ok) == 0 || !isTRUE(ok))
      problems <- c(problems, sprintf("Fewer than 5 training records are %s years old with '%s': the model has not learned this profile.",
                                      profile$age, profile$education_level))
  }
  problems
}

# Apply the locked calibration (stored as numbers, not as a function)
calibrate <- function(p, bundle) {
  cal <- bundle$calibration
  if (cal$method == "Platt") {
    s <- pmin(pmax(p, 1e-6), 1 - 1e-6)
    return(as.numeric(plogis(cal$coef[1] + cal$coef[2] * qlogis(s))))
  }
  if (cal$method == "isotonic") return(approx(cal$grid$score, cal$grid$probability, xout = p, rule = 2)$y)
  p
}

# Probability of being unemployed for one or more profiles
predict_risk <- function(profile, bundle) {
  p <- predict(bundle$model, newdata = profile, type = "prob")[["Unemployed"]]
  calibrate(p, bundle)
}

# Class at the locked threshold
predict_class <- function(risk, bundle) ifelse(risk >= bundle$threshold, "Unemployed", "Employed")

# Risk band relative to the share unemployed in the training data
risk_band <- function(risk, bundle) {
  ratio <- risk / bundle$base_rate
  if (ratio < 0.75) return(list(label = "Lower than average", class = "safe"))
  if (ratio <= 1.25) return(list(label = "About average", class = "mid"))
  list(label = "Higher than average", class = "risk")
}

# Gauge (0-100) for the risk page
risk_gauge <- function(risk, bundle) {
  plot_ly(type = "indicator", mode = "gauge+number", value = round(100 * risk, 1),
          number = list(suffix = "%", font = list(size = 40)),
          gauge = list(
            axis = list(range = list(0, 60), ticksuffix = "%"),
            bar = list(color = pal$navy, thickness = 0.35),
            steps = list(list(range = c(0, 100 * bundle$base_rate * 0.75), color = "rgba(44,122,123,.35)"),
                         list(range = c(100 * bundle$base_rate * 0.75, 100 * bundle$base_rate * 1.25), color = "rgba(217,130,43,.35)"),
                         list(range = c(100 * bundle$base_rate * 1.25, 60), color = "rgba(176,58,46,.35)")),
            threshold = list(line = list(color = pal$coral, width = 3), thickness = 0.8,
                             value = 100 * bundle$threshold))) %>%
    layout(margin = list(l = 25, r = 25, t = 20, b = 5), paper_bgcolor = "rgba(0,0,0,0)",
           font = list(family = "Inter, Segoe UI, Arial", color = "#7B8794")) %>%
    chart_buttons()
}
