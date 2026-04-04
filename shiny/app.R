# =========================
# Fintech Visual Analytics App
# =========================


library(shiny)
library(tidyverse)
library(plotly)
library(DT)
library(visNetwork)
library(rpart)
library(rpart.plot)
library(htmltools)
library(lubridate)
library(scales)
library(janitor)
library(conflicted)


conflicted::conflict_prefer("filter", "dplyr")
conflicted::conflict_prefer("select", "dplyr")
conflicted::conflict_prefer("rename", "dplyr")
conflicted::conflict_prefer("lag", "dplyr")
conflicted::conflict_prefer("summarise", "dplyr")
conflicted::conflict_prefer("mutate", "dplyr")
conflicted::conflict_prefer("count", "dplyr")
conflicted::conflict_prefer("left_join", "dplyr")
conflicted::conflict_prefer("arrange", "dplyr")
conflicted::conflict_prefer("slice", "dplyr")
conflicted::conflict_prefer("slice_head", "dplyr")

options(scipen = 999)

`%||%` <- function(x, y) if (is.null(x)) y else x

resolve_rds_path <- function(filename) {
  candidates <- c(
    file.path("data", "rds", filename),
    file.path("rds", filename),
    filename
  )
  hit <- candidates[file.exists(candidates)][1]
  if (is.na(hit)) stop(paste("Cannot find file:", filename))
  hit
}

safe_read_rds <- function(filename) {
  readRDS(resolve_rds_path(filename))
}

safe_extract <- function(x, name, default = NULL) {
  if (is.list(x) && name %in% names(x)) x[[name]] else default
}

kpi_card <- function(title, value, subtitle = NULL, color = "#ffffff") {
  div(
    class = "kpi-card",
    style = paste0("background:", color, ";"),
    div(class = "kpi-title", title),
    div(class = "kpi-value", value),
    div(class = "kpi-subtitle", subtitle %||% "")
  )
}

insight_card <- function(title, body) {
  div(
    class = "insight-card",
    h4(title),
    p(body)
  )
}

section_note <- function(text) {
  div(class = "section-note", text)
}

# =========================
# Load light-weight RDS files at startup
# =========================
eda_cda_data <- safe_read_rds("eda_cda_data.rds")
cluster_data <- safe_read_rds("cluster_data.rds")
tree_data <- safe_read_rds("tree_data.rds")
app_lookup <- safe_read_rds("app_lookup.rds")

# common_data.rds is loaded lazily inside the server to avoid startup timeout

df_a <- safe_extract(eda_cda_data, "df_a", tibble())
summary_tbl_a <- safe_extract(eda_cda_data, "summary_tbl_a", tibble())
missing_tbl_a <- safe_extract(eda_cda_data, "missing_tbl_a", tibble())

model_stats_b <- safe_extract(cluster_data, "model_stats_b", tibble())
best_k_b <- safe_extract(cluster_data, "best_k_b", NA)
df_result_b <- safe_extract(cluster_data, "df_result_b", tibble())
cluster_summary_b <- safe_extract(cluster_data, "cluster_summary_b", tibble())
lca_probs_b <- safe_extract(cluster_data, "lca_probs_b", NULL)
fast_mode <- safe_extract(cluster_data, "fast_mode", TRUE)
lca_class_range <- safe_extract(cluster_data, "lca_class_range", NULL)
lca_nrep <- safe_extract(cluster_data, "lca_nrep", NULL)
lca_maxiter <- safe_extract(cluster_data, "lca_maxiter", NULL)

df_tree_saved <- safe_extract(tree_data, "df_tree_c", tibble())
tree_model_saved <- safe_extract(tree_data, "tree_model_c", NULL)
imp_df_saved <- safe_extract(tree_data, "imp_df_c", tibble())

if ("city_a" %in% names(df_a)) df_a <- df_a %>% mutate(city_a = as.character(city_a))
if ("cluster_b" %in% names(df_result_b)) df_result_b <- df_result_b %>% mutate(cluster_b = as.factor(cluster_b))

cities <- safe_extract(app_lookup, "cities", sort(unique(na.omit(df_a$city_a))))
income_brackets <- safe_extract(app_lookup, "income_brackets", sort(unique(na.omit(df_a$income_bracket))))
customer_segments <- safe_extract(app_lookup, "customer_segments", sort(unique(na.omit(df_a$customer_segment))))
clv_segments <- safe_extract(app_lookup, "clv_segments", sort(unique(na.omit(df_a$clv_segment))))
dominant_transaction_types <- safe_extract(app_lookup, "dominant_transaction_types", sort(unique(na.omit(df_a$dominant_tx_type))))

# =========================
# Shared derived data (light-weight only)
# =========================
overview_top_cities <- if ("city_a" %in% names(df_a)) {
  df_a %>% count(city_a, sort = TRUE) %>% slice_head(n = 10)
} else {
  tibble()
}

overview_monthly_fallback <- tibble()

numeric_choices_a <- c(
  "Age" = "age",
  "Household Size" = "household_size",
  "App Logins Frequency" = "app_logins_frequency",
  "Feature Usage Diversity" = "feature_usage_diversity",
  "Active Products" = "active_products",
  "Transaction Count" = "tx_total_count",
  "Average Transaction Amount" = "tx_avg_amount",
  "Total Transaction Amount" = "tx_total_amount",
  "Customer Lifetime Value" = "customer_lifetime_value",
  "Churn Probability" = "churn_probability"
)
numeric_choices_a <- numeric_choices_a[numeric_choices_a %in% names(df_a)]

group_choices_a <- c(
  "None" = "none",
  "Gender" = "gender",
  "Income Bracket" = "income_bracket",
  "Customer Segment" = "customer_segment",
  "CLV Segment" = "clv_segment"
)
group_choices_a <- group_choices_a[c("none", names(group_choices_a[group_choices_a %in% names(df_a)]))]

scatter_choices_a <- c(
  "Age" = "age",
  "App Logins Frequency" = "app_logins_frequency",
  "Feature Usage Diversity" = "feature_usage_diversity",
  "Active Products" = "active_products",
  "Transaction Count" = "tx_total_count",
  "Average Transaction Amount" = "tx_avg_amount",
  "Total Transaction Amount" = "tx_total_amount",
  "Customer Lifetime Value" = "customer_lifetime_value",
  "Churn Probability" = "churn_probability"
)
scatter_choices_a <- scatter_choices_a[scatter_choices_a %in% names(df_a)]

corr_candidates_a <- c(
  "app_logins_frequency",
  "feature_usage_diversity",
  "active_products",
  "tx_total_count",
  "tx_total_amount",
  "weekend_transaction_ratio",
  "churn_probability",
  "customer_lifetime_value"
)
corr_candidates_a <- corr_candidates_a[corr_candidates_a %in% names(df_a)]

product_vars_b <- c(
  "savings_account",
  "credit_card",
  "personal_loan",
  "investment_account",
  "insurance_product",
  "bill_payment_user",
  "auto_savings_enabled"
)
product_vars_b <- product_vars_b[product_vars_b %in% names(df_result_b)]

# =========================
# Decision tree helpers
# =========================

tree_source_base <- df_a %>%
  mutate(
    clv_segment = if ("clv_segment" %in% names(.)) as.factor(clv_segment) else NULL,
    customer_segment = if ("customer_segment" %in% names(.)) as.factor(customer_segment) else NULL,
    income_bracket = if ("income_bracket" %in% names(.)) as.factor(income_bracket) else NULL,
    gender = if ("gender" %in% names(.)) as.factor(gender) else NULL,
    dominant_tx_type = if ("dominant_tx_type" %in% names(.)) as.factor(dominant_tx_type) else NULL,
    churn_risk = if ("churn_probability" %in% names(.)) {
      as.factor(ifelse(churn_probability > mean(churn_probability, na.rm = TRUE), "High Risk", "Low Risk"))
    } else {
      NULL
    }
  )

predictor_label_map <- c(
  "Age" = "age",
  "Income Bracket" = "income_bracket",
  "Gender" = "gender",
  "Customer Segment" = "customer_segment",
  "App Logins Frequency" = "app_logins_frequency",
  "Transaction Count" = "tx_total_count",
  "Average Transaction Amount" = "tx_avg_amount",
  "Dominant Transaction Type" = "dominant_tx_type",
  "Churn Probability" = "churn_probability",
  "Feature Usage Diversity" = "feature_usage_diversity",
  "Active Products" = "active_products",
  "Household Size" = "household_size",
  "Satisfaction Score" = "satisfaction_score",
  "NPS Score" = "nps_score"
)
predictor_label_map <- predictor_label_map[unname(predictor_label_map) %in% names(tree_source_base)]

default_tree_predictors <- c(
  "age", "income_bracket", "app_logins_frequency",
  "tx_total_count", "tx_avg_amount", "dominant_tx_type"
)
default_tree_predictors <- default_tree_predictors[default_tree_predictors %in% names(tree_source_base)]

build_tree_dataset <- function(data, target, predictors) {
  req_cols <- unique(c(target, predictors))
  out <- data %>% select(all_of(req_cols)) %>% drop_na()
  out[[target]] <- as.factor(out[[target]])
  out
}

split_train_test <- function(data, train_frac = 0.8, seed = 1234) {
  set.seed(seed)
  n <- nrow(data)
  idx <- sample(seq_len(n), size = max(2, floor(train_frac * n)))
  list(
    train = data[idx, , drop = FALSE],
    test = data[-idx, , drop = FALSE]
  )
}

compute_metrics <- function(actual, pred) {
  actual <- factor(actual)
  pred <- factor(pred, levels = levels(actual))
  cm <- table(actual, pred)
  accuracy <- sum(diag(cm)) / sum(cm)

  classes <- union(rownames(cm), colnames(cm))
  metric_tbl <- purrr::map_dfr(classes, function(cls) {
    tp <- ifelse(cls %in% rownames(cm) && cls %in% colnames(cm), cm[cls, cls], 0)
    fp <- ifelse(cls %in% colnames(cm), sum(cm[, cls]) - tp, 0)
    fn <- ifelse(cls %in% rownames(cm), sum(cm[cls, ]) - tp, 0)
    precision <- ifelse(tp + fp == 0, NA, tp / (tp + fp))
    recall <- ifelse(tp + fn == 0, NA, tp / (tp + fn))
    f1 <- ifelse(is.na(precision) || is.na(recall) || precision + recall == 0, NA, 2 * precision * recall / (precision + recall))
    tibble(class = cls, precision = precision, recall = recall, f1 = f1)
  })

  list(
    confusion = cm,
    accuracy = accuracy,
    metric_tbl = metric_tbl,
    macro_precision = mean(metric_tbl$precision, na.rm = TRUE),
    macro_recall = mean(metric_tbl$recall, na.rm = TRUE),
    macro_f1 = mean(metric_tbl$f1, na.rm = TRUE)
  )
}

tree_to_vis <- function(model) {
  frame <- as.data.frame(model$frame) %>% rownames_to_column("id")

  nodes <- tibble(
    id = frame$id,
    label = ifelse(
      frame$var == "<leaf>",
      paste0("Leaf\n", as.character(frame$yval)),
      paste0(frame$var, "\nN=", frame$n)
    ),
    title = paste0(
      "<b>Node:</b> ", frame$id,
      "<br><b>Split Variable:</b> ", frame$var,
      "<br><b>N:</b> ", frame$n,
      "<br><b>Deviance:</b> ", round(frame$dev, 3)
    ),
    shape = ifelse(frame$var == "<leaf>", "box", "ellipse")
  )

  edges <- tibble(from = character(), to = character())
  ids_num <- suppressWarnings(as.numeric(nodes$id))
  for (i in ids_num) {
    left_child <- as.character(i * 2)
    right_child <- as.character(i * 2 + 1)
    if (left_child %in% nodes$id) edges <- bind_rows(edges, tibble(from = as.character(i), to = left_child))
    if (right_child %in% nodes$id) edges <- bind_rows(edges, tibble(from = as.character(i), to = right_child))
  }

  list(nodes = nodes, edges = edges)
}

extract_rules <- function(model) {
  leaf_rows <- rownames(model$frame[model$frame$var == "<leaf>", , drop = FALSE])
  if (length(leaf_rows) == 0) return(tibble())

  paths <- path.rpart(model, nodes = as.numeric(leaf_rows), print.it = FALSE)
  purrr::imap_dfr(paths, function(p, idx) {
    rule_text <- if (length(p) <= 1) "Root node" else paste(p[-1], collapse = " & ")
    row_id <- leaf_rows[as.integer(idx)]
    frame_row <- model$frame[row_id, ]
    pred_class <- if (!is.null(model$ylevels)) model$ylevels[frame_row$yval] else as.character(frame_row$yval)

    tibble(
      rule_id = paste0("R", idx),
      node_id = row_id,
      rule = rule_text,
      predicted_class = pred_class,
      sample_size = frame_row$n,
      deviance = round(frame_row$dev, 4)
    )
  })
}

predict_one_customer <- function(model, source_data, input_list) {
  train_names <- all.vars(formula(model))[-1]
  x <- source_data[1, train_names, drop = FALSE]
  for (nm in train_names) {
    if (nm %in% names(input_list)) x[[nm]] <- input_list[[nm]]
    if (is.factor(source_data[[nm]])) x[[nm]] <- factor(x[[nm]], levels = levels(source_data[[nm]]))
  }
  pred_class <- predict(model, newdata = x, type = "class")
  pred_prob <- predict(model, newdata = x, type = "prob")
  list(newdata = x, pred_class = pred_class, pred_prob = pred_prob)
}

build_tree_bundle <- function(source_data, target, predictors, train_frac, seed, cp, minsplit, maxdepth) {
  df_model <- build_tree_dataset(source_data, target, predictors)
  validate(need(nrow(df_model) > 50, "Not enough complete cases to build the model."))

  split <- split_train_test(df_model, train_frac = train_frac, seed = seed)
  formula_str <- paste(target, "~", paste(predictors, collapse = " + "))
  fit <- rpart(
    as.formula(formula_str),
    data = split$train,
    method = "class",
    control = rpart.control(minsplit = minsplit, cp = cp, maxdepth = maxdepth)
  )
  pred <- predict(fit, newdata = split$test, type = "class")
  metrics <- compute_metrics(split$test[[target]], pred)
  imp_df <- tibble(Variable = names(fit$variable.importance %||% c()), Importance = unname(fit$variable.importance %||% c()))
  rules_tbl <- extract_rules(fit)
  vis_obj <- tree_to_vis(fit)

  list(
    target = target,
    predictors = predictors,
    df_model = df_model,
    train = split$train,
    test = split$test,
    fit = fit,
    pred = pred,
    metrics = metrics,
    imp_df = imp_df,
    rules_tbl = rules_tbl,
    vis_obj = vis_obj,
    built_from = "live"
  )
}

# =========================
# UI
# =========================
ui <- navbarPage(
  title = div(style = "font-weight:700;", "Fintech Visual Analytics"),
  id = "main_nav",
  collapsible = TRUE,

  header = tags$head(
    tags$style(HTML(" 
      body { background-color: #f5f7fb; }
      .navbar { margin-bottom: 0; border: none; box-shadow: 0 1px 8px rgba(0,0,0,0.08); }
      .navbar-default { background: linear-gradient(90deg, #173b69, #25548f); }
      .navbar-default .navbar-brand, .navbar-default .navbar-nav > li > a { color: white !important; }
      .navbar-default .navbar-nav > .active > a,
      .navbar-default .navbar-nav > .active > a:hover,
      .navbar-default .navbar-nav > .active > a:focus { background-color: rgba(255,255,255,0.12) !important; }
      .section-title { font-weight: 700; margin-top: 10px; }
      .main-section { margin-top: 8px; }
      .kpi-card {
        border-radius: 16px;
        padding: 16px;
        min-height: 118px;
        box-shadow: 0 3px 12px rgba(0,0,0,0.08);
        margin-bottom: 16px;
      }
      .kpi-title {
        font-size: 12px;
        color: #58677a;
        text-transform: uppercase;
        letter-spacing: 0.04em;
      }
      .kpi-value {
        font-size: 30px;
        font-weight: 700;
        margin-top: 8px;
        color: #1f2d3d;
      }
      .kpi-subtitle {
        font-size: 12px;
        color: #7a8694;
        margin-top: 6px;
      }
      .insight-card {
        background: white;
        border-radius: 14px;
        padding: 16px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.06);
        margin-bottom: 16px;
        min-height: 150px;
      }
      .section-note {
        background: #eef6ff;
        border-left: 4px solid #4f8fd8;
        padding: 10px 12px;
        border-radius: 8px;
        margin-bottom: 12px;
        color: #27486f;
      }
      .panel-note {
        background: #fff8e6;
        border-left: 4px solid #f0ad4e;
        padding: 12px 14px;
        border-radius: 8px;
        margin-bottom: 12px;
      }
      .app-header { padding: 18px 0 8px 0; }
      .subtle { color: #6c757d; }
      .well {
        background: white;
        border-radius: 14px;
        border: none;
        box-shadow: 0 2px 10px rgba(0,0,0,0.06);
      }
      .control-label { font-weight: 600; }
      .sidebar-panel {
        background: white;
        border-radius: 14px;
        padding: 12px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.06);
      }
      .tab-content {
        background: transparent;
        padding-top: 8px;
      }
    "))
  ),

  tabPanel(
    "Overview",
    fluidPage(
      div(class = "app-header",
          h2("Colombian Fintech Customer Insights"),
          p(class = "subtle", "Interactive visual analytics for exploration, segmentation, and interpretable modelling.")
      ),
      fluidRow(
        column(3, uiOutput("ov_kpi_customers")),
        column(3, uiOutput("ov_kpi_transactions")),
        column(3, uiOutput("ov_kpi_clv")),
        column(3, uiOutput("ov_kpi_bestk"))
      ),
      fluidRow(
        column(
          6,
          wellPanel(
            h4("Analytical Workflow"),
            tags$ol(
              tags$li("Explore customer and transaction structure."),
              tags$li("Validate targeted behavioural hypotheses."),
              tags$li("Identify latent customer personas."),
              tags$li("Interpret customer value and risk with decision trees.")
            )
          )
        ),
        column(
          6,
          wellPanel(
            h4("Quick Facts"),
            tags$ul(
              tags$li(paste("Saved LCA best class count:", best_k_b)),
              tags$li(paste("LCA current mode:", ifelse(isTRUE(fast_mode), "FAST_MODE", "FINAL_MODE"))),
              tags$li(paste("Cities available:", length(cities))),
              tags$li("Heavy raw transaction data is loaded only when needed in deploy mode.")
            )
          )
        )
      ),
      fluidRow(
        column(6, plotlyOutput("ov_city_plot", height = "340px")),
        column(6, plotlyOutput("ov_monthly_plot", height = "340px"))
      ),
      fluidRow(
        column(4, insight_card("Engagement and Retention", "Higher app engagement is consistently associated with lower churn probability across the saved analytical workflow.")),
        column(4, insight_card("Product Breadth and CLV", "Customers with more active products tend to show stronger customer lifetime value.")),
        column(4, insight_card("Segmentation Value", "Latent class analysis suggests that customer heterogeneity is substantial enough to support differentiated business strategies."))
      ),
      fluidRow(column(12, DTOutput("ov_table")))
    )
  ),

  tabPanel(
    "EDA Explorer",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        class = "sidebar-panel",
        h4("Global Filters"),
        selectInput("eda_city", "City", choices = c("All", cities), selected = "All"),
        selectInput("eda_income", "Income Bracket", choices = c("All", income_brackets), selected = "All"),
        selectInput("eda_segment", "Customer Segment", choices = c("All", customer_segments), selected = "All"),
        selectInput("eda_clv", "CLV Segment", choices = c("All", clv_segments), selected = "All"),
        selectInput("eda_tx_type", "Dominant Transaction Type", choices = c("All", dominant_transaction_types), selected = "All"),
        uiOutput("eda_date_ui"),
        hr(),
        h4("Chart Controls"),
        selectInput("eda_dist_var", "Distribution Variable", choices = numeric_choices_a, selected = if (length(numeric_choices_a) > 0) numeric_choices_a[1] else NULL),
        radioButtons("eda_dist_type", "Distribution Chart Type", choices = c("Histogram", "Density", "Boxplot"), inline = TRUE),
        selectInput("eda_group_by", "Group By", choices = group_choices_a, selected = "none"),
        hr(),
        selectInput("eda_scatter_x", "Scatter X", choices = scatter_choices_a, selected = if ("tx_total_count" %in% scatter_choices_a) "tx_total_count" else scatter_choices_a[1]),
        selectInput("eda_scatter_y", "Scatter Y", choices = scatter_choices_a, selected = if ("customer_lifetime_value" %in% scatter_choices_a) "customer_lifetime_value" else scatter_choices_a[min(2, length(scatter_choices_a))]),
        selectInput("eda_scatter_color", "Scatter Color", choices = c("None" = "none", "Customer Segment" = "customer_segment", "Income Bracket" = "income_bracket", "Gender" = "gender", "CLV Segment" = "clv_segment")[c("none", names(c("Customer Segment" = "customer_segment", "Income Bracket" = "income_bracket", "Gender" = "gender", "CLV Segment" = "clv_segment")[c("customer_segment","income_bracket","gender","clv_segment") %in% names(df_a)]))], selected = if ("customer_segment" %in% names(df_a)) "customer_segment" else "none"),
        checkboxInput("eda_add_smooth", "Add Trend Line", TRUE)
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          tabPanel(
            "Customer Profile",
            br(),
            fluidRow(column(6, plotlyOutput("eda_dist_plot", height = "350px")), column(6, plotlyOutput("eda_top_city_plot", height = "350px"))),
            br(),
            fluidRow(column(6, DTOutput("eda_summary_small")), column(6, plotlyOutput("eda_group_profile_plot", height = "350px")))
          ),
          tabPanel(
            "Transaction Behaviour",
            br(),
            fluidRow(column(12, plotlyOutput("eda_scatter_plot", height = "430px"))),
            br(),
            fluidRow(column(12, DTOutput("eda_scatter_table")))
          ),
          tabPanel(
            "Geographic & Temporal",
            br(),
            uiOutput("eda_temporal_note"),
            fluidRow(column(6, plotlyOutput("eda_geo_metric_plot", height = "350px")), column(6, plotlyOutput("eda_temporal_plot", height = "350px")))
          ),
          tabPanel(
            "Filtered Data",
            br(),
            DTOutput("eda_data_table")
          )
        )
      )
    )
  ),

  tabPanel(
    "CDA Lab",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        class = "sidebar-panel",
        h4("Hypothesis Controls"),
        selectInput(
          "cda_hypothesis",
          "Select Analytical Question",
          choices = c(
            "Income vs Total Transaction Amount" = "income_tx",
            "Customer Segment vs Behavioural Intensity" = "segment_behaviour",
            "App Engagement vs Churn Probability" = "engagement_churn",
            "Active Products vs Customer Lifetime Value" = "products_clv",
            "City vs Transaction Amount / Churn" = "city_compare",
            "Behavioural Correlation Structure" = "corr_structure"
          ),
          selected = "engagement_churn"
        ),
        radioButtons("cda_display_mode", "Display Mode", choices = c("Plot Only", "Plot + Statistical Summary", "Plot + Interpretation"), selected = "Plot + Statistical Summary"),
        hr(),
        h4("Shared Filters"),
        selectInput("cda_city", "City", choices = c("All", cities), selected = "All"),
        selectInput("cda_income", "Income Bracket", choices = c("All", income_brackets), selected = "All"),
        selectInput("cda_segment", "Customer Segment", choices = c("All", customer_segments), selected = "All")
      ),
      mainPanel(
        width = 9,
        br(),
        uiOutput("cda_question_title"),
        br(),
        fluidRow(column(8, plotlyOutput("cda_main_plot", height = "480px")), column(4, uiOutput("cda_result_cards"))),
        br(),
        fluidRow(column(12, DTOutput("cda_supporting_table")))
      )
    )
  ),

  tabPanel(
    "Segmentation Studio",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        class = "sidebar-panel",
        h4("Segmentation Controls"),
        selectInput("seg_cluster_focus", "Focus Cluster", choices = c("All", sort(unique(as.character(df_result_b$cluster_b)))), selected = "All"),
        selectInput("seg_compare_clusters", "Compare Clusters", choices = sort(unique(as.character(df_result_b$cluster_b))), selected = sort(unique(as.character(df_result_b$cluster_b)))[1:min(2, length(unique(df_result_b$cluster_b)))], multiple = TRUE),
        selectInput("seg_metric_family", "Metric Family", choices = c("Behaviour & Value", "Product Ownership", "Categorical Summary"), selected = "Behaviour & Value"),
        checkboxInput("seg_show_probs", "Show item-response probabilities", FALSE),
        hr(),
        div(class = "panel-note", strong("Model note: "), paste0("FAST_MODE = ", fast_mode, "; classes = ", paste(lca_class_range, collapse = ", "), "; nrep = ", lca_nrep, "; maxiter = ", lca_maxiter))
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          tabPanel(
            "Model Selection",
            br(),
            fluidRow(column(4, plotlyOutput("seg_bic_plot", height = "320px")), column(4, plotlyOutput("seg_aic_plot", height = "320px")), column(4, plotlyOutput("seg_entropy_plot", height = "320px"))),
            br(),
            DTOutput("seg_model_table")
          ),
          tabPanel(
            "Persona Explorer",
            br(),
            fluidRow(column(3, uiOutput("seg_kpi_cluster_size")), column(3, uiOutput("seg_kpi_cluster_share")), column(3, uiOutput("seg_kpi_cluster_clv")), column(3, uiOutput("seg_kpi_cluster_risk"))),
            br(),
            fluidRow(column(5, uiOutput("seg_persona_text")), column(7, plotlyOutput("seg_profile_plot", height = "350px"))),
            br(),
            fluidRow(column(12, plotlyOutput("seg_heatmap_plot", height = "380px")))
          ),
          tabPanel(
            "Cluster Comparison",
            br(),
            fluidRow(column(8, plotlyOutput("seg_compare_plot", height = "420px")), column(4, DTOutput("seg_compare_table")))
          ),
          tabPanel(
            "Customer Drill-down",
            br(),
            DTOutput("seg_customer_table")
          ),
          tabPanel(
            "Model Details",
            br(),
            conditionalPanel(condition = "input.seg_show_probs == true", verbatimTextOutput("seg_probs_text")),
            DTOutput("seg_summary_table")
          )
        )
      )
    )
  ),

  tabPanel(
    "Decision Tree Lab",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        class = "sidebar-panel",
        h4("Model Builder"),
        section_note("Deploy version loads the saved app quickly, then builds live tree models only when this page is opened or rebuilt."),
        selectInput("tree_target", "Target Variable", choices = c("CLV Segment" = "clv_segment", "Churn Risk" = "churn_risk"), selected = "clv_segment"),
        uiOutput("tree_predictor_ui"),
        sliderInput("tree_train_frac", "Training Data Split (%)", min = 50, max = 90, value = 80, step = 5),
        sliderInput("tree_cp", "Complexity Parameter (cp)", min = 0.001, max = 0.05, value = 0.01, step = 0.001),
        sliderInput("tree_minsplit", "Minimum Split", min = 10, max = 100, value = 20, step = 5),
        sliderInput("tree_maxdepth", "Maximum Depth", min = 2, max = 8, value = 5, step = 1),
        numericInput("tree_seed", "Random Seed", value = 6082, min = 1),
        actionButton("tree_rebuild", "Rebuild Model", class = "btn-primary"),
        hr(),
        h4("What-if Simulator"),
        numericInput("sim_age", "Age", value = 35, min = 18, max = 90),
        selectInput("sim_income", "Income Bracket", choices = income_brackets, selected = income_brackets[1] %||% NULL),
        selectInput("sim_gender", "Gender", choices = sort(unique(na.omit(as.character(tree_source_base$gender)))), selected = sort(unique(na.omit(as.character(tree_source_base$gender))))[1] %||% NULL),
        selectInput("sim_segment", "Customer Segment", choices = customer_segments, selected = customer_segments[1] %||% NULL),
        numericInput("sim_logins", "App Logins Frequency", value = 15, min = 0),
        numericInput("sim_tx_count", "Transaction Count", value = 10, min = 0),
        numericInput("sim_tx_avg", "Average Transaction Amount", value = 50000, min = 0),
        numericInput("sim_products", "Active Products", value = 2, min = 0),
        selectInput("sim_dom_tx", "Dominant Transaction Type", choices = dominant_transaction_types, selected = dominant_transaction_types[1] %||% NULL),
        numericInput("sim_churn_prob", "Churn Probability", value = 0.25, min = 0, max = 1, step = 0.01),
        numericInput("sim_feature_div", "Feature Usage Diversity", value = 4, min = 0),
        numericInput("sim_household", "Household Size", value = 3, min = 1),
        numericInput("sim_satisfaction", "Satisfaction Score", value = 7, min = 0, max = 10),
        numericInput("sim_nps", "NPS Score", value = 20, min = -100, max = 100)
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          tabPanel(
            "Interactive Tree",
            br(),
            uiOutput("tree_loading_note"),
            fluidRow(column(4, uiOutput("tree_model_info")), column(8, visNetworkOutput("tree_vis_plot", height = "620px")))
          ),
          tabPanel(
            "Model Evaluation",
            br(),
            uiOutput("tree_eval_note"),
            fluidRow(column(3, uiOutput("tree_kpi_accuracy")), column(3, uiOutput("tree_kpi_precision")), column(3, uiOutput("tree_kpi_recall")), column(3, uiOutput("tree_kpi_f1"))),
            br(),
            fluidRow(column(6, plotlyOutput("tree_cm_plot", height = "360px")), column(6, DTOutput("tree_metric_table")))
          ),
          tabPanel(
            "Variable Importance",
            br(),
            fluidRow(column(8, plotlyOutput("tree_importance_plot", height = "420px")), column(4, DTOutput("tree_importance_table")))
          ),
          tabPanel(
            "Rule Table",
            br(),
            DTOutput("tree_rule_table")
          ),
          tabPanel(
            "What-if Simulator",
            br(),
            fluidRow(column(4, uiOutput("sim_pred_class")), column(4, uiOutput("sim_top_prob")), column(4, uiOutput("sim_rule_note"))),
            br(),
            fluidRow(column(12, DTOutput("sim_prob_table")))
          )
        )
      )
    )
  ),

  tabPanel(
    "Strategy Summary",
    fluidPage(
      br(),
      h3("Cross-Module Strategy Summary"),
      fluidRow(
        column(4, insight_card("Retain", "Customers with lower app engagement and higher saved risk signals should be prioritised in retention-oriented campaigns.")),
        column(4, insight_card("Grow", "Customers with higher product breadth and stronger behavioural intensity are good candidates for cross-sell and loyalty strategies.")),
        column(4, insight_card("Segment", "The saved LCA results support persona-led strategy design rather than one-size-fits-all treatment."))
      ),
      fluidRow(column(6, DTOutput("strat_cluster_table")), column(6, DTOutput("strat_tree_table")))
    )
  ),

  tabPanel(
    "User Guide",
    fluidPage(
      br(),
      h3("How to Use This Application"),
      tags$ol(
        tags$li("Use Overview for the project narrative and key facts."),
        tags$li("Use EDA Explorer for open-ended exploration with filters and variable selection."),
        tags$li("Use CDA Lab to inspect specific hypothesis-driven comparisons."),
        tags$li("Use Segmentation Studio to explore saved LCA results and customer personas."),
        tags$li("Use Decision Tree Lab to rebuild a tree model with different parameters and simulate a customer profile."),
        tags$li("Use Strategy Summary for a concise business-facing interpretation.")
      )
    )
  )
)

# =========================
# Server
# =========================
server <- function(input, output, session) {
  common_cache <- reactiveVal(NULL)

  get_common_data <- function() {
    cache <- common_cache()
    if (!is.null(cache)) return(cache)
    dat <- tryCatch(safe_read_rds("common_data.rds"), error = function(e) NULL)
    if (!is.null(dat)) {
      tx <- safe_extract(dat, "transactions_raw", tibble())
      if ("date" %in% names(tx)) tx <- tx %>% mutate(date = as.Date(date))
      dat$transactions_raw <- tx
    }
    common_cache(dat)
    dat
  }

  get_customer_raw <- reactive({ safe_extract(get_common_data(), "customer_raw", tibble()) })
  get_transactions_raw <- reactive({ safe_extract(get_common_data(), "transactions_raw", tibble()) })
  get_tx_summary <- reactive({ safe_extract(get_common_data(), "tx_summary", tibble()) })

  # -------------------------
  # Overview
  # -------------------------
  output$ov_kpi_customers <- renderUI({
    kpi_card("Customers", comma(nrow(df_a)), "Customer-level dataset", "#eef6ff")
  })

  output$ov_kpi_transactions <- renderUI({
    approx_tx <- if ("tx_total_count" %in% names(df_a)) sum(df_a$tx_total_count, na.rm = TRUE) else NA_real_
    kpi_card("Recorded Transactions", comma(round(approx_tx, 0)), "Approximate total from customer summaries", "#f2fff3")
  })

  output$ov_kpi_clv <- renderUI({
    avg_clv <- if ("customer_lifetime_value" %in% names(df_a)) mean(df_a$customer_lifetime_value, na.rm = TRUE) else NA
    kpi_card("Average CLV", comma(round(avg_clv, 0)), "Saved source data", "#fff7e8")
  })

  output$ov_kpi_bestk <- renderUI({
    kpi_card("Best LCA Classes", as.character(best_k_b), if (isTRUE(fast_mode)) "FAST_MODE result" else "Saved result", "#f7f0ff")
  })

  output$ov_city_plot <- renderPlotly({
    req(nrow(overview_top_cities) > 0)
    p <- ggplot(overview_top_cities, aes(x = reorder(city_a, n), y = n, fill = n, text = paste0(city_a, "<br>Customers: ", comma(n)))) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      labs(title = "Top Cities by Customer Count", x = NULL, y = "Customers") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$ov_monthly_plot <- renderPlotly({
    tx <- get_transactions_raw()
    validate(need(nrow(tx) > 0 && all(c("date", "amount") %in% names(tx)), "Monthly transaction data is available only when common_data.rds is included in the deploy bundle."))
    plot_tbl <- tx %>%
      mutate(month = floor_date(date, unit = "month")) %>%
      group_by(month) %>%
      summarise(total_amount = sum(amount, na.rm = TRUE), .groups = "drop")

    p <- ggplot(plot_tbl, aes(x = month, y = total_amount, text = paste0(month, "<br>Total Amount: ", comma(round(total_amount, 0))))) +
      geom_line(linewidth = 1, color = "#2c7fb8") +
      geom_point(size = 2, color = "#2c7fb8") +
      scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
      labs(title = "Monthly Transaction Amount", x = NULL, y = "Amount") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$ov_table <- renderDT({
    datatable(summary_tbl_a, rownames = FALSE, options = list(dom = "t", scrollX = TRUE), server = TRUE)
  })

  # -------------------------
  # EDA filters
  # -------------------------
  output$eda_date_ui <- renderUI({
    tx <- get_transactions_raw()
    if (!("date" %in% names(tx)) || nrow(tx) == 0) return(section_note("Date filtering is available when common_data.rds is included in deployment."))
    dateRangeInput(
      "eda_date",
      "Date Range",
      start = min(tx$date, na.rm = TRUE),
      end = max(tx$date, na.rm = TRUE),
      min = min(tx$date, na.rm = TRUE),
      max = max(tx$date, na.rm = TRUE)
    )
  })

  output$eda_temporal_note <- renderUI({
    tx <- get_transactions_raw()
    if (!("date" %in% names(tx)) || nrow(tx) == 0) {
      section_note("Temporal plots require common_data.rds. Other EDA views remain fully available in deploy mode.")
    }
  })

  filtered_customers_eda <- reactive({
    req(nrow(df_a) > 0)
    out <- df_a
    if (!is.null(input$eda_city) && input$eda_city != "All" && "city_a" %in% names(out)) out <- out %>% filter(city_a == input$eda_city)
    if (!is.null(input$eda_income) && input$eda_income != "All" && "income_bracket" %in% names(out)) out <- out %>% filter(income_bracket == input$eda_income)
    if (!is.null(input$eda_segment) && input$eda_segment != "All" && "customer_segment" %in% names(out)) out <- out %>% filter(customer_segment == input$eda_segment)
    if (!is.null(input$eda_clv) && input$eda_clv != "All" && "clv_segment" %in% names(out)) out <- out %>% filter(clv_segment == input$eda_clv)
    if (!is.null(input$eda_tx_type) && input$eda_tx_type != "All" && "dominant_tx_type" %in% names(out)) out <- out %>% filter(dominant_tx_type == input$eda_tx_type)
    out
  })

  filtered_transactions_eda <- reactive({
    tx <- get_transactions_raw()
    req(nrow(tx) > 0)
    req(nrow(filtered_customers_eda()) > 0)
    out <- tx %>% filter(customer_id %in% filtered_customers_eda()$customer_id)
    if (!is.null(input$eda_date) && "date" %in% names(out)) out <- out %>% filter(date >= input$eda_date[1], date <= input$eda_date[2])
    out
  })

  output$eda_dist_plot <- renderPlotly({
    req(input$eda_dist_var)
    req(input$eda_dist_var %in% names(filtered_customers_eda()))
    df <- filtered_customers_eda()

    if (input$eda_dist_type == "Histogram") {
      p <- ggplot(df, aes(x = .data[[input$eda_dist_var]])) +
        geom_histogram(bins = 30, fill = "#3182bd", color = "white", alpha = 0.9) +
        labs(title = paste("Distribution of", input$eda_dist_var), x = NULL, y = "Count") +
        theme_minimal(base_size = 13)
    } else if (input$eda_dist_type == "Density") {
      group_var <- input$eda_group_by
      if (!is.null(group_var) && group_var != "none" && group_var %in% names(df)) {
        p <- ggplot(df, aes(x = .data[[input$eda_dist_var]], color = .data[[group_var]], fill = .data[[group_var]])) +
          geom_density(alpha = 0.2) +
          labs(title = paste("Density of", input$eda_dist_var), x = NULL, y = "Density", color = group_var, fill = group_var) +
          theme_minimal(base_size = 13)
      } else {
        p <- ggplot(df, aes(x = .data[[input$eda_dist_var]])) +
          geom_density(fill = "#6baed6", alpha = 0.5) +
          labs(title = paste("Density of", input$eda_dist_var), x = NULL, y = "Density") +
          theme_minimal(base_size = 13)
      }
    } else {
      group_var <- input$eda_group_by
      validate(need(group_var != "none" && group_var %in% names(df), "Please choose a valid grouping variable for boxplot."))
      p <- ggplot(df, aes(x = .data[[group_var]], y = .data[[input$eda_dist_var]], fill = .data[[group_var]])) +
        geom_boxplot(outlier.alpha = 0.15, show.legend = FALSE) +
        labs(title = paste(input$eda_dist_var, "by", group_var), x = NULL, y = input$eda_dist_var) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle = 20, hjust = 1))
    }
    ggplotly(p)
  })

  output$eda_top_city_plot <- renderPlotly({
    req("city_a" %in% names(filtered_customers_eda()))
    plot_tbl <- filtered_customers_eda() %>% count(city_a, sort = TRUE) %>% slice_head(n = 10)
    p <- ggplot(plot_tbl, aes(x = reorder(city_a, n), y = n, fill = n, text = paste0(city_a, "<br>Customers: ", comma(n)))) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      labs(title = "Top Cities in Current Filter", x = NULL, y = "Customers") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$eda_summary_small <- renderDT({
    tbl <- filtered_customers_eda() %>% summarise(
      customers = n(),
      avg_clv = round(mean(customer_lifetime_value, na.rm = TRUE), 2),
      avg_churn = round(mean(churn_probability, na.rm = TRUE), 4),
      avg_products = round(mean(active_products, na.rm = TRUE), 2),
      avg_logins = round(mean(app_logins_frequency, na.rm = TRUE), 2)
    )
    datatable(tbl, rownames = FALSE, options = list(dom = "t", scrollX = TRUE), server = TRUE)
  })

  output$eda_group_profile_plot <- renderPlotly({
    req(input$eda_group_by)
    req(input$eda_group_by != "none")
    req(input$eda_group_by %in% names(filtered_customers_eda()))
    plot_tbl <- filtered_customers_eda() %>%
      group_by(.data[[input$eda_group_by]]) %>%
      summarise(
        avg_logins = mean(app_logins_frequency, na.rm = TRUE),
        avg_products = mean(active_products, na.rm = TRUE),
        avg_clv = mean(customer_lifetime_value, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(group = 1) %>%
      pivot_longer(-group, names_to = "metric", values_to = "value")

    p <- ggplot(plot_tbl, aes(x = group, y = value, fill = metric, text = paste0(group, "<br>", metric, ": ", round(value, 2)))) +
      geom_col(position = "dodge") +
      labs(title = paste("Profile Summary by", input$eda_group_by), x = NULL, y = "Average Value", fill = "Metric") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 20, hjust = 1))
    ggplotly(p, tooltip = "text")
  })

  output$eda_scatter_plot <- renderPlotly({
    req(input$eda_scatter_x, input$eda_scatter_y)
    req(input$eda_scatter_x %in% names(filtered_customers_eda()))
    req(input$eda_scatter_y %in% names(filtered_customers_eda()))

    color_var <- input$eda_scatter_color
    if (!is.null(color_var) && color_var != "none" && color_var %in% names(filtered_customers_eda())) {
      p <- ggplot(filtered_customers_eda(), aes(x = .data[[input$eda_scatter_x]], y = .data[[input$eda_scatter_y]], color = .data[[color_var]], text = paste0("Customer ID: ", customer_id, "<br>", input$eda_scatter_x, ": ", round(.data[[input$eda_scatter_x]], 2), "<br>", input$eda_scatter_y, ": ", round(.data[[input$eda_scatter_y]], 2)))) +
        geom_point(alpha = 0.45, size = 1.7)
      if (isTRUE(input$eda_add_smooth)) p <- p + geom_smooth(method = "lm", se = FALSE, linewidth = 0.8)
      p <- p + labs(title = "Behaviour Explorer", x = input$eda_scatter_x, y = input$eda_scatter_y, color = color_var) + theme_minimal(base_size = 13)
    } else {
      p <- ggplot(filtered_customers_eda(), aes(x = .data[[input$eda_scatter_x]], y = .data[[input$eda_scatter_y]], text = paste0("Customer ID: ", customer_id, "<br>", input$eda_scatter_x, ": ", round(.data[[input$eda_scatter_x]], 2), "<br>", input$eda_scatter_y, ": ", round(.data[[input$eda_scatter_y]], 2)))) +
        geom_point(alpha = 0.45, size = 1.7, color = "#2c7fb8")
      if (isTRUE(input$eda_add_smooth)) p <- p + geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = "#e31a1c")
      p <- p + labs(title = "Behaviour Explorer", x = input$eda_scatter_x, y = input$eda_scatter_y) + theme_minimal(base_size = 13)
    }
    ggplotly(p, tooltip = "text")
  })

  output$eda_scatter_table <- renderDT({
    req(input$eda_scatter_x, input$eda_scatter_y)
    tbl <- filtered_customers_eda() %>% select(customer_id, all_of(input$eda_scatter_x), all_of(input$eda_scatter_y))
    datatable(tbl, filter = "top", rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE), server = TRUE)
  })

  output$eda_geo_metric_plot <- renderPlotly({
    req("city_a" %in% names(filtered_customers_eda()))
    plot_tbl <- filtered_customers_eda() %>%
      group_by(city_a) %>%
      summarise(avg_clv = mean(customer_lifetime_value, na.rm = TRUE), avg_churn = mean(churn_probability, na.rm = TRUE), .groups = "drop") %>%
      slice_max(order_by = avg_clv, n = 10)
    p <- ggplot(plot_tbl, aes(x = reorder(city_a, avg_clv), y = avg_clv, fill = avg_churn, text = paste0(city_a, "<br>Avg CLV: ", comma(round(avg_clv, 0)), "<br>Avg Churn: ", percent(avg_churn, accuracy = 0.1)))) +
      geom_col() +
      coord_flip() +
      labs(title = "Top Cities by Average CLV", x = NULL, y = "Average CLV", fill = "Avg Churn") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$eda_temporal_plot <- renderPlotly({
    tx <- filtered_transactions_eda()
    req(nrow(tx) > 0)
    req("date" %in% names(tx))
    plot_tbl <- tx %>% mutate(month = floor_date(date, unit = "month")) %>% group_by(month) %>% summarise(transaction_count = n(), total_amount = sum(amount, na.rm = TRUE), .groups = "drop")
    p <- ggplot(plot_tbl, aes(x = month, y = transaction_count, text = paste0(month, "<br>Transactions: ", comma(transaction_count), "<br>Total Amount: ", comma(round(total_amount, 0))))) +
      geom_line(linewidth = 1, color = "#1f78b4") +
      geom_point(size = 2, color = "#1f78b4") +
      labs(title = "Temporal Transaction Pattern", x = NULL, y = "Transaction Count") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$eda_data_table <- renderDT({
    datatable(filtered_customers_eda(), filter = "top", rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE)
  })

  # -------------------------
  # CDA
  # -------------------------
  filtered_customers_cda <- reactive({
    req(nrow(df_a) > 0)
    out <- df_a
    if (!is.null(input$cda_city) && input$cda_city != "All" && "city_a" %in% names(out)) out <- out %>% filter(city_a == input$cda_city)
    if (!is.null(input$cda_income) && input$cda_income != "All" && "income_bracket" %in% names(out)) out <- out %>% filter(income_bracket == input$cda_income)
    if (!is.null(input$cda_segment) && input$cda_segment != "All" && "customer_segment" %in% names(out)) out <- out %>% filter(customer_segment == input$cda_segment)
    out
  })

  output$cda_question_title <- renderUI({
    qtxt <- switch(
      input$cda_hypothesis,
      income_tx = "Do higher-income customers generate larger total transaction amounts?",
      segment_behaviour = "Do predefined customer segments differ in behavioural intensity?",
      engagement_churn = "Is stronger app engagement associated with lower churn probability?",
      products_clv = "Do customers with more active products show higher lifetime value?",
      city_compare = "Do major cities differ in average transaction amount and churn risk?",
      corr_structure = "Do key behavioural variables show a coherent correlation structure?"
    )
    div(h3("CDA Lab"), p(class = "subtle", qtxt))
  })

  cda_results <- reactive({
    df <- filtered_customers_cda()
    req(nrow(df) > 10)
    hyp <- input$cda_hypothesis

    if (hyp == "income_tx") {
      test <- kruskal.test(tx_total_amount ~ income_bracket, data = df)
      plot_data <- df %>% mutate(log_amount = log1p(tx_total_amount))
      plot_obj <- ggplot(plot_data, aes(x = income_bracket, y = log_amount, fill = income_bracket)) +
        geom_boxplot(outlier.alpha = 0.15, show.legend = FALSE) +
        labs(title = "Transaction Amount by Income Bracket", x = NULL, y = "log(1 + total transaction amount)") +
        theme_minimal(base_size = 13)
      tbl <- df %>% group_by(income_bracket) %>% summarise(median_tx_amount = median(tx_total_amount, na.rm = TRUE), avg_tx_amount = mean(tx_total_amount, na.rm = TRUE), n = n(), .groups = "drop")
      list(plot = plot_obj, stat_title = "Kruskal-Wallis Test", stat_value = signif(test$p.value, 4), stat_note = "p-value", interpretation = ifelse(test$p.value < 0.05, "The distributions differ across income groups.", "No strong evidence of distributional difference across income groups."), table = tbl)
    } else if (hyp == "segment_behaviour") {
      tbl <- df %>% group_by(customer_segment) %>% summarise(median_tx_count = median(tx_total_count, na.rm = TRUE), median_type_diversity = median(tx_type_diversity, na.rm = TRUE), median_tx_amount = median(tx_total_amount, na.rm = TRUE), .groups = "drop") %>% pivot_longer(-customer_segment, names_to = "metric", values_to = "value")
      plot_obj <- ggplot(tbl, aes(x = customer_segment, y = value, fill = metric)) + geom_col(position = "dodge") + labs(title = "Behavioural Intensity Across Customer Segments", x = NULL, y = "Median value", fill = "Metric") + theme_minimal(base_size = 13)
      list(plot = plot_obj, stat_title = "Comparison Type", stat_value = "Grouped Summary", stat_note = "Descriptive comparison", interpretation = "Power and regular customers typically show stronger behavioural activity than inactive and occasional customers.", table = tbl)
    } else if (hyp == "engagement_churn") {
      cor_test <- cor.test(~ app_logins_frequency + churn_probability, data = df, method = "spearman", use = "complete.obs")
      tbl <- df %>% mutate(login_decile = ntile(app_logins_frequency, 10)) %>% group_by(login_decile) %>% summarise(avg_login_frequency = mean(app_logins_frequency, na.rm = TRUE), avg_churn_probability = mean(churn_probability, na.rm = TRUE), .groups = "drop")
      plot_obj <- ggplot(tbl, aes(x = avg_login_frequency, y = avg_churn_probability)) +
        geom_line(linewidth = 1, color = "#1f78b4") + geom_point(size = 2.5, color = "#1f78b4") +
        geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "#e31a1c") +
        scale_y_continuous(labels = percent_format(accuracy = 1)) +
        labs(title = "Engagement vs Churn Probability", x = "Average App Login Frequency", y = "Average Churn Probability") +
        theme_minimal(base_size = 13)
      list(plot = plot_obj, stat_title = "Spearman Correlation", stat_value = round(unname(cor_test$estimate), 3), stat_note = paste0("p = ", signif(cor_test$p.value, 4)), interpretation = ifelse(unname(cor_test$estimate) < 0, "Higher engagement is associated with lower churn probability.", "Higher engagement is not clearly associated with lower churn probability."), table = tbl)
    } else if (hyp == "products_clv") {
      cor_test <- cor.test(~ active_products + customer_lifetime_value, data = df, method = "spearman", use = "complete.obs")
      plot_obj <- ggplot(df %>% mutate(log_clv = log1p(customer_lifetime_value)), aes(x = factor(active_products), y = log_clv, fill = factor(active_products))) + geom_boxplot(outlier.alpha = 0.15, show.legend = FALSE) + labs(title = "CLV by Number of Active Products", x = "Active Products", y = "log(1 + CLV)") + theme_minimal(base_size = 13)
      tbl <- df %>% group_by(active_products) %>% summarise(avg_clv = mean(customer_lifetime_value, na.rm = TRUE), median_clv = median(customer_lifetime_value, na.rm = TRUE), n = n(), .groups = "drop")
      list(plot = plot_obj, stat_title = "Spearman Correlation", stat_value = round(unname(cor_test$estimate), 3), stat_note = paste0("p = ", signif(cor_test$p.value, 4)), interpretation = "Customers with more active products tend to have stronger lifetime value.", table = tbl)
    } else if (hyp == "city_compare") {
      validate(need("city_a" %in% names(df), "city_a is not available in the saved EDA/CDA data."))
      tbl <- df %>% count(city_a, sort = TRUE) %>% slice_head(n = 8) %>% select(city_a) %>%
        left_join(df %>% group_by(city_a) %>% summarise(median_tx_total_amount = median(tx_total_amount, na.rm = TRUE), avg_churn_probability = mean(churn_probability, na.rm = TRUE), .groups = "drop"), by = "city_a") %>%
        pivot_longer(cols = c(median_tx_total_amount, avg_churn_probability), names_to = "metric", values_to = "value")
      plot_obj <- ggplot(tbl, aes(x = reorder(city_a, value), y = value, fill = metric)) + geom_col(position = "dodge") + coord_flip() + labs(title = "City Comparison", x = NULL, y = "Value", fill = "Metric") + theme_minimal(base_size = 13)
      list(plot = plot_obj, stat_title = "Comparison Type", stat_value = "Top 8 Cities", stat_note = "Descriptive comparison", interpretation = "Major cities do not look identical in either spending level or churn profile.", table = tbl)
    } else {
      corr_df <- df %>% select(all_of(corr_candidates_a))
      corr_mat <- cor(corr_df, use = "pairwise.complete.obs", method = "spearman")
      corr_long <- as.data.frame(as.table(corr_mat)) %>% rename(var1 = Var1, var2 = Var2, corr = Freq)
      plot_obj <- ggplot(corr_long, aes(x = var1, y = var2, fill = corr, text = paste0(var1, " vs ", var2, ": ", round(corr, 2)))) +
        geom_tile(color = "white") + geom_text(aes(label = round(corr, 2)), size = 3) +
        scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0) +
        labs(title = "Behavioural Correlation Structure", x = NULL, y = NULL, fill = "Correlation") +
        theme_minimal(base_size = 13) + theme(axis.text.x = element_text(angle = 35, hjust = 1))
      list(plot = plot_obj, stat_title = "Matrix Type", stat_value = "Spearman", stat_note = paste(length(corr_candidates_a), "variables"), interpretation = "The saved behavioural signals move together in a coherent structure: value-oriented variables tend to align, while churn is generally opposed to engagement and value.", table = corr_long)
    }
  })

  output$cda_main_plot <- renderPlotly({ ggplotly(cda_results()$plot, tooltip = "text") })
  output$cda_result_cards <- renderUI({
    req(cda_results())
    if (input$cda_display_mode == "Plot Only") return(NULL)
    tagList(kpi_card(cda_results()$stat_title, cda_results()$stat_value, cda_results()$stat_note, "#eef6ff"), insight_card("Interpretation", cda_results()$interpretation))
  })
  output$cda_supporting_table <- renderDT({ datatable(cda_results()$table, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })

  # -------------------------
  # Segmentation Studio
  # -------------------------
  cluster_profile_tbl <- reactive({
    req(nrow(df_result_b) > 0)
    out <- df_result_b %>% mutate(across(all_of(product_vars_b), ~ ifelse(as.integer(as.character(.)) == 2, 1, 0)))
    if ("cluster_b" %in% names(out)) {
      out %>% group_by(cluster_b) %>% summarise(
        n = n(),
        avg_products = if ("active_products_group_b" %in% names(out)) mean(as.numeric(active_products_group_b), na.rm = TRUE) else NA_real_,
        avg_logins = if ("app_login_group_b" %in% names(out)) mean(as.numeric(app_login_group_b), na.rm = TRUE) else NA_real_,
        avg_tx_count = if ("tx_count_group_b" %in% names(out)) mean(as.numeric(tx_count_group_b), na.rm = TRUE) else NA_real_,
        avg_clv = if ("clv_value_group_b" %in% names(out)) mean(as.numeric(clv_value_group_b), na.rm = TRUE) else NA_real_,
        avg_churn = if ("churn_group_b" %in% names(out)) mean(as.numeric(churn_group_b), na.rm = TRUE) else NA_real_,
        across(any_of(product_vars_b), mean, .names = "{.col}"),
        .groups = "drop"
      )
    } else tibble()
  })

  focused_cluster_data <- reactive({
    req(nrow(df_result_b) > 0)
    if (is.null(input$seg_cluster_focus) || input$seg_cluster_focus == "All") df_result_b else df_result_b %>% filter(as.character(cluster_b) == input$seg_cluster_focus)
  })

  focused_cluster_profile <- reactive({
    req(nrow(cluster_profile_tbl()) > 0)
    if (is.null(input$seg_cluster_focus) || input$seg_cluster_focus == "All") cluster_profile_tbl() %>% slice(1) else cluster_profile_tbl() %>% filter(as.character(cluster_b) == input$seg_cluster_focus)
  })

  persona_text_for_cluster <- reactive({
    req(nrow(focused_cluster_profile()) > 0)
    row <- focused_cluster_profile()[1, ]
    if (!is.na(row$avg_clv) && !is.na(row$avg_churn) && row$avg_clv >= 2.5 && row$avg_churn <= 2) {
      list(title = "High-value digitally engaged customers", body = "This cluster appears relatively strong on value potential and comparatively lower on risk. It is a strong candidate for cross-sell, premium service, and loyalty initiatives.")
    } else if (!is.na(row$avg_churn) && row$avg_churn >= 2.5) {
      list(title = "At-risk lower-engagement customers", body = "This cluster appears relatively weaker on engagement or stronger on risk indicators. It is a suitable target for retention campaigns and behavioural nudges.")
    } else {
      list(title = "Mainstream medium-value customers", body = "This cluster appears more balanced and mainstream. It is suitable for broad product education, engagement building, and selective upsell campaigns.")
    }
  })

  output$seg_bic_plot <- renderPlotly({ ggplotly(ggplot(model_stats_b, aes(x = nclass, y = BIC)) + geom_line(linewidth = 0.9, color = "#2c7fb8") + geom_point(size = 3, color = "#2c7fb8") + labs(title = "BIC by Number of Classes", x = "Classes", y = "BIC") + theme_minimal(base_size = 13)) })
  output$seg_aic_plot <- renderPlotly({ ggplotly(ggplot(model_stats_b, aes(x = nclass, y = AIC)) + geom_line(linewidth = 0.9, color = "#d95f0e") + geom_point(size = 3, color = "#d95f0e") + labs(title = "AIC by Number of Classes", x = "Classes", y = "AIC") + theme_minimal(base_size = 13)) })
  output$seg_entropy_plot <- renderPlotly({ ggplotly(ggplot(model_stats_b, aes(x = nclass, y = entropy)) + geom_line(linewidth = 0.9, color = "#238b45") + geom_point(size = 3, color = "#238b45") + scale_y_continuous(labels = percent_format(accuracy = 1)) + labs(title = "Entropy by Number of Classes", x = "Classes", y = "Entropy") + theme_minimal(base_size = 13)) })
  output$seg_model_table <- renderDT({ datatable(model_stats_b, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })

  output$seg_kpi_cluster_size <- renderUI({ kpi_card("Cluster Size", comma(focused_cluster_profile()$n[1]), "Customers", "#eef6ff") })
  output$seg_kpi_cluster_share <- renderUI({ share <- focused_cluster_profile()$n[1] / sum(cluster_profile_tbl()$n); kpi_card("Cluster Share", percent(share, accuracy = 0.1), "Of saved cluster result", "#f2fff3") })
  output$seg_kpi_cluster_clv <- renderUI({ kpi_card("Value Signal", round(focused_cluster_profile()$avg_clv[1], 2), "Ordinal grouped measure", "#fff7e8") })
  output$seg_kpi_cluster_risk <- renderUI({ kpi_card("Risk Signal", round(focused_cluster_profile()$avg_churn[1], 2), "Ordinal grouped measure", "#f7f0ff") })
  output$seg_persona_text <- renderUI({ insight_card(persona_text_for_cluster()$title, persona_text_for_cluster()$body) })

  output$seg_profile_plot <- renderPlotly({
    tbl <- focused_cluster_profile() %>% select(cluster_b, avg_products, avg_logins, avg_tx_count, avg_clv, avg_churn) %>% pivot_longer(-cluster_b, names_to = "metric", values_to = "value")
    p <- ggplot(tbl, aes(x = metric, y = value, fill = metric, text = paste0(metric, ": ", round(value, 2)))) +
      geom_col(show.legend = FALSE) +
      labs(title = "Focused Cluster Profile", x = NULL, y = "Grouped average") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 25, hjust = 1))
    ggplotly(p, tooltip = "text")
  })

  output$seg_heatmap_plot <- renderPlotly({
    req(length(product_vars_b) > 0)
    plot_tbl <- focused_cluster_data() %>%
      mutate(across(all_of(product_vars_b), ~ ifelse(as.integer(as.character(.)) == 2, 1, 0))) %>%
      group_by(cluster_b) %>%
      summarise(across(all_of(product_vars_b), mean), .groups = "drop") %>%
      pivot_longer(-cluster_b, names_to = "feature", values_to = "rate")
    p <- ggplot(plot_tbl, aes(x = feature, y = cluster_b, fill = rate, text = paste0("Cluster ", cluster_b, "<br>", feature, ": ", percent(rate, accuracy = 0.1)))) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#f1eef6", high = "#045a8d", labels = percent_format(accuracy = 1)) +
      labs(title = "Product Ownership Heatmap", x = NULL, y = "Cluster", fill = "Rate") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    ggplotly(p, tooltip = "text")
  })

  compare_cluster_tbl <- reactive({ cluster_profile_tbl() %>% filter(as.character(cluster_b) %in% input$seg_compare_clusters) })
  output$seg_compare_plot <- renderPlotly({
    tbl <- compare_cluster_tbl() %>% select(cluster_b, avg_products, avg_logins, avg_tx_count, avg_clv, avg_churn) %>% pivot_longer(-cluster_b, names_to = "metric", values_to = "value")
    p <- ggplot(tbl, aes(x = metric, y = value, fill = cluster_b, text = paste0("Cluster ", cluster_b, "<br>", metric, ": ", round(value, 2)))) + geom_col(position = "dodge") + labs(title = "Cluster Comparison", x = NULL, y = "Grouped average", fill = "Cluster") + theme_minimal(base_size = 13) + theme(axis.text.x = element_text(angle = 25, hjust = 1))
    ggplotly(p, tooltip = "text")
  })
  output$seg_compare_table <- renderDT({ datatable(compare_cluster_tbl(), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })
  output$seg_customer_table <- renderDT({ datatable(focused_cluster_data(), filter = "top", rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })
  output$seg_probs_text <- renderPrint({ req(!is.null(lca_probs_b)); lca_probs_b })
  output$seg_summary_table <- renderDT({ datatable(cluster_summary_b, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })

  # -------------------------
  # Decision Tree Lab
  # -------------------------
  output$tree_predictor_ui <- renderUI({
    current_target <- input$tree_target %||% "clv_segment"
    predictor_values <- unname(predictor_label_map)
    available_values <- setdiff(predictor_values, current_target)
    available_values <- available_values[available_values %in% names(tree_source_base)]
    available_choices <- predictor_label_map[match(available_values, unname(predictor_label_map))]
    names(available_choices) <- names(predictor_label_map)[match(available_values, unname(predictor_label_map))]
    default_selected <- intersect(default_tree_predictors, available_values)
    selectInput("tree_predictors", "Predictors", choices = available_choices, selected = default_selected, multiple = TRUE)
  })

  tree_bundle_val <- reactiveVal(NULL)
  tree_has_live_eval <- reactiveVal(FALSE)

  observeEvent(input$main_nav, {
    if (identical(input$main_nav, "Decision Tree Lab") && is.null(tree_bundle_val()) && nrow(tree_source_base) > 0) {
      try({
        tree_bundle_val(build_tree_bundle(
          source_data = tree_source_base,
          target = input$tree_target %||% "clv_segment",
          predictors = input$tree_predictors %||% default_tree_predictors,
          train_frac = (input$tree_train_frac %||% 80) / 100,
          seed = input$tree_seed %||% 6082,
          cp = input$tree_cp %||% 0.01,
          minsplit = input$tree_minsplit %||% 20,
          maxdepth = input$tree_maxdepth %||% 5
        ))
        tree_has_live_eval(TRUE)
      }, silent = TRUE)
    }
  })

  observeEvent(input$tree_rebuild, {
    tree_bundle_val(build_tree_bundle(
      source_data = tree_source_base,
      target = input$tree_target,
      predictors = input$tree_predictors,
      train_frac = input$tree_train_frac / 100,
      seed = input$tree_seed,
      cp = input$tree_cp,
      minsplit = input$tree_minsplit,
      maxdepth = input$tree_maxdepth
    ))
    tree_has_live_eval(TRUE)
  })

  current_tree_bundle <- reactive({
    bundle <- tree_bundle_val()
    if (!is.null(bundle)) return(bundle)
    if (!is.null(tree_model_saved)) {
      vis_obj <- tree_to_vis(tree_model_saved)
      rules_tbl <- extract_rules(tree_model_saved)
      target_saved <- tryCatch(all.vars(formula(tree_model_saved))[1], error = function(e) "saved_model")
      predictors_saved <- tryCatch(all.vars(formula(tree_model_saved))[-1], error = function(e) character())
      return(list(
        target = target_saved,
        predictors = predictors_saved,
        fit = tree_model_saved,
        imp_df = imp_df_saved,
        rules_tbl = rules_tbl,
        vis_obj = vis_obj,
        metrics = NULL,
        train = NULL,
        test = NULL,
        built_from = "saved"
      ))
    }
    NULL
  })

  output$tree_loading_note <- renderUI({
    bundle <- current_tree_bundle()
    if (is.null(bundle)) section_note("Open the Decision Tree tab and click Rebuild Model if the live tree has not loaded yet.")
  })

  output$tree_eval_note <- renderUI({
    if (!tree_has_live_eval()) section_note("Model Evaluation reflects the latest rebuilt model. In deploy mode, live metrics appear after the tree is built.")
  })

  output$tree_model_info <- renderUI({
    bundle <- current_tree_bundle()
    req(bundle)
    insight_card(
      "Current Model",
      paste0(
        "Target: ", bundle$target,
        ". Predictors used: ", paste(bundle$predictors, collapse = ", "),
        if (!is.null(bundle$train)) paste0(". Train rows: ", nrow(bundle$train), ". Test rows: ", nrow(bundle$test)) else ". Using saved startup model.",
        if (!is.null(bundle$fit)) paste0(". Model source: ", bundle$built_from, ".") else ""
      )
    )
  })

  output$tree_vis_plot <- renderVisNetwork({
    bundle <- current_tree_bundle()
    req(bundle)
    visNetwork(bundle$vis_obj$nodes, bundle$vis_obj$edges, width = "100%", height = "600px") %>%
      visNodes(shape = "ellipse") %>%
      visEdges(arrows = "to") %>%
      visInteraction(navigationButtons = TRUE, zoomView = TRUE) %>%
      visPhysics(stabilization = TRUE)
  })

  output$tree_kpi_accuracy <- renderUI({
    bundle <- current_tree_bundle(); req(bundle)
    if (is.null(bundle$metrics)) return(kpi_card("Accuracy", "--", "Rebuild model for live metrics", "#eef6ff"))
    kpi_card("Accuracy", percent(bundle$metrics$accuracy, accuracy = 0.1), "Hold-out test", "#eef6ff")
  })
  output$tree_kpi_precision <- renderUI({
    bundle <- current_tree_bundle(); req(bundle)
    if (is.null(bundle$metrics)) return(kpi_card("Macro Precision", "--", "Rebuild model for live metrics", "#f2fff3"))
    kpi_card("Macro Precision", percent(bundle$metrics$macro_precision, accuracy = 0.1), "Across classes", "#f2fff3")
  })
  output$tree_kpi_recall <- renderUI({
    bundle <- current_tree_bundle(); req(bundle)
    if (is.null(bundle$metrics)) return(kpi_card("Macro Recall", "--", "Rebuild model for live metrics", "#fff7e8"))
    kpi_card("Macro Recall", percent(bundle$metrics$macro_recall, accuracy = 0.1), "Across classes", "#fff7e8")
  })
  output$tree_kpi_f1 <- renderUI({
    bundle <- current_tree_bundle(); req(bundle)
    if (is.null(bundle$metrics)) return(kpi_card("Macro F1", "--", "Rebuild model for live metrics", "#f7f0ff"))
    kpi_card("Macro F1", percent(bundle$metrics$macro_f1, accuracy = 0.1), "Across classes", "#f7f0ff")
  })

  output$tree_cm_plot <- renderPlotly({
    bundle <- current_tree_bundle(); req(bundle)
    validate(need(!is.null(bundle$metrics), "Rebuild the model to view the confusion matrix."))
    cm_df <- as.data.frame(bundle$metrics$confusion)
    names(cm_df) <- c("Actual", "Predicted", "Freq")
    p <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = Freq, text = paste0("Actual: ", Actual, "<br>Predicted: ", Predicted, "<br>N: ", Freq))) +
      geom_tile(color = "white") + geom_text(aes(label = Freq), size = 5) +
      scale_fill_gradient(low = "#deebf7", high = "#2171b5") +
      labs(title = "Confusion Matrix", x = "Predicted", y = "Actual", fill = "Count") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })

  output$tree_metric_table <- renderDT({
    bundle <- current_tree_bundle(); req(bundle)
    validate(need(!is.null(bundle$metrics), "Rebuild the model to view class-level metrics."))
    datatable(bundle$metrics$metric_tbl, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE)
  })

  output$tree_importance_plot <- renderPlotly({
    bundle <- current_tree_bundle(); req(bundle)
    req(nrow(bundle$imp_df) > 0)
    p <- ggplot(bundle$imp_df, aes(x = reorder(Variable, Importance), y = Importance, text = paste0(Variable, ": ", round(Importance, 2)))) +
      geom_col(fill = "#3182bd") + coord_flip() + labs(title = "Variable Importance", x = NULL, y = "Importance") + theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })
  output$tree_importance_table <- renderDT({ datatable(current_tree_bundle()$imp_df, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })
  output$tree_rule_table <- renderDT({ datatable(current_tree_bundle()$rules_tbl, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })

  sim_result <- reactive({
    bundle <- current_tree_bundle(); req(bundle)
    input_list <- list(
      age = input$sim_age,
      income_bracket = input$sim_income,
      gender = input$sim_gender,
      customer_segment = input$sim_segment,
      app_logins_frequency = input$sim_logins,
      tx_total_count = input$sim_tx_count,
      tx_avg_amount = input$sim_tx_avg,
      active_products = input$sim_products,
      dominant_tx_type = input$sim_dom_tx,
      churn_probability = input$sim_churn_prob,
      feature_usage_diversity = input$sim_feature_div,
      household_size = input$sim_household,
      satisfaction_score = input$sim_satisfaction,
      nps_score = input$sim_nps
    )
    predict_one_customer(bundle$fit, tree_source_base, input_list)
  })

  output$sim_pred_class <- renderUI({ s <- sim_result(); kpi_card("Predicted Class", as.character(s$pred_class), "What-if simulation", "#eef6ff") })
  output$sim_top_prob <- renderUI({
    s <- sim_result();
    prob_tbl <- tibble(class = colnames(s$pred_prob), prob = as.numeric(s$pred_prob[1, ]))
    top_row <- prob_tbl %>% arrange(desc(prob)) %>% slice(1)
    kpi_card("Top Probability", percent(top_row$prob, accuracy = 0.1), top_row$class, "#f2fff3")
  })
  output$sim_rule_note <- renderUI({ insight_card("Simulation Note", "This prediction uses the currently active decision tree model, so it changes when you modify the target, predictors, or hyperparameters.") })
  output$sim_prob_table <- renderDT({
    s <- sim_result();
    prob_tbl <- tibble(class = colnames(s$pred_prob), probability = as.numeric(s$pred_prob[1, ])) %>% arrange(desc(probability))
    datatable(prob_tbl, rownames = FALSE, options = list(dom = "t", scrollX = TRUE), server = TRUE)
  })

  # -------------------------
  # Strategy Summary
  # -------------------------
  output$strat_cluster_table <- renderDT({ datatable(cluster_summary_b, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), server = TRUE) })
  output$strat_tree_table <- renderDT({
    bundle <- current_tree_bundle(); req(bundle)
    tbl <- bundle$imp_df %>% slice_head(n = 8)
    datatable(tbl, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE), server = TRUE)
  })
}

shinyApp(ui = ui, server = server)
