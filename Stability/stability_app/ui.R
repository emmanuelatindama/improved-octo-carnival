# -----------------------------------------------------------------------------
# Stability App - UI
#   1. Upload CSV or Excel
#   2. Auto-detect time column (first col containing "time", case-insensitive)
#      and batch column (first col containing "batch", case-insensitive)
#   3. Select response variable from remaining columns (numeric)
#   4. Select optional non-poolability factors
#   5. Select optional poolability factors
#   6. Show a head of the data with centered headers and values
# -----------------------------------------------------------------------------

fluidPage(
  tags$head(tags$style(HTML(
"    .stab-split { display:flex; align-items:flex-start; width:100%; }
    .stab-pane { overflow:auto; }
    .stab-sidebar-pane { flex:0 0 33%; min-width:0; box-sizing:border-box;
      background:#f5f5f5; padding:15px; border:1px solid #e3e3e3; border-radius:4px; }
    .stab-main-pane { flex:1 1 0; min-width:0; box-sizing:border-box; padding-left:12px; }
    .stab-rpt-left { flex:0 0 42%; min-width:0; box-sizing:border-box; padding-right:10px; }
    .stab-rpt-right { flex:1 1 0; min-width:0; box-sizing:border-box; padding-left:10px; }
    .stab-gutter { flex:0 0 8px; cursor:col-resize; background:#dcdcdc; margin:0 3px;
      border-radius:3px; align-self:stretch; min-height:120px; }
    .stab-gutter:hover { background:#BE2BBB; }
    .stab-collapsed .stab-sidebar-pane, .stab-collapsed .stab-gutter { display:none; }
    .stab-toolbar { margin:6px 0 10px 0; }
    .stab-toolbar .stab-hint { color:#888; font-size:12px; margin-left:10px; }
    .dt-nowrap { white-space:nowrap !important; }
    .stab-note-col { min-width:320px !important; white-space:normal !important; }
"))),
  titlePanel("Stability App"),
  div(
    class = "stab-toolbar",
    tags$button(
      id = "toggleSidebarBtn", type = "button",
      class = "btn btn-default btn-sm", HTML("&#9776; Hide / show inputs")
    ),
    tags$span(
      class = "stab-hint",
      "Drag the divider to resize panels; click the button to collapse the inputs."
    )
  ),
  div(
    class = "stab-split", id = "stab-split",
    div(
      class = "stab-pane stab-sidebar-pane", id = "stab-sidebar",
      fileInput(
        "file", "Upload CSV or Excel file",
        accept = c(".csv", ".xls", ".xlsx")
      ),
      hr(),
      strong("Detected columns"),
      verbatimTextOutput("detected"),
      hr(),
      uiOutput("response_ui"),
      uiOutput("nonpoolable_ui"),
      uiOutput("poolable_ui"),
      hr(),
      actionButton("run_poolability", "Run Poolability Assessment"),
      helpText("Select response, batch, time and at least one poolability factor, then run."),
      hr(),
      radioButtons(
        "batch_unit_mode", "Batch unit for stability models:",
        choices = c(
          "Batch only" = "batch_only",
          "Batch nested in poolability factors (batch x pf1 x ... x pfn)" = "nested"
        ),
        selected = "batch_only"
      ),
      helpText(
        "\"Batch only\" treats the batch column alone as the trend unit. ",
        "\"Nested\" crosses each batch with the pooled poolability factors ",
        "(matches JMP Batch[factors])."
      ),
      numericInput(
        "shelf_life", "Shelf life for spec projection (optional):",
        value = NA, min = 0, step = 1
      ),
      helpText("Leave blank to use (max observed time + 12)."),
      hr(),
      strong("Specification limits per response"),
      helpText(
        "Each selected response gets its own spec side and limits (attributes ",
        "rarely share them). If provided, the limits appear as dotted lines on ",
        "that response's plots."
      ),
      uiOutput("spec_inputs_ui"),
      actionButton("run_stability", "Run Stability Analysis"),
      helpText("Stability needs only response, batch and time. Poolability is optional; if run, its results split non-poolable factors.")
    ),
    div(class = "stab-gutter", id = "stab-gutter", title = "Drag to resize"),
    div(
      class = "stab-pane stab-main-pane", id = "stab-main",
      uiOutput("poolability_status"),
      tabsetPanel(
        id = "main_tabs",
        type = "tabs",
        tabPanel(
          "Data Preview",
          br(),
          uiOutput("batch_column_note"),
          uiOutput("response_warning"),
          uiOutput("small_batches_note"),
          uiOutput("small_groups_note"),
          uiOutput("batch_summary_ui"),
          hr(),
          h5("First rows of the data"),
          DT::dataTableOutput("head_table")
        ),
        tabPanel(
          "Poolability",
          br(),
          tags$div(
            style = "background:#f0f4f8; border-left:4px solid #2c6fad; padding:10px 16px; margin-bottom:12px; border-radius:3px;",
            tags$h5("Model selection steps", style = "margin-top:0; color:#2c6fad;"),
            tags$ol(
              style = "margin-bottom:6px;",
              tags$li(
                tags$b("Full mixed model (random intercept + random slope): "),
                "Fitted first using lmerTest (REML, Kenward-Roger df). If non-singular, this model is used for all inference."
              ),
              tags$li(
                tags$b("Simplify random structure if singular: "),
                "Each random component (intercept, slope) is checked independently. ",
                "If one is degenerate, its AIC cost is compared against replacing it with an equivalent fixed effect. ",
                "The option with lower AIC is retained; the reason is reported in the ", tags$b("model_status"), " column."
              ),
              tags$li(
                tags$b("Fixed-effects fallback (lm): "),
                "If all random effects fail, three candidate models are compared by AIC — ",
                "batch as intercept + slope fixed; intercept only fixed; no batch terms. The best is selected."
              ),
              tags$li(
                tags$b("Reduce fixed-effect interactions: "),
                "Higher-order factor interactions (Time×F1×F2, F1×F2) are removed one at a time if AIC does not worsen. ",
                "Time, all factor main effects, and all Time×Factor two-ways are always kept — these are the poolability terms of interest."
              ),
              tags$li(
                tags$b("Poolability decision: "),
                "Based on the p-value of the Time×Factor interaction in the final model (α = 0.05). ",
                "p > 0.05 → poolable (levels combined); p ≤ 0.05 → not poolable (levels modelled separately)."
              )
            ),
            tags$small(
              style = "color:#555;",
              "The ", tags$b("model_status"), " column in the decision summary below explains every choice made for each group."
            )
          ),
          helpText(
            "One row per non-poolable group with Time-interaction p-values and ",
            "the poolability decision. With several responses selected, one ",
            "decision summary and ANOVA table is shown per response, in the ",
            "order the responses were selected."
          ),
          uiOutput("poolability_downloads_all"),
          uiOutput("poolability_sections_ui"),
          br(),
          tags$small(
            style = "color: #777;",
            tags$em(
              "Note: Fit with lmerTest (REML, Type III, Kenward-Roger DF, effect coding) to mirror JMP Fit Model. ",
              "Reported values may differ slightly from JMP because variance components are constrained to be non-negative here, ",
              "whereas JMP's NoBounds option allows negative estimates. Poolability decisions remain equivalent."
            )
          )
        ),
        tabPanel(
          "Stability",
          br(),
          uiOutput("stability_status"),
          helpText(
            "One row per analysis group. Groups are the non-poolable factor combinations, ",
            "further split by any poolability factor found non-poolable in that group. ",
            "Only combinations with at least 3 batch units are analysed (counted after ",
            "batches with fewer than 3 distinct timepoints are dropped); the rest are listed with ",
            "a note and no statistics. ",
            "Alpha is batch-count-based; for separate-slope models the worst batch is chosen ",
            "by order statistic using the 95% slope confidence limit and the spec side."
          ),
          helpText(
            tags$strong("Model codes: "),
            tags$strong("CSCI"), " = common slope, common intercept; ",
            tags$strong("CSSI"), " = common slope, separate intercept; ",
            tags$strong("SSSI"), " = separate slope, separate intercept (worst batch reported). ",
            tags$strong("crossing_time"), " = earliest time the model's confidence band reaches ",
            "the spec limit, reported however far beyond the shelf life it falls ",
            "(blank only when no spec limit is given for the relevant side). ",
            tags$strong("df"), " = residual degrees of freedom behind the reported slope statistics. ",
            tags$strong("value_shelf / _lower / _upper"), " = projected attribute value at the ",
            "shelf life = intercept + shelf life x slope (and x lower/upper 95% CI slope)."
          ),
          helpText(
            tags$strong("Per-batch detail (SSSI): "),
            "shown only for groups whose slopes are not poolable. Each batch's ",
            "own individual regression, sorted by slope (descending), then ",
            "p-value (ascending), then crossing time (descending). ",
            tags$strong("Trend plots: "),
            "fitted line with the ICH Q1E 95% confidence band of the mean ",
            "(two-sided for two-sided specs; one-sided on the spec-facing side ",
            "otherwise); points are drawn as hollow markers coloured by batch ",
            "unit. A thin ",
            tags$strong("solid"), " line joins each batch unit's observed ",
            "points in time order so a single batch can be traced (replicate ",
            "measurements at one timepoint are averaged for that line only — ",
            "every point is still plotted); the heavier ",
            tags$strong("fitted"), " line is straight. Plot axes are shared ",
            "across the groups of one response, not across responses."
          ),
          checkboxInput(
            "show_irl",
            "Show internal release limits (IRL) as short green markers near T0",
            value = FALSE
          ),
          checkboxInput(
            "label_limits",
            "Label limit lines with their values (USL/LSL and IRLs)",
            value = TRUE
          ),
          uiOutput("stability_downloads_all"),
          uiOutput("stability_sections_ui"),
          tags$small(
            style = "color: #777;",
            tags$em(
              "Proposed limits: LSL = min(value at T0) + min(0, slope lower CI) x shelf life - z_alpha x RMSE; ",
              "USL = max(value at T0) + max(0, slope upper CI) x shelf life + z_alpha x RMSE. ",
              "z_alpha = 1.96 (two-sided) or 1.645 (one-sided). ",
              "Degradation = worst-case slope CI x shelf life."
            )
          ),
          hr(),
          uiOutput("gxp_footer")
        ),
        tabPanel(
          "Stability Analysis Problems",
          br(),
          helpText(
            "Diagnostics only. This tab flags analysis groups whose reported ",
            "crossing time is governed by a batch with too little residual ",
            "degrees of freedom to support it, and shows the same group with ",
            "those thin batches excluded. The Stability tab, its downloads and ",
            "the Word memo are unchanged and still report the unfiltered ",
            "values."
          ),
          uiOutput("problems_ui")
        ),
        tabPanel(
          "Generate Report",
          br(),
          helpText(
            "Compose a BMS-style stability memo. Run a Stability Analysis first; ",
            "the fields below are editable and the preview mirrors the downloaded ",
            "Word file. (Server wiring is added in later steps.)"
          ),
          div(
            class = "stab-split", id = "rpt-split",
            div(
              class = "stab-pane stab-rpt-left", id = "rpt-left",
              h5("Memorandum"),
              textInput("rpt_date", "Date", placeholder = "e.g., February 10, 2026"),
              textInput("rpt_to", "To", placeholder = "Requestor"),
              textInput("rpt_performed_by", "Performed by"),
              textInput("rpt_verified_by", "Verified by"),
              textInput("rpt_cc", "CC", value = "Nagle, Padraic"),
              textInput("rpt_subject", "Subject",
                        placeholder = "GPS MST Statistics Memo [Year] [Product] [Number] [Purpose]"),

              h5("Product information"),
              textInput("rpt_generic_name", "Generic name"),
              textInput("rpt_trade_name", "Trade name"),
              selectInput("rpt_ds_dp", "Drug Substance / Drug Product",
                          choices = c("Drug Product", "Drug Substance")),
              textInput("rpt_market", "Applicable market"),
              textInput("rpt_storage_condition", "Applicable storage condition",
                        placeholder = "auto-filled from data if left blank"),
              textInput("rpt_package_strength", "Applicable package / strength",
                        placeholder = "auto-filled from data if left blank"),

              h5("Requestor & source data"),
              textInput("rpt_request_site", "Request site"),
              textInput("rpt_requesting_team", "Requesting team"),
              textInput("rpt_submission", "Submission / filing",
                        placeholder = "e.g., regulatory submission"),
              textInput("rpt_data_type", "Type(s) of data", value = "Stability data"),
              textInput("rpt_data_age", "Age of stability data",
                        placeholder = "auto-filled from data if left blank"),
              textInput("rpt_release_lots", "# Release lots", value = "N/A"),

              h5("Attributes in this memo"),
              helpText(
                "One memo covers every attribute analysed; the Results ",
                "section repeats per attribute and tables are numbered ",
                "sequentially. Untick an attribute to leave it out."
              ),
              uiOutput("rpt_scope_ui"),

              h5("Narrative"),
              textInput("rpt_purpose", "Purpose of request"),
              textAreaInput("rpt_summary", "Executive summary", rows = 3),
              textAreaInput("rpt_background", "Background", rows = 3),
              textAreaInput("rpt_data_handling", "Data handling intro", rows = 2),
              textAreaInput("rpt_methodology", "Methodology", rows = 5),
              textAreaInput("rpt_conclusion", "Conclusion", rows = 3),

              h5("Per-attribute Results text"),
              helpText(
                "Leave blank to use the text generated for that attribute ",
                "(with its own table numbers)."
              ),
              uiOutput("rpt_attr_narrative_ui"),

              h5("References / sources"),
              textInput("rpt_data_path", "Data path"),
              textInput("rpt_analysis_path", "Analysis path"),
              textInput("rpt_spec_source", "Spec limits source"),

              h5("Optional data-lock form"),
              fileInput(
                "rpt_form", "Upload data-lock form (PDF/DOCX/XLSX)",
                accept = c(".pdf", ".docx", ".xlsx", ".xls", ".csv", ".txt")
              ),
              helpText(
                "Optional. If uploaded, product and requestor fields are ",
                "extracted to seed the form above. Fields not found in the form ",
                "(or with no form) keep their placeholders."
              ),

              hr(),
              downloadButton("rpt_download", "Download Word memo (.docx)",
                             class = "btn-primary")
            ),
            div(class = "stab-gutter", id = "rpt-gutter", title = "Drag to resize"),
            div(
              class = "stab-pane stab-rpt-right", id = "rpt-right",
              h5("Live preview"),
              helpText(
                "The memo preview appears here once the analysis has run and ",
                "the server wiring is added."
              ),
              uiOutput("rpt_preview")
            )
          )
        )
      )
    )
  ),
  tags$script(HTML(
"(function() {
  function wireSplit(split) {
    var gutter = split.querySelector(':scope > .stab-gutter');
    if (!gutter) return;
    var pane = gutter.previousElementSibling;
    if (!pane) return;
    var dragging = false;
    gutter.addEventListener('mousedown', function(e) {
      dragging = true; document.body.style.userSelect = 'none'; e.preventDefault();
    });
    document.addEventListener('mousemove', function(e) {
      if (!dragging) return;
      var rect = split.getBoundingClientRect();
      var w = e.clientX - pane.getBoundingClientRect().left;
      var min = 150, max = rect.width - 200;
      if (w < min) w = min;
      if (w > max) w = max;
      pane.style.flex = '0 0 ' + w + 'px';
    });
    document.addEventListener('mouseup', function() {
      if (dragging) {
        dragging = false; document.body.style.userSelect = '';
        window.dispatchEvent(new Event('resize'));
      }
    });
    gutter.addEventListener('dblclick', function() {
      pane.style.flex = '';
      window.dispatchEvent(new Event('resize'));
    });
  }
  function init() {
    var splits = document.querySelectorAll('.stab-split');
    if (!splits.length) { setTimeout(init, 200); return; }
    splits.forEach(wireSplit);
    var btn = document.getElementById('toggleSidebarBtn');
    var mainSplit = document.getElementById('stab-split');
    if (btn && mainSplit) btn.addEventListener('click', function() {
      mainSplit.classList.toggle('stab-collapsed');
      setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 60);
    });
  }
  if (document.readyState !== 'loading') init();
  else document.addEventListener('DOMContentLoaded', init);
})();"
  ))
)
