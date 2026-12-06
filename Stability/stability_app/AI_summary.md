Read memory [](file:///c%3A/Users/atindame/AppData/Roaming/Code/User/workspaceStorage/359591631295523452849dc10315f380/GitHub.copilot-chat/memory-tool/memories/Zjc1MjRjNjgtNTA1ZS00MmVmLTgwMDItMWFmNWE5YzU1OWVl/plan.md)

---

# **FULL COMPREHENSIVE PLAN: Stability Analysis Interactive Shiny App with AI Assistant**

## **Executive Summary**

Build an interactive Shiny dashboard that guides pharmaceutical stability analysts through a 7-step workflow: data import/cleaning → factor poolability testing → model selection by batch count → results reporting. The system features:
- **Two-level significance testing**: Phase 2 uses fixed α=0.05; Phase 3 uses batch-count-based α
- **Order-statistic worst-batch selection** for non-poolable slopes
- **Embedded AI assistant** (cloud LLM) with natural language commands per panel
- **Code preservation**: All code modifications temporary; automatic restoration after analysis
- **Minimal flexibility**: Auto-detect missing factors, warn user, exclude temporarily, restore original

---

## **Phase 1: Core Data Module** (Steps 1–2)

### Goal
Robust data reading & cleaning with support for wide/narrow formats from CSV, Excel, JMP.

### Step 1.1: Data Import Functions
Create modular import functions:

**Narrow Format (Long):**
- Expected columns: `condition`, `packaging`, `strength`, `batch`, `time`, `parameter`, `value`
- CSV reader using `read.csv()`
- Excel reader using `readxl::read_excel()` with sheet selector

**Wide Format (Pivoted):**
- Expected structure: One row per batch, columns for time points (e.g., Time_0, Time_3, Time_6…)
- CSV reader to read, then `pivot_longer()` to reshape
- Auto-detect format heuristic: 
  - If column names contain time values → wide format
  - If rows have `batch`, `time`, `parameter`, `value` → narrow format

**JMP Files:**
- Use `haven::read_sas()` or intermediary CSV conversion
- Inspect Combined_table_new_CM_BM_transpose_LPA.jmp structure first

### Step 1.2: Data Cleaning (`clean_stability_data()`)
Input: Raw data (any format)
Output: Standardized tibble

**Operations:**
1. Standardize column names to lowercase, trim whitespace
2. Replace 0 → NA (optional checkbox in app; default: ON for assays/water content)
3. Convert types:
   - `batch` → factor
   - `time` → numeric
   - `response` (user-specified column) → numeric
   - All other factors (condition, packaging, strength, etc.) → factor
4. Validate required columns exist: batch, time, response, at least one factor
5. Remove rows with NA in: batch, time, response, any selected factor
6. Remove exact duplicates (`distinct()`)
7. Sort: by all factor columns, then time, then parameter (if multi-response)

**Batch Renaming:**
8. Create default batch-rename mapping:
   - New batch ID = `paste(batch, strength, packaging, dosage, sep="_")`
   - If any column is missing, exclude from paste
   - Show user editable table in app; allow custom naming
   - Apply renaming to dataset

### Step 1.3: Summary Tables
Output three CSVs:

1. **Batch × Timepoint Coverage**
   - Columns: all factors, batch, timepoints (collapsed list)
   - Use: Check study coverage

2. **Factor × Batch Membership**
   - Columns: all factors (except batch), batch list (collapsed)
   - Use: Check which batches belong to which factor combinations

3. **Data Completeness Report**
   - Rows per factor, missing data %, flagged anomalies

---

## **Phase 2: Poolability Testing Module** (Step 3)

### Goal
Test if each factor (condition, packaging, strength) can be pooled across all batches using a **fixed α = 0.05**.

### Key Architecture: FIXED ALPHA = 0.05 for Phase 2

**Poolability Test** (`test_poolability_factor()`)

For each factor F in the analysis group (defined by other factors):

1. **Fit additive model**: `response ~ F + time`
2. **Fit interaction model**: `response ~ F * time`
3. **F-test**: `anova(additive, interaction)` → extract p-value
4. **Decision**: 
   - If p > **0.05** → F is **poolable** (slopes do NOT differ significantly across F levels)
   - If p ≤ **0.05** → F is **NOT poolable** (slopes DO differ; analyze separately by F)

**Output**: Poolability results table
- Columns: condition, packaging, parameter, factor_name, n_batches, n_strengths, n_timepoints, interaction_p_value, poolable (TRUE/FALSE), note

**User Control in App (Tab 2):**
- **Factor checkboxes**: Include/exclude specific factors from poolability test
- **Model type radio**: 
  - "Linear Mixed Model (lme4::lmer)" — default
  - "Fixed Effects (lm)" — alternative
- ⚠️ **Display note**: "All factor poolability tests use α = 0.05 (fixed)"
- **Warning banner**: If any factor is missing from data, show: "Factor X not found; using available factors: [list]. Original code will be restored after analysis."

### Step 3.1: Auto-Restore Mechanism

**Code State Manager** (`code_state_manager.R`):

1. **Startup**: Store original factor list in a module-level variable
   ```r
   ORIGINAL_FACTORS <- c("condition", "packaging", "strength", "batch")
   ```

2. **On data upload**: Detect missing factors
   ```r
   uploaded_columns <- names(cleaned_data)
   missing_factors <- setdiff(ORIGINAL_FACTORS, uploaded_columns)
   if (length(missing_factors) > 0) {
     show_warning("Factors not in data: "; paste(missing_factors, collapse=", "))
   }
   ```

3. **Before poolability test**: Remove missing factors from analysis
   ```r
   active_factors <- intersect(ORIGINAL_FACTORS, uploaded_columns)
   # Run test with active_factors only
   ```

4. **After analysis**: Restore original list
   ```r
   # Reset ORIGINAL_FACTORS for next analysis
   ```

---

## **Phase 3: Stability Analysis Model Selection** (Steps 4–5)

### Goal
For each **non-poolable factor** (or factor combination), fit the appropriate linear model using **batch-count-based significance levels**.

### Key Architecture: BATCH-COUNT-BASED ALPHA for Phase 3

#### Step 3.1: Get Batch-Count Alpha

Function `get_poolability_alpha_phase3(n_batches)`:

```r
if (n_batches < 5) return(0.25)
if (n_batches < 10) return(0.20)
if (n_batches < 20) return(0.13)
return(0.066)
```

#### Step 3.2: Model Selection Decision Tree

For each non-poolable factor analysis group:

1. **Count batches** → lookup α from function above
2. **Fit additive model**: `response ~ batch + time`
3. **Fit interaction model**: `response ~ batch + time + batch:time`
4. **F-test interaction**: `anova(additive, interaction)` → p-value

**Branch A: Are slopes poolable?** (p_interaction > α_phase3)
- **YES** → Test intercepts (Branch B below)
- **NO** → Slopes NOT poolable; fit interaction model, select worst batch (Step 3.3)

**Branch B: Are intercepts poolable?** (p_batch_main > α_phase3)
- Fit common slope model: `response ~ time`
- Compare to additive model: `anova(common_slope, additive)` → p_batch
- **YES** (p_batch > α) → Select **common slope, common intercept** model
- **NO** (p_batch ≤ α) → Select **common slope, separate intercept** model

**Output:** Selected model (one of three):
- `value ~ time` (common slope, common intercept)
- `value ~ batch + time` (common slope, separate intercept)
- `value ~ batch + time + batch:time` (separate slope, separate intercept)

#### Step 3.3: Order-Statistic Worst-Batch Selection

**Only if slopes are NOT poolable** (using interaction model):

Function `get_order_statistic(n_batches)`:

```r
if (n_batches < 8) return(1)     # 1st worst
if (n_batches < 13) return(2)    # 2nd worst
if (n_batches < 23) return(3)    # 3rd worst
return(4)                         # 4th worst
```

**Selection Process:**

1. Extract batch slopes + 95% CI for each batch from interaction model
2. Sort batches by **confidence limit** (not raw slope):
   - If two-sided spec: sort by `max(abs(slope_lower_cl), abs(slope_upper_cl))`
   - If upper-only spec: sort by `slope_upper_cl` (most positive is worst)
   - If lower-only spec: sort by `slope_lower_cl` (most negative is worst)
3. Select **kth worst** (where k = order statistic from function above)
4. Return slope, SE, p-value, and CI for worst batch only

**Output:** Single worst-batch row for downstream use

---

## **Phase 4: Output & Results Module** (Step 6)

### Goal
Extract model coefficients, confidence intervals, and predictions.

### Step 4.1: Extract Model Results

Function `extract_model_results()`:

For selected model, return:
- **Slope** (β₁ coefficient for time)
- **Slope SE** (standard error)
- **Slope p-value** (t-test: H₀: β₁ = 0)
- **RMSE** (residual std. error)
- **R²** (coefficient of determination)
- **Intercept** (time-zero value)
- **95% Confidence Interval for slope**:
  - Two-sided: `[slope ± t₀.₉₇₅ × SE]`
  - One-sided (upper spec): `[slope ± t₀.₉₅ × SE]`
  - One-sided (lower spec): `[slope ± t₀.₉₅ × SE]`

### Step 4.2: Output Tables (CSV exports)

1. **Results Summary** — One row per analysis group
   - Columns: condition, packaging, strength (if applicable), parameter, batch_count, alpha_used, final_model, slope, slope_se, slope_p_value, slope_lower_ci, slope_upper_ci, rmse, intercept, r_squared

2. **Worst-Batch Projections** — Time to spec limit
   - Columns: [above] + time_to_upper_spec, time_to_lower_spec, crossing_note

3. **Batch Assignments** — If separate intercepts
   - Columns: batch, intercept_estimate

### Step 4.3: Plots

Generated for each condition/packaging/parameter group:

1. **Response vs Time** (scatter)
   - Points colored by batch
   - One trend line per batch (if separate slopes)
   - Shaded confidence band around trend

2. **Overlaid Spec Limits**
   - Upper spec (red dashed line)
   - Lower spec (red dashed line)

---

## **Phase 5: LLM/AI Assistant Module** (NEW)

### Goal
Enable users to interact with the analysis via natural language commands in inline text input fields per analysis panel.

### Step 5.1: LLM Client Initialization

**Module** `ai_assistant.R`:

```r
initialize_llm <- function() {
  # Try cloud LLM first (OpenAI, Anthropic)
  if (env_var_exists("OPENAI_API_KEY")) {
    return(openai_client())
  } else if (env_var_exists("ANTHROPIC_API_KEY")) {
    return(anthropic_client())
  } else {
    # Fallback: no AI
    warning("No LLM API key found; AI features disabled")
    return(NULL)
  }
}
```

### Step 5.2: Intent Mapper

**Function** `map_user_intent(user_text, context)`:

Input: user_text (natural language), context (current data state, poolability results, models)

Output: structured intent
```r
list(
  action = "run_poolability|fit_models|exclude_factor|explain_result|query_results",
  parameters = list(factor_to_exclude = "Condition", model_override = "common_slope"),
  explanation = "Human-readable explanation"
)
```

**LLM Prompt Template:**
```
Context:
- Data: 12 batches, 3 conditions, 2 strengths, 7 timepoints
- Poolability results: Condition poolable (p=0.12), Strength not poolable (p=0.03)
- Current model for Strength A: separate slope/intercept

User request: "{user_text}"

Respond with JSON:
{
  "action": "...",
  "parameters": {...},
  "explanation": "..."
}
```

### Step 5.3: Action Executor

**Function** `execute_ai_action(intent, data, models)`:

**Actions:**

| Action | Modifies Code? | Example Intent |
|--------|---|---|
| `run_poolability` | Temp excludes missing factors | "Run poolability test" |
| `fit_models` | Temp excludes missing factors | "Fit the models" |
| `exclude_factor` | Temp excludes factor for this run | "Exclude Condition A" |
| `explain_result` | NO | "Why is Batch_B the worst?" |
| `query_results` | NO | "What's the shelf-life at 24 months?" |
| `auto_suggest` | NO | "What should I do next?" |

**Key Constraint:** AI never writes new code. AI only:
1. Interprets user intent
2. Tells code_state_manager to temporarily exclude factors/parameters
3. Runs existing functions with modified inputs
4. Returns results
5. Restores original code state

### Step 5.4: Inline NLP Input Fields (Shiny UI)

**Per Tab:**

- **Tab 2 (Poolability)**: 
  - Text input: "Ask me anything about poolability tests..."
  - Button: "Run poolability with current settings"
  - AI can suggest: "You have 12 batches; standard α=0.05 will be used"

- **Tab 3 (Model Selection)**:
  - Text input: "What model should I use for this factor?"
  - Button: "Fit recommended models"
  - AI can suggest: "3 batches detected; α=0.25 will be used for slope/intercept testing"

- **Tab 4 (Results)**:
  - Text input: "Show me the shelf-life projection" or "Explain this worst batch"
  - Button: "Query results"
  - AI generates summary/explanation

---

## **Phase 6: Shiny App Integration** (Step 7)

### Goal
Complete interactive dashboard with 4 analysis tabs + AI assistance.

### Tab 1: Data Upload & Cleaning

**UI Elements:**
- File upload (CSV/Excel/JMP)
- Sheet selector (if Excel)
- Column mapping selectors:
  - Batch column?
  - Time column?
  - Response column?
  - Factor columns? (multi-select; optional)
- Replace 0 with NA? (checkbox, default: ON)
- Preview table (first 20 rows)
- Data summary (n rows, n batches, factor levels, etc.)
- Batch rename table (editable; show default, allow user customization)
- NLP field: "Help me clean this data..."

**Server Logic:**
- On file upload → auto-detect format → populate column selectors
- On column selection → validate required columns
- On "Run cleaning" → execute `clean_stability_data()` → show preview + summary

---

### Tab 2: Poolability Testing

**UI Elements:**
- ⚠️ **Display**: "Phase 2: Factor Poolability Testing uses α = 0.05 (fixed)"
- Factor checkboxes (auto-populated from data columns)
- Model type radio: "Linear Mixed Model (lme4::lmer)" [default] or "Fixed Effects (lm)"
- Run button: "Test Poolability"
- Results table (columns: factor, n_batches, interaction_p_value, poolable, note)
- NLP field: "Run poolability test" or "Exclude Factor X from poolability"
- Button: "💡 Auto-suggest next step"

**Server Logic:**
- On factor checkbox change → validate at least 2 factors selected
- On "Test Poolability" → call `test_poolability()`
- On NLP input → parse with LLM → execute action (e.g., exclude factor, rerun)
- Display results with visual indicators (✓ poolable, ✗ not poolable)

---

### Tab 3: Model Selection

**UI Elements:**
- ⚠️ **Display**: "Phase 3: Model Selection uses batch-count-based α"
- Table showing:
  - Factor, batch count, α value, recommended model, [Override dropdown]
- Explanation for each row: "3 batches → α=0.25; slopes poolable? YES → test intercepts..."
- Run button: "Fit Models"
- Models summary table (columns: factor, batch_count, alpha, final_model, slope_est, slope_se, slope_p, slope_ci_lower, slope_ci_upper)
- NLP field: "Should I pool this factor?" or "Explain why this model was chosen"
- Button: "Show model diagnostics" (optional)

**Server Logic:**
- On data from Tab 2 → compute batch counts → lookup α → display recommendation table
- On "Fit Models" → execute `select_stability_model()` + `fit_models()`
- On NLP query → LLM explains decision logic using batch count + alpha
- Allow user override: dropdown per factor to switch model type

---

### Tab 4: Results

**UI Elements:**
- ⚠️ **Spec Limits** (user-entered in sidebar on first load)
  - Upper spec limit? (numeric input)
  - Lower spec limit? (numeric input)
  - CI type? (radio: "Two-sided 95%" or "One-sided 95%")
- Summary results table:
  - Columns: factor_combo, batch_count, model_used, slope, slope_se, slope_p, slope_ci_lower, slope_ci_upper, rmse, intercept
  - Highlight worst batch (if applicable)
- Plots (generated on-the-fly):
  - Response vs time (scatter + trend + CI bands + spec limits)
- Projections (if applicable):
  - Time to upper spec limit
  - Time to lower spec limit
- NLP field: "Show me the shelf-life at 24 months" or "Why is this batch worst?"
- Export buttons:
  - "Download Results (CSV)"
  - "Download Plots (PNG)"

**Server Logic:**
- On user entering spec limits → enable results calculations
- On data from Tab 3 → extract model results, compute shelf-life projections
- Plot generation: For each model, draw data + fitted line + CI band
- NLP queries: LLM generates text summaries of results

---

### Reactive Pipeline

```r
data_raw() 
  → cleaned_data() [Tab 1]
    → poolability_results() [Tab 2]
      → models() [Tab 3]
        → results() [Tab 4]
```

Each step invalidates downstream reactives on change.

---

## **Phase 6: Testing & Validation**

### Test Data
- sample_stability_data_artificial.csv: 3 batches, 2 conditions, 7 timepoints
- Expected: Poolability should indicate whether condition/batch slopes differ

### Test Cases

1. **Data Import**
   - ✓ Upload narrow format CSV → columns detected
   - ✓ Upload wide format CSV → pivoted correctly
   - ✓ Missing factors handled (auto-exclude, restore)

2. **Poolability Testing (α=0.05)**
   - ✓ 3 batches × 2 conditions → condition interaction p-value ≈ 0.xx
   - ✓ Results table correct (poolable/not poolable decision)

3. **Model Selection (batch-count α)**
   - ✓ 3 batches → α = 0.25
   - ✓ Slope test p-value vs α → model selection correct
   - ✓ 3 batches → order statistic = 1 (1st worst)

4. **Output Results**
   - ✓ Slope, SE, p-value, RMSE, CI exported to CSV
   - ✓ Plots generated with spec limits
   - ✓ Shelf-life projection calculated

5. **AI Assistant**
   - ✓ NLP input: "Run poolability" → triggers analysis
   - ✓ NLP input: "Exclude Condition A" → temporarily removes, analyzes, restores
   - ✓ NLP query: "What's the worst batch?" → LLM explains

---

## **Files to Create/Modify**

| File | Purpose | Status |
|------|---------|--------|
| `stability_analysis_functions.R` | Core functions: data cleaning, poolability test, model fit, results extract | Create |
| `stability_analysis_alpha.R` | Phase 2 (fixed α=0.05) and Phase 3 (batch-count α) logic | Create |
| `code_state_manager.R` | Store/restore original factors, auto-exclude missing | Create |
| `ai_assistant.R` | LLM client, intent mapper, action executor | Create |
| `nlp_interpreter.R` | Natural language parsing (fallback if no LLM) | Create |
| `stability_analysis_app.R` | Enhanced Shiny UI + server (build on stability_analysis.R) | Modify |
| `stability_analysis_config.R` | Config: default spec limits, package dependencies | Create |

---

## **Architecture Notes**

- **Separation of Concerns**: Core logic (functions) separate from UI (Shiny)
- **Modularity**: Each phase independently testable
- **Code Preservation**: Original code state always recoverable; modifications are temporary
- **Error Handling**: Graceful degradation if LLM unavailable
- **User Experience**: Minimal learning curve; natural language prompts guide workflow

---

## **Key Decisions & Scope**

### Included ✓
- Read wide & narrow CSV/Excel formats
- Auto-detect format
- Clean & rename batches
- Phase 2 poolability testing (fixed α=0.05)
- Phase 3 model selection (batch-count α)
- Order-statistic worst-batch
- Output: CSV + plots
- Shiny app with 4 tabs
- AI assistant (inline NLP fields)
- Auto-detect & restore missing factors

### Excluded (Out of Scope)
- ICH Q1E power matching (user chose batch-count α instead)
- Multi-response analysis (single response per run)
- Bayesian modeling
- Advanced statistical diagnostics beyond RMSE/R²

---

## **Dependencies**

**R Packages:**
- `dplyr`, `tidyr`, `tibble` — Data wrangling
- `ggplot2` — Plotting (optional; can use base R)
- `lme4` — Linear mixed models (optional; default to lm)
- `shiny`, `DT` — Web app
- `readxl` — Excel import
- `httr`, `jsonlite` — LLM API calls

**External:**
- OpenAI API key (optional) or Anthropic Claude API (optional)
- JMP/SAS reader (optional; use CSV intermediary if unavailable)

---

## **Verification Checklist**

- [ ] Data import: Narrow & wide CSV tested
- [ ] Data cleaning: 0→NA, batch renaming works
- [ ] Phase 2 poolability: α=0.05 applied correctly
- [ ] Phase 3 model selection: batch-count α applied correctly
- [ ] Order statistic: Correct worst-batch selected
- [ ] Output: CSV exports contain all required columns
- [ ] Plots: Spec limits, trends, CI bands render
- [ ] Shiny app: All 4 tabs functional
- [ ] AI assistant: NLP commands execute correctly
- [ ] Code restoration: Missing factors auto-restored after analysis
- [ ] Test with sample_stability_data_artificial.csv: Results sensible

---

## Design note — multi-response architecture (September 2026)

Several response variables (quality attributes) can be analysed in one run.
The design keeps the statistical engines untouched and loops at the app layer:

- `run_poolability_analysis()` and `run_stability_analysis()` stay
  single-response pure functions; they are simply called once per response.
- `poolability_state()` / `stability_state()` return a **list keyed by response
  name**, each element retaining the single-response `list(error=, warning=,
  data=)` shape, so downstream consumers only pick their response first. One
  response's failure never blocks the others.
- Specification side and limits are **per response** (`spec_config()`), since
  attributes rarely share limits; shelf life and batch-unit mode stay global.
- Display is a per-response section loop; every output id is suffixed with a
  stable id derived from the response name (`response_input_ids()`), so ids
  survive changes in selection order and never collide.
- The memo is one document: `build_multi_report_model()` reuses
  `build_report_model()` for the shared skeleton and adds an `attributes` slot
  of per-attribute Results blocks with sequential table numbers. Both renderers
  loop that slot and fall back to the single-attribute layout when it is absent.

Consequence to keep in mind: wall-clock scales linearly with the number of
responses, since the REML + Kenward-Roger fit is the dominant cost.

---

**Ready for implementation?**