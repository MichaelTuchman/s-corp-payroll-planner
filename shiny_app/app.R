library(shiny)
library(bslib)
library(bsicons)
library(scales)

source("R/calculations.R")

app_version <- trimws(readLines("VERSION", warn = FALSE)[1])

status_theme <- function(status) {
  switch(status,
    "DEFICIT" = "danger",
    "DIRE WARNING" = "danger",
    "TOO CLOSE" = "warning",
    "OK" = "info",
    "SAFE" = "success",
    "GREAT" = "success",
    "secondary"
  )
}

money <- function(x) dollar(x, accuracy = 0.01)
pct <- function(x) percent(x, accuracy = 0.01)

# First day of the month the app is opened — the most reasonable default
# planning month, used both for the initial value and the Reset button.
first_of_current_month <- function() {
  as.Date(format(Sys.Date(), "%Y-%m-01"))
}

# Every numeric input feeds the calculation chain; a blank (NA) value in any
# of them propagates to an NA index in the health-status lookup, where
# if (idx < 1) throws "missing value where TRUE/FALSE needed" and Shiny
# shows its generic red error box. Validating here shows a clear message
# instead, for whichever field the user blanked.
numeric_field_labels <- c(
  total_receipt = "Total Receipt",
  beginning_cash = "Beginning LLC Cash",
  other_opex = "Other Operating Expenses",
  payroll_fees = "Payroll Service Fees",
  min_cash_reserve = "Minimum Operating Cash Reserve",
  ytd_wages = "YTD Wages Before This Payroll",
  additional_fed_withholding = "Voluntary Additional Federal Withholding",
  fed_wh_rate = "Federal Withholding Planning Rate",
  ee_ss_rate = "Employee Social Security Rate",
  er_ss_rate = "Employer Social Security Rate",
  ss_wage_base = "Social Security Wage Base",
  ee_medicare_rate = "Employee Medicare Rate",
  er_medicare_rate = "Employer Medicare Rate",
  add_medicare_rate = "Additional Medicare Rate",
  add_medicare_threshold = "Additional Medicare Threshold",
  state_income_tax_rate = "State Income-Tax Rate",
  local_tax_rate = "Local Income / Occupational Tax Rate",
  lst = "Local Services Tax (LST)",
  ee_sui_rate = "Employee State Unemployment Rate",
  er_sui_rate = "Employer State Unemployment Rate",
  sui_wage_base = "State Unemployment Wage Base",
  ee_leave_rate = "Employee Leave / Disability Rate",
  er_leave_rate = "Employer Leave / Disability Rate",
  other_state_er_rate = "Other State Payroll-Tax Rate",
  futa_rate = "FUTA Rate",
  futa_wage_base = "FUTA Wage Base"
)

# Validated only when their retirement plan is actually selected — a field
# hidden by conditionalPanel() still exists in `input` with whatever value
# it last had, so validating it unconditionally would block computation
# over a blank the user can no longer even see.
sep_field_labels <- c(
  ytd_sep = "YTD SEP Contributions Before This Payroll",
  sep_annual_limit = "SEP Annual Contribution Limit"
)
solo401k_field_labels <- c(
  solo401k_deferral_election = "Solo 401(k) Employee Elective Deferral",
  ytd_solo401k_deferral = "YTD Solo 401(k) Employee Deferrals",
  ytd_solo401k_employer = "YTD Solo 401(k) Employer Contributions",
  solo401k_deferral_limit = "Solo 401(k) Employee Deferral Limit",
  solo401k_catchup_limit = "Solo 401(k) Catch-Up Limit",
  solo401k_combined_limit = "Solo 401(k) Combined Contribution Limit"
)
simple_field_labels <- c(
  simple_deferral_election = "SIMPLE IRA Employee Elective Deferral",
  ytd_simple_deferral = "YTD SIMPLE IRA Employee Deferrals",
  simple_deferral_limit = "SIMPLE IRA Employee Deferral Limit",
  simple_catchup_limit = "SIMPLE IRA Catch-Up Limit",
  simple_match_rate = "SIMPLE IRA Employer Match Rate",
  simple_nonelective_rate = "SIMPLE IRA Employer Nonelective Rate"
)

ui <- page_sidebar(
  title = paste("Solo S-Corp Payroll & Cash Planner — Version", app_version),
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  tags$style(HTML("
    .sidebar .accordion-button, .sidebar .accordion-button:not(.collapsed), .sidebar .accordion-body {
      background-color: #e3f2fd;
    }

    /* bslib puts a full-height resize handle (z-index 1001) on the sidebar's
       right edge -- directly on top of the scrollbar, covering 10 of its 16px.
       That leaves only a ~6px sliver to grab, and missing it gives the
       left/right resize cursor instead, which is nearly impossible to use on a
       short screen where the sidebar scrolls most. The sidebar is a fixed
       width, so the handle isn't needed. */
    .bslib-sidebar-resize-handle {
      display: none !important;
    }

    /* Make the reclaimed scrollbar easy to see and grab. */
    .sidebar::-webkit-scrollbar {
      width: 14px;
    }
    .sidebar::-webkit-scrollbar-thumb {
      background-color: #9aa0a6;
      border-radius: 7px;
      border: 3px solid transparent;
      background-clip: content-box;
    }
    .sidebar::-webkit-scrollbar-thumb:hover {
      background-color: #6c757d;
    }

    /* Each results table ends with its bottom line -- Net employee paycheck on
       the left, Available cash on the right -- but they render with the same
       weight as any itemized row above them. Lift the last row of each so the
       figure that actually matters reads as the total. Uses the accounting
       convention of a rule above the total, plus the same pale blue as the
       sidebar for consistency. !important is needed to beat table-striped,
       which sets cell backgrounds. */
    #employee_results tbody tr:last-child td,
    #employer_results tbody tr:last-child td {
      background-color: #fff !important;
      border-top: 2px solid #ced4da;
      font-weight: 700;
      font-size: 1.08em;
      padding-top: 0.55rem;
      padding-bottom: 0.55rem;
    }

    /* Divider between the label and the amount, matching the rule above.
       Kept in the same light-grey family as the table's own borders (#dee2e6)
       rather than a dark ink -- on a white row it reads without shouting.
       The row is pinned to white because the two tables have 13 and 12 body
       rows, so with striping their last rows would otherwise land on
       different shades. */
    #employee_results tbody tr:last-child td:first-child,
    #employer_results tbody tr:last-child td:first-child {
      border-right: 2px solid #ced4da;
    }

    /* A year-to-date field reading zero. Amber rather than red: this is a
       nudge, not an error -- zero is often correct. Weight is a second,
       non-colour channel so the cue doesn't rely on colour alone. */
    .ytd-zero {
      color: #8a5a00;
      font-weight: 600;
    }

    /* A settings toggle that's easy to lose in the long stack of rate inputs.
       A pale panel with a left accent lifts it just enough to spot without
       shouting -- same blue family as the sidebar so it stays in key. */
    .callout-input {
      background-color: #eef5ff;
      border: 1px solid #cfe2ff;
      border-left: 3px solid #6ea8fe;
      border-radius: 4px;
      padding: 0.5rem 0.65rem;
      margin-bottom: 0.75rem;
    }
    .callout-input .form-check {
      margin-bottom: 0;
    }
  ")),

  tags$script(HTML("
    Shiny.addCustomMessageHandler('copyToClipboard', function(msg) {
      // btnId tells us which button to flash 'Copied!' on, since more than one
      // copy button now shares this handler.
      var btn = msg.btnId ? document.getElementById(msg.btnId) : null;
      if (msg.error) { alert(msg.error); return; }
      navigator.clipboard.writeText(msg.text).then(function() {
        if (!btn) return;
        var original = btn.innerHTML;
        btn.innerHTML = 'Copied!';
        setTimeout(function() { btn.innerHTML = original; }, 1500);
      }).catch(function(err) {
        alert('Could not copy to clipboard: ' + err);
      });
    });
  ")),

  # Tint the year-to-date fields whenever they read zero. Deliberately makes no
  # claim that zero is wrong -- with irregular billing there may genuinely have
  # been no payroll yet this year. It only draws the eye to a value worth a
  # second look, because forgetting to carry YTD forward produces a quietly
  # wrong answer (FUTA keeps being charged past the wage base, the Social
  # Security cap never engages) rather than an error.
  tags$script(HTML("
    (function() {
      var YTD_IDS = ['ytd_wages', 'ytd_sep', 'ytd_solo401k_deferral',
                     'ytd_solo401k_employer', 'ytd_simple_deferral'];
      function flagZeroYtd() {
        YTD_IDS.forEach(function(id) {
          var el = document.getElementById(id);
          if (!el) return;                       // inside a hidden conditionalPanel
          var v = el.value;
          el.classList.toggle('ytd-zero', v !== '' && parseFloat(v) === 0);
        });
      }
      document.addEventListener('input', flagZeroYtd);
      // shiny:idle catches programmatic updates (Reset) and panels appearing.
      $(document).on('shiny:idle', flagZeroYtd);
    })();
  ")),

  sidebar = sidebar(
    width = 380,
    accordion(
      open = c("Scenario & Revenue", "Pay & Retirement"),
      accordion_panel(
        "Scenario & Revenue", icon = bsicons::bs_icon("clipboard-data"),
        div(
          actionButton("reset_inputs", "Reset inputs", icon = bsicons::bs_icon("arrow-counterclockwise"), class = "btn-outline-secondary btn-sm"),
          style = "margin-bottom: 12px;"
        ),
        textInput("scenario_name", "Scenario name", value = "July planning scenario"),
        dateInput("planning_month", "Planning month", value = first_of_current_month()),
        numericInput("total_receipt", "Total receipt ($)", value = 15700, min = 0, step = 0.01)
      ),
      accordion_panel(
        "Pay & Retirement", icon = bsicons::bs_icon("piggy-bank"),
        selectInput("gross_pay_mode", "Enter total gross pay as", choices = c("Dollars" = "dollars", "Percentage" = "percent")),
        conditionalPanel(
          condition = "input.gross_pay_mode == 'dollars'",
          numericInput("gross_pay_dollars", "Total gross pay ($)", value = 7850, min = 0, step = 0.01)
        ),
        conditionalPanel(
          condition = "input.gross_pay_mode == 'percent'",
          numericInput("gross_pay_percent", "Total gross pay (%)", value = 50, min = 0, max = 100, step = 0.01),
          helpText("Uses total receipt when positive and beginning LLC cash when receipt is zero."),
          textOutput("gross_pay_preview")
        ),
        selectInput("retirement_plan_type", "Retirement plan", choices = c("None", "SEP-IRA", "Solo 401(k)", "SIMPLE IRA"), selected = "None"),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'SEP-IRA'",
          sliderInput("sep_rate", "SEP contribution rate (%)", value = 0, min = 0, max = 25, step = 0.5),
          numericInput("ytd_sep", "YTD SEP contributions ($)", value = 0, min = 0)
        ),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'Solo 401(k)'",
          checkboxInput("solo401k_catchup_eligible", "Age 50+ (catch-up eligible)", value = FALSE),
          numericInput("ytd_solo401k_deferral", "YTD employee deferrals ($)", value = 0, min = 0),
          numericInput("ytd_solo401k_employer", "YTD employer contributions ($)", value = 0, min = 0),
          numericInput("solo401k_deferral_election", "Employee pre-tax deferral this payroll ($)", value = 0, min = 0),
          uiOutput("solo401k_deferral_room_ui"),
          sliderInput("solo401k_employer_rate", "Employer profit-sharing rate (%)", value = 0, min = 0, max = 25, step = 0.5),
          uiOutput("solo401k_employer_room_ui")
        ),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'SIMPLE IRA'",
          selectInput("simple_employer_formula", "Employer contribution formula", choices = c("Match", "Nonelective"), selected = "Match"),
          checkboxInput("simple_catchup_eligible", "Age 50+ (catch-up eligible)", value = FALSE),
          numericInput("ytd_simple_deferral", "YTD employee deferrals ($)", value = 0, min = 0),
          numericInput("simple_deferral_election", "Employee pre-tax deferral this payroll ($)", value = 0, min = 0),
          uiOutput("simple_deferral_room_ui")
        )
      ),
      accordion_panel(
        "Cash, Expenses & History", icon = bsicons::bs_icon("wallet2"),
        numericInput("beginning_cash", "Beginning LLC cash / total cash reserve ($)", value = 0),
        numericInput("other_opex", "Other operating expenses ($)", value = 0, min = 0),
        numericInput("payroll_fees", "Payroll service fees ($)", value = 0, min = 0),
        numericInput("min_cash_reserve", "Minimum operating cash reserve ($)", value = 0, min = 0),
        numericInput("ytd_wages", "YTD wages before this payroll ($)", value = 0, min = 0),
        numericInput("additional_fed_withholding", "Voluntary additional fed. withholding ($)", value = 0, min = 0)
      ),
      accordion_panel(
        "Default Tax Rates and Limits", icon = bsicons::bs_icon("sliders"),
        numericInput("fed_wh_rate", "Federal withholding planning rate (%)", value = 24, min = 0, max = 100, step = 0.1),
        numericInput("ee_ss_rate", "Employee Social Security rate (%)", value = 6.2, min = 0, max = 100, step = 0.01),
        numericInput("er_ss_rate", "Employer Social Security rate (%)", value = 6.2, min = 0, max = 100, step = 0.01),
        numericInput("ss_wage_base", "Social Security wage base ($ annual)", value = 184500, min = 0),
        numericInput("ee_medicare_rate", "Employee Medicare rate (%)", value = 1.45, min = 0, max = 100, step = 0.01),
        numericInput("er_medicare_rate", "Employer Medicare rate (%)", value = 1.45, min = 0, max = 100, step = 0.01),
        numericInput("add_medicare_rate", "Additional Medicare rate (%)", value = 0.9, min = 0, max = 100, step = 0.01),
        numericInput("add_medicare_threshold", "Additional Medicare threshold ($ annual)", value = 200000, min = 0),
        numericInput("state_income_tax_rate", "State income-tax rate (%)", value = 3.07, min = 0, max = 100, step = 0.01),
        numericInput("local_tax_rate", "Local income / occupational tax rate (%)", value = 1.65, min = 0, max = 100, step = 0.01),
        numericInput("lst", "Local Services Tax (LST) — flat $ per pay (PA municipal)", value = 0, min = 0, step = 0.01),
        numericInput("ee_sui_rate", "Employee state unemployment rate (%)", value = 0.07, min = 0, max = 100, step = 0.01),
        numericInput("er_sui_rate", "Employer state unemployment rate (%)", value = 6.5, min = 0, max = 100, step = 0.01),
        numericInput("sui_wage_base", "State unemployment wage base ($ annual)", value = 10000, min = 0),
        div(class = "callout-input",
          checkboxInput("ee_sui_uncapped", "Employee unemployment taxed on all wages (no wage base cap — PA)", value = FALSE)
        ),
        numericInput("ee_leave_rate", "Employee leave / disability rate (%)", value = 0, min = 0, max = 100, step = 0.01),
        numericInput("er_leave_rate", "Employer leave / disability rate (%)", value = 0, min = 0, max = 100, step = 0.01),
        numericInput("other_state_er_rate", "Other state payroll-tax rate (%)", value = 0, min = 0, max = 100, step = 0.01),
        numericInput("futa_rate", "FUTA rate (%) (federal unemployment tax)", value = 0.6, min = 0, max = 100, step = 0.01),
        numericInput("futa_wage_base", "FUTA wage base ($ annual)", value = 7000, min = 0),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'SEP-IRA'",
          numericInput("sep_annual_limit", "SEP annual contribution limit ($)", value = 72000, min = 0)
        ),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'Solo 401(k)'",
          numericInput("solo401k_deferral_limit", "Employee deferral limit ($ annual)", value = 23500, min = 0),
          numericInput("solo401k_catchup_limit", "Catch-up limit ($ annual, age 50+)", value = 7500, min = 0),
          numericInput("solo401k_combined_limit", "Combined contribution limit ($ annual)", value = 70000, min = 0)
        ),
        conditionalPanel(
          condition = "input.retirement_plan_type == 'SIMPLE IRA'",
          numericInput("simple_deferral_limit", "Employee deferral limit ($ annual)", value = 16000, min = 0),
          numericInput("simple_catchup_limit", "Catch-up limit ($ annual, age 50+)", value = 3500, min = 0),
          numericInput("simple_match_rate", "Employer match rate (%)", value = 3, min = 0, max = 100, step = 0.5),
          numericInput("simple_nonelective_rate", "Employer nonelective rate (%)", value = 2, min = 0, max = 100, step = 0.5)
        )
      )
    )
  ),

  div(
    style = "text-align: right;",
    actionButton("show_glossary", "Glossary", icon = bsicons::bs_icon("book"), class = "btn-outline-secondary btn-sm")
  ),

  div(
    class = "alert alert-light border",
    div(style = "color: firebrick;", strong("DISCLAIMER: "), "Use for planning purposes only. Tax and payroll filing should be performed only by a professional."),
    div(style = "color: #212529;", "One S corporation. One W-2 employee, who is also the owner. One payroll scenario at a time. Not payroll processing or tax-return preparation.")
  ),

  layout_columns(
    col_widths = c(4, 4, 4),
    value_box(
      title = "Available cash",
      value = textOutput("available_cash_out", inline = TRUE),
      showcase = bsicons::bs_icon("cash-coin")
    ),
    value_box(
      title = "Available cash margin",
      value = textOutput("margin_out", inline = TRUE),
      showcase = bsicons::bs_icon("percent")
    ),
    uiOutput("status_box")
  ),

  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("Employee Payroll Results"),
      tableOutput("employee_results"),
      div(
        actionButton("copy_employee", "Copy to clipboard", icon = bsicons::bs_icon("clipboard"), class = "btn-outline-secondary btn-sm"),
        style = "margin-top: 6px;"
      )
    ),
    card(
      card_header("Employer Obligations and Cash Planning"),
      div(
        class = "alert alert-warning py-2 mb-2",
        tags$strong("Year-to-date payroll warning. "),
        "FUTA and state unemployment estimates may be overstated if you've already paid unemployment tax on wages up to the applicable annual wage base."
      ),
      tableOutput("employer_results")
    )
  ),

  card(
    card_header("Copy-Ready Payroll Snapshot"),
    p("Dial in a scenario above, then add it to the table below. Repeat for as many scenarios as you like, then download them all at once."),
    div(
      actionButton("add_snapshot", "Add this scenario to the table", icon = bsicons::bs_icon("plus-square"), class = "btn-primary"),
      actionButton("clear_snapshots", "Clear table", icon = bsicons::bs_icon("trash"), class = "btn-outline-secondary"),
      style = "margin-bottom: 10px;"
    ),
    textOutput("snapshot_count"),
    div(style = "overflow-x: auto;", tableOutput("snapshot_table")),
    p(
      em("Rate columns are rounded to 2 decimal places on screen for readability (e.g. 3.07% shows as 0.03) — the downloaded CSV and clipboard copy both retain full precision (0.0307)."),
      style = "font-size: 0.85em; color: #495057;"
    ),
    div(
      downloadButton("download_snapshot", "Download snapshot table (CSV)"),
      actionButton("copy_snapshot", "Copy to clipboard", icon = bsicons::bs_icon("clipboard"), class = "btn-outline-secondary"),
      style = "margin-top: 10px;"
    ),
    # Affects the clipboard copy only (the CSV download stays wide for
    # spreadsheets). Transposed = one field per line, which pastes into an
    # email far more readably than a very wide table.
    checkboxInput("snapshot_transpose", "Transpose the clipboard copy to long format (better for email)", value = FALSE)
  )
)

server <- function(input, output, session) {

  observeEvent(input$show_glossary, {
    showModal(modalDialog(
      title = "Glossary",
      div(
        style = "max-height: 60vh; overflow-y: auto;",
        strong("Cash Health Status thresholds"),
        p("Fixed by the app, not user-editable — the available cash margin is looked up against these bands:"),
        tableOutput("thresholds_table"),
        hr(),
        strong("Term definitions"),
        tableOutput("glossary_table")
      ),
      easyClose = TRUE,
      size = "l"
    ))
  })

  output$glossary_table <- renderTable(glossary, striped = TRUE, bordered = TRUE, colnames = TRUE)

  output$thresholds_table <- renderTable({
    t <- health_status_table
    n <- nrow(t)
    ranges <- character(n)
    ranges[1] <- paste("Below", pct(t$threshold[2]))
    if (n > 2) {
      for (i in 2:(n - 1)) {
        ranges[i] <- paste(pct(t$threshold[i]), "to under", pct(t$threshold[i + 1]))
      }
    }
    ranges[n] <- paste(pct(t$threshold[n]), "or more")
    data.frame("Available Cash Margin" = ranges, "Status" = t$status, check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, colnames = TRUE)

  # "Reset inputs" leaves the Default Tax Rates and Limits alone.
  observeEvent(input$reset_inputs, {
    updateTextInput(session, "scenario_name", value = "")
    updateDateInput(session, "planning_month", value = first_of_current_month())
    updateNumericInput(session, "total_receipt", value = 15700)
    updateSelectInput(session, "gross_pay_mode", selected = "dollars")
    updateNumericInput(session, "gross_pay_dollars", value = 7850)
    updateNumericInput(session, "gross_pay_percent", value = 50)
    updateNumericInput(session, "beginning_cash", value = 0)
    updateNumericInput(session, "other_opex", value = 0)
    updateNumericInput(session, "payroll_fees", value = 0)
    updateNumericInput(session, "min_cash_reserve", value = 0)
    updateNumericInput(session, "ytd_wages", value = 0)
    updateNumericInput(session, "additional_fed_withholding", value = 0)
    updateSelectInput(session, "retirement_plan_type", selected = "None")
    updateSliderInput(session, "sep_rate", value = 0)
    updateNumericInput(session, "ytd_sep", value = 0)
    updateSliderInput(session, "solo401k_employer_rate", value = 0)
    updateNumericInput(session, "solo401k_deferral_election", value = 0)
    updateCheckboxInput(session, "solo401k_catchup_eligible", value = FALSE)
    updateNumericInput(session, "ytd_solo401k_deferral", value = 0)
    updateNumericInput(session, "ytd_solo401k_employer", value = 0)
    updateSelectInput(session, "simple_employer_formula", selected = "Match")
    updateNumericInput(session, "simple_deferral_election", value = 0)
    updateCheckboxInput(session, "simple_catchup_eligible", value = FALSE)
    updateNumericInput(session, "ytd_simple_deferral", value = 0)
  })

  inputs <- reactive({
    list(
      planning_month = input$planning_month,
      total_receipt = input$total_receipt,
      gross_pay_percent = if (identical(input$gross_pay_mode, "percent")) input$gross_pay_percent else NULL,
      gross_pay_dollars = if (identical(input$gross_pay_mode, "dollars")) input$gross_pay_dollars else NULL,
      beginning_cash = input$beginning_cash,
      other_opex = input$other_opex,
      payroll_fees = input$payroll_fees,
      min_cash_reserve = input$min_cash_reserve,
      ytd_wages = input$ytd_wages,
      additional_fed_withholding = input$additional_fed_withholding,
      retirement_plan_type = input$retirement_plan_type,
      sep_rate = input$sep_rate / 100,
      ytd_sep = input$ytd_sep,
      solo401k_employer_rate = input$solo401k_employer_rate / 100,
      solo401k_deferral_election = input$solo401k_deferral_election,
      solo401k_catchup_eligible = input$solo401k_catchup_eligible,
      ytd_solo401k_deferral = input$ytd_solo401k_deferral,
      ytd_solo401k_employer = input$ytd_solo401k_employer,
      simple_employer_formula = input$simple_employer_formula,
      simple_deferral_election = input$simple_deferral_election,
      simple_catchup_eligible = input$simple_catchup_eligible,
      ytd_simple_deferral = input$ytd_simple_deferral,
      scenario_name = input$scenario_name
    )
  })

  tax <- reactive({
    list(
      fed_wh_rate = input$fed_wh_rate / 100,
      ee_ss_rate = input$ee_ss_rate / 100,
      er_ss_rate = input$er_ss_rate / 100,
      ss_wage_base = input$ss_wage_base,
      ee_medicare_rate = input$ee_medicare_rate / 100,
      er_medicare_rate = input$er_medicare_rate / 100,
      add_medicare_rate = input$add_medicare_rate / 100,
      add_medicare_threshold = input$add_medicare_threshold,
      state_income_tax_rate = input$state_income_tax_rate / 100,
      local_tax_rate = input$local_tax_rate / 100,
      lst = input$lst,
      ee_sui_rate = input$ee_sui_rate / 100,
      er_sui_rate = input$er_sui_rate / 100,
      sui_wage_base = input$sui_wage_base,
      ee_sui_uncapped = isTRUE(input$ee_sui_uncapped),
      ee_leave_rate = input$ee_leave_rate / 100,
      er_leave_rate = input$er_leave_rate / 100,
      other_state_er_rate = input$other_state_er_rate / 100,
      futa_rate = input$futa_rate / 100,
      futa_wage_base = input$futa_wage_base,
      sep_annual_limit = input$sep_annual_limit,
      solo401k_deferral_limit = input$solo401k_deferral_limit,
      solo401k_catchup_limit = input$solo401k_catchup_limit,
      solo401k_combined_limit = input$solo401k_combined_limit,
      simple_deferral_limit = input$simple_deferral_limit,
      simple_catchup_limit = input$simple_catchup_limit,
      simple_match_rate = input$simple_match_rate / 100,
      simple_nonelective_rate = input$simple_nonelective_rate / 100
    )
  })

  results <- reactive({
    req(input$gross_pay_mode)
    active_field_labels <- c(
      numeric_field_labels,
      if (identical(input$gross_pay_mode, "percent")) c(gross_pay_percent = "Total Gross Pay (%)")
      else c(gross_pay_dollars = "Total Gross Pay ($)"),
      if (identical(input$retirement_plan_type, "SEP-IRA")) sep_field_labels,
      if (identical(input$retirement_plan_type, "Solo 401(k)")) solo401k_field_labels,
      if (identical(input$retirement_plan_type, "SIMPLE IRA")) simple_field_labels
    )
    for (field_id in names(active_field_labels)) {
      validate(need(isTRUE(is.finite(input[[field_id]])), paste(active_field_labels[[field_id]], "should be a number")))
    }
    validate(need(input$total_receipt >= 0, "Total Receipt must be zero or more"))
    if (identical(input$gross_pay_mode, "percent")) {
      validate(need(input$gross_pay_percent >= 0 && input$gross_pay_percent <= 100,
                    "Total Gross Pay (%) must be between 0 and 100"))
    } else {
      validate(need(input$gross_pay_dollars >= 0, "Total Gross Pay ($) must be zero or more"))
    }
    calculate_planner(inputs(), tax())
  })

  output$available_cash_out <- renderText(money(results()$available_cash))
  output$margin_out <- renderText(pct(results()$available_cash_margin))
  output$gross_pay_preview <- renderText({
    r <- results()
    basis <- if (r$client_receipts == 0) "beginning LLC cash" else "total receipt"
    paste0("Gross pay: ", money(r$gross_wages), " based on ", money(r$gross_pay_basis), " in ", basis, ".")
  })

  room_note <- function(room, label, maxed_out_text) {
    if (room <= 0) {
      div(class = "text-danger", style = "font-size: 0.85em; margin-top: -10px; margin-bottom: 15px;", maxed_out_text)
    } else {
      div(style = "font-size: 0.85em; color: #495057; margin-top: -10px; margin-bottom: 15px;", label, strong(money(room)))
    }
  }

  output$solo401k_deferral_room_ui <- renderUI({
    room_note(
      results()$solo401k_deferral_room,
      "Deferral room remaining this year: ",
      "You've used your full employee deferral room for the year."
    )
  })

  output$simple_deferral_room_ui <- renderUI({
    room_note(
      results()$simple_deferral_room,
      "Deferral room remaining this year: ",
      "You've used your full employee deferral room for the year."
    )
  })

  output$solo401k_employer_room_ui <- renderUI({
    room_note(
      results()$solo401k_employer_room,
      "Combined room remaining for the employer contribution: ",
      "You've used your full Solo 401(k) combined room for the year — no more employer contribution is possible."
    )
  })

  # Keeps the employer-rate slider's usable range tied to the actual dollar
  # room left under the combined limit (as a % of gross wages), so toggling
  # catch-up or entering YTD amounts visibly changes what's draggable,
  # instead of only showing up in a results-table number.
  observe({
    r <- results()
    gross <- r$gross_wages
    max_pct <- if (is.na(gross) || gross <= 0) 0 else min(25, round(r$solo401k_employer_room / gross * 100, 2))
    current <- input$solo401k_employer_rate
    new_value <- if (is.na(current) || current > max_pct) max_pct else current
    updateSliderInput(session, "solo401k_employer_rate", max = max_pct, value = new_value)
  })

  output$status_box <- renderUI({
    status <- results()$health_status
    value_box(
      title = "Cash Health Status",
      value = status,
      showcase = bsicons::bs_icon("heart-pulse"),
      theme = status_theme(status)
    )
  })

  # Built once so the table and its copy button share exactly one definition.
  employee_results_df <- reactive({
    r <- results()
    data.frame(
      Item = c(
        "Gross W-2 wages", "Federal income tax withheld", "Employee Social Security",
        "Employee Medicare", "Additional Medicare (surtax above threshold)", "State income tax",
        "Local income / occupational tax", "Employee state unemployment",
        "Employee leave / disability", "Local Services Tax (LST)",
        "Total employee withholding",
        "Retirement employee deferral", "Net employee paycheck"
      ),
      Amount = c(
        money(r$gross_wages), money(r$fed_withholding), money(r$ee_ss),
        money(r$ee_medicare), money(r$add_medicare), money(r$state_income_tax),
        money(r$local_tax), money(r$ee_sui), money(r$ee_leave), money(r$lst),
        money(r$total_ee_withholding), money(r$retirement_employee_deferral),
        money(r$net_paycheck)
      ),
      check.names = FALSE
    )
  })

  output$employee_results <- renderTable({
    employee_results_df()
  }, striped = TRUE, bordered = TRUE, colnames = TRUE)

  output$employer_results <- renderTable({
    r <- results()
    # Available cash is just cash-after-obligations minus the minimum reserve,
    # so at the default reserve of $0 the two rows show the same number and
    # read like a duplicate. Naming the reserve in the label explains why they
    # match (or differ) without hiding either figure.
    available_cash_label <- paste0("Available cash (after ", money(inputs()$min_cash_reserve), " reserve)")
    data.frame(
      Item = c(
        "Employer Social Security", "Employer Medicare", "Employer state unemployment",
        "Employer leave / disability", "Other state payroll tax (catch-all)",
        "FUTA (federal unemployment tax)", "Retirement employer contribution",
        "Total payroll cash requirement", "Cash after all obligations", available_cash_label
      ),
      Amount = c(
        money(r$er_ss), money(r$er_medicare), money(r$er_sui),
        money(r$er_leave), money(r$other_state_er), money(r$futa),
        money(r$retirement_employer_contribution),
        money(r$total_payroll_cash_requirement), money(r$cash_after_obligations), money(r$available_cash)
      )
    )
  }, striped = TRUE, bordered = TRUE, colnames = TRUE)

  snapshot <- reactive({
    build_snapshot_row(inputs(), tax(), results())
  })

  # Captured scenarios accumulate in-session only: one row per click of
  # "Add this scenario", in click order, with no dedup or upsert-by-month.
  # This lives in browser-session memory, not on disk — download before
  # the tab closes or the session times out.
  captured_snapshots <- reactiveVal(NULL)

  observeEvent(input$add_snapshot, {
    existing <- captured_snapshots()
    captured_snapshots(if (is.null(existing)) snapshot() else rbind(existing, snapshot()))
  })

  observeEvent(input$clear_snapshots, {
    captured_snapshots(NULL)
  })

  output$snapshot_count <- renderText({
    n <- nrow(captured_snapshots())
    if (is.null(n) || n == 0) "No scenarios captured yet." else paste(n, "scenario(s) captured.")
  })

  output$snapshot_table <- renderTable({
    validate(need(!is.null(captured_snapshots()), "Add a scenario to see it here."))
    captured_snapshots()
  }, striped = TRUE, bordered = TRUE, colnames = TRUE)

  output$download_snapshot <- downloadHandler(
    filename = function() "payroll_snapshots.csv",
    content = function(file) {
      write.csv(captured_snapshots(), file, row.names = FALSE)
    }
  )

  observeEvent(input$copy_snapshot, {
    data <- captured_snapshots()
    if (is.null(data)) {
      session$sendCustomMessage("copyToClipboard",
        list(btnId = "copy_snapshot", error = "Add a scenario to the table before copying."))
      return()
    }
    if (isTRUE(input$snapshot_transpose)) {
      # t() turns each column into a row: field names down the first column,
      # one column per captured scenario. col.names = FALSE drops the numeric
      # scenario indices -- the "Scenario Name" row already identifies them.
      tsv <- paste(capture.output(
        write.table(t(data), sep = "\t", col.names = FALSE, quote = FALSE)),
        collapse = "\n")
    } else {
      tsv <- paste(capture.output(
        write.table(data, sep = "\t", row.names = FALSE, quote = FALSE)),
        collapse = "\n")
    }
    session$sendCustomMessage("copyToClipboard", list(btnId = "copy_snapshot", text = tsv))
  })

  # The Employee Payroll Results table is already vertical (Item / Amount), so
  # it copies as-is -- no transpose needed; that shape pastes cleanly into email.
  observeEvent(input$copy_employee, {
    tsv <- paste(capture.output(
      write.table(employee_results_df(), sep = "\t", row.names = FALSE, quote = FALSE)),
      collapse = "\n")
    session$sendCustomMessage("copyToClipboard", list(btnId = "copy_employee", text = tsv))
  })
}

shinyApp(ui, server)
