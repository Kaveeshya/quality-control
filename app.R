# ===============================
# Load required libraries
# ===============================
library(shiny)
library(qcc)
library(shinydashboard)
library(DT)
library(readxl)
library(plotly)

# ===============================
# UI
# ===============================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = span(
      icon("chart-line"), 
      "QCC Control Charts",
      style = "font-weight: 600; font-size: 18px;"
    ),
    titleWidth = 280,
    tags$li(
      class = "dropdown",
      actionButton("darkModeToggle", 
                   icon("moon"),
                   class = "btn-link",
                   style = "color: white; border: none; background: transparent; margin-top: 7px; font-size: 18px; padding: 10px 15px; cursor: pointer;",
                   title = "Toggle Dark Mode")
    )
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("Dashboard", tabName = "dashboard", icon = icon("chart-bar")),
      menuItem("Data Input", tabName = "datainput", icon = icon("file-upload")),
      menuItem("Data View", tabName = "dataview", icon = icon("table")),
      menuItem("Settings", tabName = "settings", icon = icon("sliders-h")),
      menuItem("About", tabName = "about", icon = icon("info-circle"))
    ),
    hr(style = "border-color: rgba(255,255,255,0.1);"),
    div(style = "padding: 0 15px;",
        h4("Quick Add Sample", style = "color: #fff; font-weight: 600; margin-bottom: 15px;"),
        uiOutput("dynamicInputs"),
        actionButton("addBtn", "Add Sample", icon = icon("plus-circle"),
                     class = "btn-success btn-block", 
                     style = "margin: 10px 0; border-radius: 8px; font-weight: 500; box-shadow: 0 2px 4px rgba(0,0,0,0.1);"),
        actionButton("resetBtn", "Clear All Data", icon = icon("trash-alt"),
                     class = "btn-danger btn-block", 
                     style = "margin: 10px 0; border-radius: 8px; font-weight: 500; box-shadow: 0 2px 4px rgba(0,0,0,0.1);")
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Custom Premium Styling with Dark Mode */
        @import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap');
        
        /* ============================================
           CSS VARIABLES FOR THEMING
        ============================================ */
        :root {
          --bg-primary: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%);
          --bg-box: #ffffff;
          --text-primary: #2d3748;
          --text-secondary: #666;
          --text-muted: #999;
          --border-color: #e0e0e0;
          --border-light: #f0f0f0;
          --shadow-sm: 0 2px 4px rgba(0,0,0,0.1);
          --shadow-md: 0 4px 6px rgba(0,0,0,0.07), 0 2px 4px rgba(0,0,0,0.06);
          --shadow-lg: 0 12px 20px rgba(0,0,0,0.1), 0 4px 8px rgba(0,0,0,0.08);
          --input-bg: #fff;
          --input-border: #e0e0e0;
          --table-hover: #f8f9fa;
          --sidebar-bg: #222d32;
          --header-bg: #3c8dbc;
          --code-bg: #f4f4f4;
          --success-bg: rgba(67, 233, 123, 0.1);
          --error-bg: rgba(245, 87, 108, 0.1);
        }
        
        /* Dark Mode Variables */
        body.dark-mode {
          --bg-primary: linear-gradient(135deg, #1a202c 0%, #2d3748 100%);
          --bg-box: #1e1e1e;
          --text-primary: #e2e8f0;
          --text-secondary: #a0aec0;
          --text-muted: #718096;
          --border-color: #2d3748;
          --border-light: #374151;
          --shadow-sm: 0 2px 4px rgba(0,0,0,0.3);
          --shadow-md: 0 4px 6px rgba(0,0,0,0.2), 0 2px 4px rgba(0,0,0,0.15);
          --shadow-lg: 0 12px 20px rgba(0,0,0,0.3), 0 4px 8px rgba(0,0,0,0.2);
          --input-bg: #2d3748;
          --input-border: #4a5568;
          --table-hover: #2d3748;
          --sidebar-bg: #1a202c;
          --header-bg: #2d3748;
          --code-bg: #2d3748;
          --success-bg: rgba(67, 233, 123, 0.15);
          --error-bg: rgba(245, 87, 108, 0.15);
        }
        
        /* ============================================
           BASE STYLES
        ============================================ */
        body, .content-wrapper, .main-sidebar {
          font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        
        .content-wrapper {
          background: var(--bg-primary);
          min-height: 100vh;
        }
        
        /* ============================================
           HEADER STYLING
        ============================================ */
        .main-header .navbar {
          background: var(--header-bg);
          transition: background-color 0.3s ease;
        }
        
        body.dark-mode .main-header .navbar {
          background: #1a202c;
          border-bottom: 1px solid #2d3748;
        }
        
        .main-header .logo {
          background: var(--header-bg);
          transition: background-color 0.3s ease;
        }
        
        body.dark-mode .main-header .logo {
          background: #1a202c;
          border-right: 1px solid #2d3748;
        }
        
        /* Dark Mode Toggle Button */
        #darkModeToggle {
          transition: transform 0.3s ease, color 0.3s ease;
        }
        
        #darkModeToggle:hover {
          transform: rotate(20deg) scale(1.1);
        }
        
        /* ============================================
           SIDEBAR STYLING
        ============================================ */
        .main-sidebar {
          background: var(--sidebar-bg);
          transition: background-color 0.3s ease;
        }
        
        body.dark-mode .main-sidebar {
          background: #1a202c;
          border-right: 1px solid #2d3748;
        }
        
        .sidebar-menu > li > a {
          border-left: 3px solid transparent;
          transition: all 0.3s ease;
          color: #b8c7ce;
        }
        
        body.dark-mode .sidebar-menu > li > a {
          color: #a0aec0;
        }
        
        .sidebar-menu > li.active > a,
        .sidebar-menu > li:hover > a {
          border-left-color: #667eea;
          background: rgba(102, 126, 234, 0.15);
        }
        
        .sidebar hr {
          border-color: rgba(255,255,255,0.1);
        }
        
        body.dark-mode .sidebar hr {
          border-color: rgba(255,255,255,0.1);
        }
        
        .sidebar h4 {
          color: #fff;
        }
        
        body.dark-mode .sidebar h4 {
          color: #e2e8f0;
        }
        
        /* ============================================
           BOX STYLING
        ============================================ */
        .box {
          border-radius: 12px;
          box-shadow: var(--shadow-md);
          border: none;
          transition: transform 0.3s ease, box-shadow 0.3s ease, background-color 0.3s ease;
          background: var(--bg-box);
        }
        
        body.dark-mode .box {
          background: var(--bg-box);
          border: 1px solid var(--border-color);
        }
        
        .box:hover {
          transform: translateY(-2px);
          box-shadow: var(--shadow-lg);
        }
        
        .box-header {
          border-bottom: 2px solid var(--border-light);
          padding: 15px 20px;
          transition: border-color 0.3s ease;
        }
        
        .box-title {
          font-weight: 600;
          font-size: 16px;
          letter-spacing: -0.3px;
          color: var(--text-primary);
          transition: color 0.3s ease;
        }
        
        /* ============================================
           VALUE BOXES
        ============================================ */
        .small-box {
          border-radius: 12px;
          box-shadow: var(--shadow-md);
          transition: all 0.3s ease;
          background: linear-gradient(135deg, var(--color-start), var(--color-end));
        }
        
        .small-box:hover {
          transform: translateY(-4px);
          box-shadow: var(--shadow-lg);
        }
        
        .small-box.bg-purple {
          --color-start: #667eea;
          --color-end: #764ba2;
        }
        
        .small-box.bg-blue {
          --color-start: #4facfe;
          --color-end: #00f2fe;
        }
        
        .small-box.bg-green {
          --color-start: #43e97b;
          --color-end: #38f9d7;
        }
        
        body.dark-mode .small-box {
          opacity: 0.95;
        }
        
        .small-box .icon {
          font-size: 70px;
          opacity: 0.3;
        }
        
        .small-box h3, .small-box p {
          text-shadow: 0 1px 2px rgba(0,0,0,0.1);
        }
        
        /* ============================================
           BUTTONS
        ============================================ */
        .btn {
          border-radius: 8px;
          font-weight: 500;
          padding: 10px 20px;
          transition: all 0.3s ease;
          border: none;
          box-shadow: var(--shadow-sm);
        }
        
        .btn:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.15);
        }
        
        .btn-success {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
        }
        
        .btn-danger {
          background: linear-gradient(135deg, #f093fb 0%, #f5576c 100%);
        }
        
        .btn-warning {
          background: linear-gradient(135deg, #fad0c4 0%, #ff9a9e 100%);
          color: #fff;
        }
        
        .btn-primary {
          background: linear-gradient(135deg, #4facfe 0%, #00f2fe 100%);
        }
        
        .btn-info {
          background: linear-gradient(135deg, #43e97b 0%, #38f9d7 100%);
        }
        
        /* ============================================
           FORM CONTROLS
        ============================================ */
        .form-control, 
        .numeric-input, 
        input[type='number'], 
        input[type='text'],
        select, 
        textarea {
          border-radius: 8px;
          border: 1.5px solid var(--input-border);
          padding: 10px 15px;
          transition: all 0.3s ease;
          font-size: 14px;
          background: var(--input-bg);
          color: var(--text-primary);
        }
        
        .form-control:focus, 
        .numeric-input:focus, 
        input:focus, 
        select:focus, 
        textarea:focus {
          border-color: #667eea;
          box-shadow: 0 0 0 3px rgba(102, 126, 234, 0.1);
          outline: none;
          background: var(--input-bg);
        }
        
        .sidebar .form-control,
        .sidebar input[type='number'] {
          background: rgba(255,255,255,0.9);
          color: #333;
          margin-bottom: 8px;
        }
        
        body.dark-mode .sidebar .form-control,
        body.dark-mode .sidebar input[type='number'] {
          background: rgba(45, 55, 72, 0.9);
          color: #e2e8f0;
          border-color: #4a5568;
        }
        
        /* Numeric input arrows */
        input[type='number'] {
          -moz-appearance: textfield;
        }
        
        input[type='number']::-webkit-inner-spin-button,
        input[type='number']::-webkit-outer-spin-button {
          -webkit-appearance: none;
          margin: 0;
        }
        
        /* ============================================
           TEXT STYLING
        ============================================ */
        h2, h3, h4 {
          font-weight: 600;
          letter-spacing: -0.5px;
          color: var(--text-primary);
          transition: color 0.3s ease;
        }
        
        p, li, label, .help-block {
          color: var(--text-secondary);
          transition: color 0.3s ease;
        }
        
        /* ============================================
           TABLES
        ============================================ */
        .dataTables_wrapper {
          padding: 20px;
        }
        
        body.dark-mode .dataTables_wrapper {
          color: var(--text-primary);
        }
        
        table.dataTable {
          background: var(--bg-box);
          color: var(--text-primary);
          transition: background-color 0.3s ease;
        }
        
        table.dataTable thead th {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          color: white;
          font-weight: 600;
          padding: 15px;
          border: none;
        }
        
        table.dataTable tbody tr {
          transition: all 0.2s ease;
          background: var(--bg-box);
        }
        
        table.dataTable tbody tr:hover {
          background-color: var(--table-hover) !important;
          transform: scale(1.01);
        }
        
        table.dataTable tbody td {
          color: var(--text-primary);
          border-color: var(--border-color);
          transition: color 0.3s ease, border-color 0.3s ease;
        }
        
        .dataTables_filter input,
        .dataTables_length select {
          background: var(--input-bg);
          color: var(--text-primary);
          border: 1px solid var(--input-border);
          transition: all 0.3s ease;
        }
        
        .dataTables_info,
        .dataTables_paginate {
          color: var(--text-secondary);
        }
        
        /* ============================================
           MODAL DIALOGS
        ============================================ */
        .modal-content {
          border-radius: 16px;
          border: none;
          box-shadow: 0 20px 25px rgba(0,0,0,0.15);
          background: var(--bg-box);
          transition: background-color 0.3s ease;
        }
        
        body.dark-mode .modal-content {
          background: #1e1e1e;
          border: 1px solid #2d3748;
        }
        
        .modal-header {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          color: white;
          border-radius: 16px 16px 0 0;
          border-bottom: none;
        }
        
        .modal-body {
          color: var(--text-primary);
          transition: color 0.3s ease;
        }
        
        /* ============================================
           CHARTS
        ============================================ */
        .chart-container {
          background: var(--bg-box);
          border-radius: 12px;
          padding: 20px;
          box-shadow: var(--shadow-md);
          transition: background-color 0.3s ease;
        }
        
        /* ============================================
           VIOLATION BOXES
        ============================================ */
        .violation-box {
          border-left: 4px solid;
          padding: 15px 20px;
          border-radius: 8px;
          margin: 10px 0;
          animation: slideIn 0.5s ease;
          background: var(--bg-box);
          transition: background-color 0.3s ease;
        }
        
        @keyframes slideIn {
          from {
            opacity: 0;
            transform: translateY(-10px);
          }
          to {
            opacity: 1;
            transform: translateY(0);
          }
        }
        
        .success-message {
          border-left-color: #43e97b;
          background: linear-gradient(to right, var(--success-bg), var(--bg-box));
        }
        
        .error-message {
          border-left-color: #f5576c;
          background: linear-gradient(to right, var(--error-bg), var(--bg-box));
        }
        
        /* ============================================
           CODE BLOCKS
        ============================================ */
        pre, code {
          background: var(--code-bg);
          color: var(--text-primary);
          border: 1px solid var(--border-color);
          border-radius: 8px;
          transition: all 0.3s ease;
        }
        
        /* ============================================
           SCROLLBARS
        ============================================ */
        ::-webkit-scrollbar {
          width: 8px;
          height: 8px;
        }
        
        ::-webkit-scrollbar-track {
          background: var(--border-color);
          border-radius: 10px;
        }
        
        ::-webkit-scrollbar-thumb {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          border-radius: 10px;
        }
        
        ::-webkit-scrollbar-thumb:hover {
          background: #764ba2;
        }
        
        /* ============================================
           MISC
        ============================================ */
        .alert {
          border-radius: 12px;
          border: none;
          box-shadow: var(--shadow-sm);
        }
        
        .info-box {
          border-radius: 12px;
          box-shadow: var(--shadow-md);
          transition: transform 0.3s ease, background-color 0.3s ease;
          background: var(--bg-box);
        }
        
        .info-box:hover {
          transform: translateY(-2px);
        }
        
        textarea.form-control {
          font-family: 'Monaco', 'Courier New', monospace;
          font-size: 13px;
        }
        
        /* Status badges */
        .status-badge {
          display: inline-block;
          padding: 4px 12px;
          border-radius: 20px;
          font-size: 12px;
          font-weight: 600;
          text-transform: uppercase;
          letter-spacing: 0.5px;
        }
        
        .status-ok {
          background: linear-gradient(135deg, #43e97b 0%, #38f9d7 100%);
          color: white;
        }
        
        .status-error {
          background: linear-gradient(135deg, #f093fb 0%, #f5576c 100%);
          color: white;
        }
        
        /* ============================================
           ANIMATIONS
        ============================================ */
        @keyframes pulse {
          0%, 100% { opacity: 1; }
          50% { opacity: 0.5; }
        }
        
        .loading {
          animation: pulse 1.5s ease-in-out infinite;
        }
        
        /* Smooth transitions */
        * {
          transition-property: background-color, color, border-color;
          transition-duration: 0.3s;
          transition-timing-function: ease;
        }
        
        /* Override for buttons and hover effects */
        .btn,
        .box,
        .small-box,
        table.dataTable tbody tr {
          transition: all 0.3s ease;
        }
      ")),
      tags$script(HTML("
        $(document).ready(function() {
          // Check for saved dark mode preference
          if (localStorage.getItem('darkMode') === 'true') {
            $('body').addClass('dark-mode');
            $('#darkModeToggle i').removeClass('fa-moon').addClass('fa-sun');
          }
          
          // Dark mode toggle handler
          $(document).on('click', '#darkModeToggle', function(e) {
            e.preventDefault();
            $('body').toggleClass('dark-mode');
            var isDark = $('body').hasClass('dark-mode');
            localStorage.setItem('darkMode', isDark);
            
            // Change icon with smooth transition
            var icon = $('#darkModeToggle i');
            if (isDark) {
              icon.removeClass('fa-moon').addClass('fa-sun');
            } else {
              icon.removeClass('fa-sun').addClass('fa-moon');
            }
          });

          // Nudge Shiny to recalc plot dimensions whenever a box is
          // expanded/collapsed or a tab becomes visible, so previously
          // hidden plots redraw at the correct size immediately.
          $(document).on('shown.bs.tab click', '.box-title, a[data-toggle=\"tab\"], .sidebar-menu a', function() {
            setTimeout(function() {
              $(window).trigger('resize');
            }, 300);
          });
        });
      "))
    ),
    
    tabItems(
      # =========================
      # DASHBOARD
      # =========================
      tabItem(
        tabName = "dashboard",
        h2("Quality Control Dashboard", style = "margin-bottom: 20px; font-weight: 700;"),
        
        fluidRow(
          valueBoxOutput("samplesBox", width = 4),
          valueBoxOutput("meanBox", width = 4),
          valueBoxOutput("rangeBox", width = 4)
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("chart-line"), " X-bar Control Chart"),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            div(class = "chart-container",
                plotlyOutput("xbarPlot", height = "400px")
            )
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("exclamation-triangle"), " X-bar Chart Analysis"),
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            collapsed = FALSE,
            uiOutput("xbarViolations")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("chart-area"), " R Control Chart"),
            status = "info",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            div(class = "chart-container",
                plotlyOutput("rPlot", height = "400px")
            )
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("exclamation-triangle"), " R Chart Analysis"),
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            collapsed = FALSE,
            uiOutput("rViolations")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("calculator"), " Statistical Summary"),
            status = "success",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            verbatimTextOutput("summary")
          )
        )
      ),
      
      # =========================
      # DATA INPUT
      # =========================
      tabItem(
        tabName = "datainput",
        h2("Data Import", style = "margin-bottom: 20px; font-weight: 700;"),
        
        fluidRow(
          box(
            title = tags$span(icon("cloud-upload-alt"), " Upload CSV or Excel File"),
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            fileInput("fileUpload", "Choose File",
                      accept = c(".csv", ".xlsx", ".xls"),
                      buttonLabel = "Browse...",
                      placeholder = "No file selected"),
            checkboxInput("header", "CSV has header row", TRUE),
            helpText(
              icon("info-circle"),
              " File must contain exactly",
              textOutput("obsCountText", inline = TRUE),
              "columns"
            ),
            actionButton("loadFile", "Load File Data",
                         icon = icon("file-import"),
                         class = "btn-primary btn-block",
                         style = "margin-top: 10px;")
          ),
          
          box(
            title = tags$span(icon("clipboard"), " Paste Data"),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            textAreaInput("pasteData",
                          NULL,
                          rows = 8,
                          placeholder = "Paste comma-separated values here...\nExample:\n50.1,50.0,49.8,50.2,50.1\n50.3,50.1,49.7,50.2,50.0"),
            helpText(
              icon("info-circle"),
              textOutput("pasteHelpText", inline = TRUE)
            ),
            actionButton("loadPaste", "Load Pasted Data",
                         icon = icon("clipboard-check"),
                         class = "btn-info btn-block",
                         style = "margin-top: 10px;")
          )
        ),
        
        fluidRow(
          box(
            title = tags$span(icon("eye"), " Preview Uploaded Data"),
            status = "success",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            collapsed = TRUE,
            tableOutput("previewTable")
          )
        )
      ),
      
      # =========================
      # SETTINGS
      # =========================
      tabItem(
        tabName = "settings",
        h2("Configuration", style = "margin-bottom: 20px; font-weight: 700;"),
        
        fluidRow(
          box(
            title = tags$span(icon("sliders-h"), " Sample Size Configuration"),
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            numericInput("obsPerSample",
                         "Observations per sample:",
                         value = 5,
                         min = 2,
                         max = 20,
                         step = 1),
            helpText(
              icon("info-circle"),
              " Select between 2 and 20 observations per sample."
            ),
            helpText(
              icon("exclamation-triangle"),
              " Note: Changing this will clear all existing data.",
              style = "color: #f5576c;"
            ),
            actionButton("applySettings",
                         "Apply Configuration",
                         icon = icon("check-circle"),
                         class = "btn-warning btn-block",
                         style = "margin-top: 15px; font-weight: 600;")
          ),
          
          box(
            title = tags$span(icon("info-circle"), " Current Status"),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            div(style = "padding: 20px;",
                verbatimTextOutput("currentSettings")
            )
          )
        )
      ),
      
      # =========================
      # DATA VIEW
      # =========================
      tabItem(
        tabName = "dataview",
        h2("Data Management", style = "margin-bottom: 20px; font-weight: 700;"),
        
        box(
          title = tags$span(icon("database"), " Sample Data Table"),
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          
          fluidRow(
            column(
              6,
              div(style = "display: flex; gap: 10px;",
                  downloadButton("downloadBtn",
                                 "Download CSV",
                                 class = "btn-info",
                                 icon = icon("download")),
                  actionButton("deleteSelectedBtn",
                               "Delete Selected",
                               icon = icon("trash-alt"),
                               class = "btn-danger")
              )
            ),
            column(
              6,
              div(style = "text-align: right;",
                  actionButton("undoBtn",
                               "Undo Delete",
                               icon = icon("undo-alt"),
                               class = "btn-warning")
              )
            )
          ),
          
          hr(style = "border-color: var(--border-color);"),
          DTOutput("dataTable")
        ),
        
        box(
          title = tags$span(icon("tasks"), " Batch Operations"),
          status = "warning",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          
          fluidRow(
            column(
              4,
              div(style = "padding: 15px; background: var(--bg-box); border-radius: 8px; box-shadow: var(--shadow-sm);",
                  h4(icon("eraser"), " Delete Range", style = "color: #667eea;"),
                  numericInput("deleteFrom", "From row:", value = 1, min = 1),
                  numericInput("deleteTo", "To row:", value = 1, min = 1),
                  actionButton("deleteRangeBtn",
                               "Delete Range",
                               icon = icon("eraser"),
                               class = "btn-warning btn-block")
              )
            ),
            column(
              4,
              div(style = "padding: 15px; background: var(--bg-box); border-radius: 8px; box-shadow: var(--shadow-sm);",
                  h4(icon("arrow-down"), " Delete Last N", style = "color: #667eea;"),
                  numericInput("deleteLastN", "Number of samples:", value = 5, min = 1),
                  actionButton("deleteLastBtn",
                               "Delete Last N",
                               icon = icon("arrow-down"),
                               class = "btn-warning btn-block")
              )
            ),
            column(
              4,
              div(style = "padding: 15px; background: var(--bg-box); border-radius: 8px; box-shadow: var(--shadow-sm);",
                  h4(icon("arrow-up"), " Delete First N", style = "color: #667eea;"),
                  numericInput("deleteFirstN", "Number of samples:", value = 5, min = 1),
                  actionButton("deleteFirstBtn",
                               "Delete First N",
                               icon = icon("arrow-up"),
                               class = "btn-warning btn-block")
              )
            )
          )
        )
      ),
      
      # =========================
      # ABOUT
      # =========================
      tabItem(
        tabName = "about",
        h2("About This Application", style = "margin-bottom: 20px; font-weight: 700;"),
        
        box(
          width = 12,
          div(style = "padding: 20px;",
              h3(icon("chart-line"), " QCC Control Charts Dashboard",
                 style = "color: #667eea; margin-bottom: 20px;"),
              p("A professional Statistical Process Control (SPC) application for quality management and process monitoring.",
                style = "font-size: 16px; line-height: 1.6;"),
              
              hr(style = "border-color: var(--border-color); margin: 30px 0;"),
              
              h4(icon("star"), " Key Features", style = "color: #667eea; margin-bottom: 15px;"),
              tags$ul(style = "font-size: 15px; line-height: 2;",
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Real-time X-bar and R control charts"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Flexible sample sizes (2-20 observations)"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " CSV and Excel file support"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Automated out-of-control detection"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Advanced data management tools"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Interactive visualizations"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Dark mode for comfortable viewing"),
                      tags$li(icon("check-circle", style = "color: #43e97b;"), " Export and reporting capabilities")
              ),
              
              hr(style = "border-color: var(--border-color); margin: 30px 0;"),
              
              h4(icon("code"), " Technology Stack", style = "color: #667eea; margin-bottom: 15px;"),
              p("Built with R, Shiny, shinydashboard, and the qcc package for statistical process control.",
                style = "font-size: 15px;"),
              
              hr(style = "border-color: var(--border-color); margin: 30px 0;"),
              
              div(style = "text-align: center; padding: 20px; background: linear-gradient(135deg, #667eea 0%, #764ba2 100%); border-radius: 12px; color: white;",
                  h4("Ready to start monitoring your quality process?", style = "color: white; margin-bottom: 10px;"),
                  p("Begin by configuring your sample size in Settings, then add your data!", style = "color: rgba(255,255,255,0.9);")
              )
          )
        )
      )
    )
  )
)

# ===============================
# SERVER
# ===============================
server <- function(input, output, session) {
  
  values <- reactiveValues(
    data = NULL,
    pending_data = NULL,
    pending_paste_data = NULL,
    backup = NULL,
    obsPerSample = 5
  )
  
  observe({
    if (is.null(values$data)) {
      m <- matrix(numeric(0), ncol = values$obsPerSample)
      colnames(m) <- paste0("Obs", 1:values$obsPerSample)
      values$data <- m
    }
  })
  
  output$dynamicInputs <- renderUI({
    n <- values$obsPerSample
    lapply(1:n, function(i) {
      numericInput(paste0("obs", i), 
                   paste("Obs", i, ":"), 
                   value = "", 
                   step = 0.1,
                   width = "100%")
    })
  })
  
  output$currentSettings <- renderText({
    paste0(
      "Observations per sample: ", values$obsPerSample, "\n",
      "Total samples: ", nrow(values$data), "\n",
      "Total data points: ", nrow(values$data) * values$obsPerSample
    )
  })
  
  output$obsCountText <- renderText({
    values$obsPerSample
  })
  
  output$pasteHelpText <- renderText({
    paste("Enter", values$obsPerSample, "comma-separated values per line")
  })
  
  observeEvent(input$applySettings, {
    req(input$obsPerSample)
    
    if (input$obsPerSample < 2 || input$obsPerSample > 20) {
      showNotification("Sample size must be between 2 and 20", 
                       type = "error", duration = 3)
      return()
    }
    
    if (nrow(values$data) > 0) {
      showModal(modalDialog(
        title = "Warning: Data will be cleared",
        paste("Changing the number of observations per sample will clear all existing data.",
              "Current data has", nrow(values$data), "samples."),
        tags$br(),
        "Do you want to continue?",
        footer = tagList(
          modalButton("Cancel"),
          actionButton("confirmSettingsChange", "Yes, Clear Data and Apply", 
                       class = "btn-danger")
        )
      ))
    } else {
      values$obsPerSample <- input$obsPerSample
      m <- matrix(numeric(0), ncol = values$obsPerSample)
      colnames(m) <- paste0("Obs", 1:values$obsPerSample)
      values$data <- m
      showNotification(paste("Settings applied:", values$obsPerSample, 
                             "observations per sample"), 
                       type = "message", duration = 3)
    }
  })
  
  observeEvent(input$confirmSettingsChange, {
    values$obsPerSample <- input$obsPerSample
    m <- matrix(numeric(0), ncol = values$obsPerSample)
    colnames(m) <- paste0("Obs", 1:values$obsPerSample)
    values$data <- m
    removeModal()
    showNotification(paste("Settings applied:", values$obsPerSample, 
                           "observations per sample. Data cleared."), 
                     type = "warning", duration = 3)
  })
  
  observeEvent(input$addBtn, {
    obs_values <- sapply(1:values$obsPerSample, function(i) {
      input[[paste0("obs", i)]]
    })
    
    if (any(is.null(obs_values)) || any(is.na(obs_values))) {
      showNotification("Please fill in all observation fields", 
                       type = "error", duration = 3)
      return()
    }
    
    new_row <- matrix(obs_values, nrow = 1)
    colnames(new_row) <- paste0("Obs", 1:values$obsPerSample)
    values$data <- rbind(values$data, new_row)
    showNotification("Sample added successfully!", type = "message", duration = 2)
  })
  
  observeEvent(input$resetBtn, {
    showModal(modalDialog(
      title = "Confirm Clear All Data",
      "Are you sure you want to delete ALL data? This cannot be undone.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmReset", "Yes, Clear All", class = "btn-danger")
      )
    ))
  })
  
  observeEvent(input$confirmReset, {
    m <- matrix(numeric(0), ncol = values$obsPerSample)
    colnames(m) <- paste0("Obs", 1:values$obsPerSample)
    values$data <- m
    removeModal()
    showNotification("All data has been cleared!", type = "warning", duration = 3)
  })
  
  observeEvent(input$loadFile, {
    req(input$fileUpload)
    ext <- tools::file_ext(input$fileUpload$name)
    
    if (ext == "csv") {
      df <- read.csv(input$fileUpload$datapath, header = input$header)
    } else if (ext %in% c("xlsx", "xls")) {
      df <- read_excel(input$fileUpload$datapath)
    } else {
      showNotification("Unsupported file type", type = "error")
      return()
    }
    
    if (ncol(df) != values$obsPerSample) {
      showNotification(paste("Error: File must have exactly", values$obsPerSample, 
                             "columns to match current settings"), 
                       type = "error", duration = 5)
      return()
    }
    
    new_data <- as.matrix(df)
    colnames(new_data) <- paste0("Obs", 1:values$obsPerSample)
    
    showModal(modalDialog(
      title = "Confirm Data Load",
      paste("You are about to add", nrow(new_data), "samples to your dataset."),
      tags$br(),
      tags$br(),
      tags$strong("Choose an option:"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmAppend", "Append to Existing Data", class = "btn-primary"),
        actionButton("confirmReplace", "Replace All Data", class = "btn-warning")
      )
    ))
    
    values$pending_data <- new_data
  })
  
  observeEvent(input$confirmAppend, {
    values$data <- rbind(values$data, values$pending_data)
    removeModal()
    showNotification(paste("Added", nrow(values$pending_data), "samples"), 
                     type = "message", duration = 3)
    values$pending_data <- NULL
  })
  
  observeEvent(input$confirmReplace, {
    values$data <- values$pending_data
    removeModal()
    showNotification(paste("Replaced with", nrow(values$pending_data), "samples"), 
                     type = "warning", duration = 3)
    values$pending_data <- NULL
  })
  
  observeEvent(input$loadPaste, {
    req(input$pasteData)
    lines <- strsplit(input$pasteData, "\n")[[1]]
    lines <- lines[lines != ""]
    
    data_list <- lapply(lines, function(x)
      as.numeric(strsplit(trimws(x), ",")[[1]]))
    
    new_data <- do.call(rbind, data_list)
    
    if (ncol(new_data) != values$obsPerSample) {
      showNotification(paste("Error: Each row must have exactly", 
                             values$obsPerSample, "values"), 
                       type = "error", duration = 5)
      return()
    }
    
    colnames(new_data) <- paste0("Obs", 1:values$obsPerSample)
    
    showModal(modalDialog(
      title = "Confirm Data Load",
      paste("You are about to add", nrow(new_data), "samples to your dataset."),
      tags$br(),
      tags$br(),
      tags$strong("Choose an option:"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmAppendPaste", "Append to Existing Data", class = "btn-primary"),
        actionButton("confirmReplacePaste", "Replace All Data", class = "btn-warning")
      )
    ))
    
    values$pending_paste_data <- new_data
  })
  
  observeEvent(input$confirmAppendPaste, {
    values$data <- rbind(values$data, values$pending_paste_data)
    removeModal()
    showNotification(paste("Added", nrow(values$pending_paste_data), "samples"), 
                     type = "message", duration = 3)
    values$pending_paste_data <- NULL
  })
  
  observeEvent(input$confirmReplacePaste, {
    values$data <- values$pending_paste_data
    removeModal()
    showNotification(paste("Replaced with", nrow(values$pending_paste_data), "samples"), 
                     type = "warning", duration = 3)
    values$pending_paste_data <- NULL
  })
  
  observeEvent(input$deleteSelectedBtn, {
    req(values$data, nrow(values$data) > 0)
    selected_rows <- input$dataTable_rows_selected
    
    if (length(selected_rows) > 0) {
      values$backup <- values$data
      values$data <- values$data[-selected_rows, , drop = FALSE]
      showNotification(paste("Deleted", length(selected_rows), "sample(s)"), 
                       type = "warning", duration = 2)
    } else {
      showNotification("Please select rows to delete by clicking on them", 
                       type = "error", duration = 3)
    }
  })
  
  observeEvent(input$deleteRangeBtn, {
    req(values$data, nrow(values$data) > 0)
    from <- input$deleteFrom
    to <- input$deleteTo
    
    if (from > to) {
      showNotification("'From' must be less than or equal to 'To'", 
                       type = "error", duration = 3)
      return()
    }
    
    if (from < 1 || to > nrow(values$data)) {
      showNotification(paste("Invalid range. Data has", nrow(values$data), "samples"), 
                       type = "error", duration = 3)
      return()
    }
    
    values$backup <- values$data
    rows_to_keep <- setdiff(1:nrow(values$data), from:to)
    values$data <- values$data[rows_to_keep, , drop = FALSE]
    showNotification(paste("Deleted samples", from, "to", to), 
                     type = "warning", duration = 2)
  })
  
  observeEvent(input$deleteLastBtn, {
    req(values$data, nrow(values$data) > 0)
    n <- min(input$deleteLastN, nrow(values$data))
    
    values$backup <- values$data
    if (n >= nrow(values$data)) {
      m <- matrix(numeric(0), ncol = values$obsPerSample)
      colnames(m) <- paste0("Obs", 1:values$obsPerSample)
      values$data <- m
    } else {
      values$data <- values$data[1:(nrow(values$data) - n), , drop = FALSE]
    }
    showNotification(paste("Deleted last", n, "sample(s)"), 
                     type = "warning", duration = 2)
  })
  
  observeEvent(input$deleteFirstBtn, {
    req(values$data, nrow(values$data) > 0)
    n <- min(input$deleteFirstN, nrow(values$data))
    
    values$backup <- values$data
    if (n >= nrow(values$data)) {
      m <- matrix(numeric(0), ncol = values$obsPerSample)
      colnames(m) <- paste0("Obs", 1:values$obsPerSample)
      values$data <- m
    } else {
      values$data <- values$data[(n + 1):nrow(values$data), , drop = FALSE]
    }
    showNotification(paste("Deleted first", n, "sample(s)"), 
                     type = "warning", duration = 2)
  })
  
  observeEvent(input$undoBtn, {
    if (!is.null(values$backup)) {
      values$data <- values$backup
      values$backup <- NULL
      showNotification("Undo successful!", type = "message", duration = 2)
    } else {
      showNotification("Nothing to undo", type = "error", duration = 2)
    }
  })
  
  # ---------------------------------------------------------
  # Reactive QCC objects
  # Explicitly touch values$data / values$obsPerSample first so
  # these reactives are guaranteed to invalidate on ANY data or
  # sample-size change, no matter which output triggers first.
  # ---------------------------------------------------------
  xbar_qcc <- reactive({
    dat <- values$data
    values$obsPerSample # explicit dependency
    req(!is.null(dat), nrow(dat) >= 2)
    qcc(dat, type = "xbar", plot = FALSE)
  })
  
  r_qcc <- reactive({
    dat <- values$data
    values$obsPerSample # explicit dependency
    req(!is.null(dat), nrow(dat) >= 2)
    qcc(dat, type = "R", plot = FALSE)
  })
  
  # ---------------------------------------------------------
  # Build an interactive plotly control chart from a qcc object.
  # Recreates the center line / UCL / LCL / points / out-of-control
  # highlighting that plot.qcc() draws, but with hover tooltips,
  # zoom, pan, and click-to-toggle-trace built in for free.
  # ---------------------------------------------------------
  build_control_chart <- function(chart, stat_label, chart_title, y_axis_title) {
    stats <- chart$statistics
    n <- length(stats)
    center <- chart$center
    ucl <- chart$limits[2]
    lcl <- chart$limits[1]
    
    out_of_control <- stats > ucl | stats < lcl
    
    point_colors <- ifelse(out_of_control, "#f5576c", "#4facfe")
    hover_text <- paste0(
      "Sample ", seq_len(n), "<br>",
      stat_label, ": ", round(stats, 4),
      ifelse(out_of_control, "<br><b>OUT OF CONTROL</b>", "")
    )
    
    plot_ly() %>%
      add_lines(
        x = seq_len(n), y = rep(ucl, n),
        line = list(color = "#f5576c", dash = "dash", width = 1.5),
        name = "UCL", hoverinfo = "text",
        text = paste("UCL:", round(ucl, 4))
      ) %>%
      add_lines(
        x = seq_len(n), y = rep(center, n),
        line = list(color = "#43e97b", dash = "dot", width = 1.5),
        name = "Center", hoverinfo = "text",
        text = paste("Center:", round(center, 4))
      ) %>%
      add_lines(
        x = seq_len(n), y = rep(lcl, n),
        line = list(color = "#f5576c", dash = "dash", width = 1.5),
        name = "LCL", hoverinfo = "text",
        text = paste("LCL:", round(lcl, 4))
      ) %>%
      add_trace(
        x = seq_len(n), y = stats,
        type = "scatter", mode = "lines+markers",
        line = list(color = "#667eea", width = 2),
        marker = list(color = point_colors, size = 9,
                      line = list(color = "#fff", width = 1)),
        text = hover_text, hoverinfo = "text",
        name = stat_label
      ) %>%
      layout(
        title = list(text = chart_title, font = list(size = 16)),
        xaxis = list(title = "Sample", dtick = 1),
        yaxis = list(title = y_axis_title),
        hovermode = "closest",
        legend = list(orientation = "h", y = -0.2),
        margin = list(t = 50)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE)
  }
  
  output$xbarPlot <- renderPlotly({
    validate(
      need(!is.null(values$data) && nrow(values$data) >= 2,
           "Add at least 2 samples to see the X-bar chart.")
    )
    chart <- xbar_qcc()
    build_control_chart(chart, "Mean", "X-bar Control Chart", "Sample Mean")
  })
  
  output$rPlot <- renderPlotly({
    validate(
      need(!is.null(values$data) && nrow(values$data) >= 2,
           "Add at least 2 samples to see the R chart.")
    )
    chart <- r_qcc()
    build_control_chart(chart, "Range", "R Control Chart", "Sample Range")
  })
  
  output$xbarViolations <- renderUI({
    if (nrow(values$data) < 2) {
      return(div(class = "violation-box success-message",
                 tags$p(icon("info-circle"), " Add at least 2 samples to check for violations.", 
                        style = "color: var(--text-secondary); margin: 0;")))
    }
    
    chart <- xbar_qcc()
    stats <- chart$statistics
    ucl <- chart$limits[2]
    lcl <- chart$limits[1]
    
    above_ucl <- which(stats > ucl)
    below_lcl <- which(stats < lcl)
    all_violations <- c(above_ucl, below_lcl)
    
    if (length(all_violations) == 0) {
      return(div(class = "violation-box success-message",
                 tags$h4(icon("check-circle"), " Process is IN CONTROL",
                         style = "color: #43e97b; font-weight: 600; margin: 0 0 10px 0;"),
                 tags$p("No points beyond control limits detected.", style = "margin: 0;")))
    } else {
      violation_list <- tagList()
      
      if (length(above_ucl) > 0) {
        violation_list <- tagList(
          violation_list,
          lapply(above_ucl, function(i) {
            tags$li(paste("Sample", i, ": Mean =", round(stats[i], 4), 
                          "above UCL (", round(ucl, 4), ")"),
                    style = "color: #f5576c; font-weight: 500; margin: 5px 0;")
          })
        )
      }
      
      if (length(below_lcl) > 0) {
        violation_list <- tagList(
          violation_list,
          lapply(below_lcl, function(i) {
            tags$li(paste("Sample", i, ": Mean =", round(stats[i], 4), 
                          "below LCL (", round(lcl, 4), ")"),
                    style = "color: #f5576c; font-weight: 500; margin: 5px 0;")
          })
        )
      }
      
      return(div(class = "violation-box error-message",
                 tags$h4(icon("exclamation-triangle"), " OUT OF CONTROL DETECTED!",
                         style = "color: #f5576c; font-weight: 600; margin: 0 0 15px 0;"),
                 tags$p(paste("Number of violations:", length(all_violations)), 
                        style = "font-weight: 500; margin-bottom: 10px;"),
                 tags$p(strong("Sample(s) beyond control limits:"), style = "margin: 10px 0 5px 0;"),
                 tags$ul(violation_list, style = "margin: 10px 0; padding-left: 20px;"),
                 tags$hr(style = "border-color: rgba(245, 87, 108, 0.2); margin: 20px 0;"),
                 tags$p(strong(icon("lightbulb"), " Recommended Actions:"), 
                        style = "margin: 15px 0 10px 0; color: #667eea;"),
                 tags$ul(style = "margin: 0; padding-left: 20px; line-height: 1.8;",
                         tags$li("Investigate the root cause of variation"),
                         tags$li("Check measurement system and process conditions"),
                         tags$li("Take corrective action if assignable cause is found"),
                         tags$li("Document findings and actions taken"))))
    }
  })
  
  output$rViolations <- renderUI({
    if (nrow(values$data) < 2) {
      return(div(class = "violation-box success-message",
                 tags$p(icon("info-circle"), " Add at least 2 samples to check for violations.", 
                        style = "color: var(--text-secondary); margin: 0;")))
    }
    
    chart <- r_qcc()
    stats <- chart$statistics
    ucl <- chart$limits[2]
    lcl <- chart$limits[1]
    
    above_ucl <- which(stats > ucl)
    below_lcl <- which(stats < lcl)
    all_violations <- c(above_ucl, below_lcl)
    
    if (length(all_violations) == 0) {
      return(div(class = "violation-box success-message",
                 tags$h4(icon("check-circle"), " Process is IN CONTROL",
                         style = "color: #43e97b; font-weight: 600; margin: 0 0 10px 0;"),
                 tags$p("No points beyond control limits detected.", style = "margin: 0;")))
    } else {
      violation_list <- tagList()
      
      if (length(above_ucl) > 0) {
        violation_list <- tagList(
          violation_list,
          lapply(above_ucl, function(i) {
            tags$li(paste("Sample", i, ": Range =", round(stats[i], 4), 
                          "above UCL (", round(ucl, 4), ")"),
                    style = "color: #f5576c; font-weight: 500; margin: 5px 0;")
          })
        )
      }
      
      if (length(below_lcl) > 0) {
        violation_list <- tagList(
          violation_list,
          lapply(below_lcl, function(i) {
            tags$li(paste("Sample", i, ": Range =", round(stats[i], 4), 
                          "below LCL (", round(lcl, 4), ")"),
                    style = "color: #f5576c; font-weight: 500; margin: 5px 0;")
          })
        )
      }
      
      return(div(class = "violation-box error-message",
                 tags$h4(icon("exclamation-triangle"), " OUT OF CONTROL DETECTED!",
                         style = "color: #f5576c; font-weight: 600; margin: 0 0 15px 0;"),
                 tags$p(paste("Number of violations:", length(all_violations)), 
                        style = "font-weight: 500; margin-bottom: 10px;"),
                 tags$p(strong("Sample(s) beyond control limits:"), style = "margin: 10px 0 5px 0;"),
                 tags$ul(violation_list, style = "margin: 10px 0; padding-left: 20px;"),
                 tags$hr(style = "border-color: rgba(245, 87, 108, 0.2); margin: 20px 0;"),
                 tags$p(strong(icon("lightbulb"), " Recommended Actions:"), 
                        style = "margin: 15px 0 10px 0; color: #667eea;"),
                 tags$ul(style = "margin: 0; padding-left: 20px; line-height: 1.8;",
                         tags$li("High range indicates increased process variability"),
                         tags$li("Check for inconsistent raw materials or methods"),
                         tags$li("Verify operator training and equipment calibration"),
                         tags$li("Implement process standardization if needed"))))
    }
  })
  
  output$samplesBox <- renderValueBox({
    valueBox(
      nrow(values$data), 
      "Total Samples",
      icon = icon("database"),
      color = "purple"
    )
  })
  
  output$meanBox <- renderValueBox({
    if (nrow(values$data) < 2)
      valueBox("-", "Process Mean", icon = icon("chart-line"), color = "blue")
    else
      valueBox(round(xbar_qcc()$center, 3), "Process Mean",
               icon = icon("chart-line"), color = "blue")
  })
  
  output$rangeBox <- renderValueBox({
    if (nrow(values$data) < 2)
      valueBox("-", "Average Range", icon = icon("arrows-alt-h"), color = "green")
    else
      valueBox(round(r_qcc()$center, 3), "Average Range",
               icon = icon("arrows-alt-h"), color = "green")
  })
  
  output$summary <- renderText({
    if (nrow(values$data) < 2)
      return("Add at least 2 samples to generate summary.")
    
    x <- xbar_qcc()
    r <- r_qcc()
    
    x_beyond <- sum(x$violations$beyond.limits)
    r_beyond <- sum(r$violations$beyond.limits)
    
    paste(
      "X-BAR CHART\n",
      "Center:", round(x$center, 3), "\n",
      "UCL:", round(x$limits[2], 3), "\n",
      "LCL:", round(x$limits[1], 3), "\n",
      "Out of Control Points:", x_beyond, "\n\n",
      "R CHART\n",
      "Center:", round(r$center, 3), "\n",
      "UCL:", round(r$limits[2], 3), "\n",
      "LCL:", round(r$limits[1], 3), "\n",
      "Out of Control Points:", r_beyond
    )
  })
  
  output$previewTable <- renderTable({
    req(input$fileUpload)
    ext <- tools::file_ext(input$fileUpload$name)
    
    if (ext == "csv") {
      head(read.csv(input$fileUpload$datapath, header = input$header))
    } else {
      head(read_excel(input$fileUpload$datapath))
    }
  })
  
  output$dataTable <- renderDT({
    if (nrow(values$data) == 0) {
      return(datatable(
        data.frame(Message = "No data available. Add samples to begin."), 
        options = list(pageLength = 10, dom = 't'), 
        rownames = FALSE, 
        selection = 'none'
      ))
    }
    
    df <- as.data.frame(values$data)
    df$Sample <- 1:nrow(df)
    df$Mean <- round(rowMeans(values$data), 4)
    df$Range <- round(apply(values$data, 1, function(x) max(x) - min(x)), 4)
    
    if (nrow(values$data) >= 2) {
      x <- xbar_qcc()
      r <- r_qcc()
      
      x_above <- x$statistics > x$limits[2]
      x_below <- x$statistics < x$limits[1]
      r_above <- r$statistics > r$limits[2]
      r_below <- r$statistics < r$limits[1]
      
      df$XbarStatus <- ifelse(x_above | x_below, "OUT OF CONTROL", "OK")
      df$RStatus <- ifelse(r_above | r_below, "OUT OF CONTROL", "OK")
    }
    
    obs_cols <- paste0("Obs", 1:values$obsPerSample)
    status_cols <- if(nrow(values$data) >= 2) c("XbarStatus", "RStatus") else NULL
    df <- df[, c("Sample", obs_cols, "Mean", "Range", status_cols)]
    
    dt <- datatable(
      df, 
      options = list(
        pageLength = 10, 
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel')
      ),
      selection = 'multiple',
      rownames = FALSE,
      class = 'cell-border stripe hover'
    )
    
    if (nrow(values$data) >= 2) {
      dt <- dt %>%
        formatStyle('XbarStatus',
                    backgroundColor = styleEqual(c('OK', 'OUT OF CONTROL'), 
                                                 c('#d4edda', '#f8d7da')),
                    fontWeight = 'bold') %>%
        formatStyle('RStatus',
                    backgroundColor = styleEqual(c('OK', 'OUT OF CONTROL'), 
                                                 c('#d4edda', '#f8d7da')),
                    fontWeight = 'bold')
    }
    
    dt
  })
  
  output$downloadBtn <- downloadHandler(
    filename = function() {
      paste0("qcc_data_", values$obsPerSample, "obs_", 
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(values$data, file, row.names = FALSE)
    }
  )
  
  # -----------------------------------------------------------------
  # KEY FIX: by default, Shiny "suspends" (pauses) any output that
  # lives on a tab (or inside a collapsed box) that isn't currently
  # visible - it simply won't recompute until you look at it again.
  # That's the most common reason control charts *look* non-reactive
  # in a shinydashboard app. Forcing suspendWhenHidden = FALSE makes
  # every one of these outputs recompute the instant the underlying
  # data changes, regardless of which tab/box is open.
  # -----------------------------------------------------------------
  outputOptions(output, "xbarPlot", suspendWhenHidden = FALSE)
  outputOptions(output, "rPlot", suspendWhenHidden = FALSE)
  outputOptions(output, "xbarViolations", suspendWhenHidden = FALSE)
  outputOptions(output, "rViolations", suspendWhenHidden = FALSE)
  outputOptions(output, "samplesBox", suspendWhenHidden = FALSE)
  outputOptions(output, "meanBox", suspendWhenHidden = FALSE)
  outputOptions(output, "rangeBox", suspendWhenHidden = FALSE)
  outputOptions(output, "summary", suspendWhenHidden = FALSE)
  outputOptions(output, "dataTable", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)