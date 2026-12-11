library(shiny)
library(bslib)
library(tidyverse)
library(DT)
library(plotly)

prices_df <- readRDS("data_clean/shiny_enriched_prices.rds")
iapds_df  <- readRDS("data_clean/shiny_iapds_metrics.rds")

# Built-in Bay Area ZIP Code Centroids
bay_area_zips <- tribble(
  ~zip,    ~area_name,       ~z_lat,   ~z_lon,
  "94566", "Pleasanton",     37.6624, -121.8747,
  "94588", "Pleasanton",     37.6889, -121.8837,
  "94568", "Dublin",         37.7022, -121.9358,
  "94582", "San Ramon",      37.7634, -121.9547,
  "94583", "San Ramon",      37.7634, -121.9547,
  "94550", "Livermore",      37.6819, -121.7680,
  "94551", "Livermore",      37.7100, -121.7800,
  "94526", "Danville",       37.8216, -121.9999,
  "94507", "Alamo",          37.8502, -122.0322,
  "94595", "Walnut Creek",   37.8858, -122.0608,
  "94596", "Walnut Creek",   37.9042, -122.0378,
  "94597", "Walnut Creek",   37.9101, -122.0652,
  "94598", "Walnut Creek",   37.9150, -122.0100,
  "94518", "Concord",        37.9535, -122.0255,
  "94519", "Concord",        37.9866, -122.0352,
  "94520", "Concord",        37.9780, -122.0311,
  "94521", "Concord",        37.9550, -121.9700,
  "94546", "Castro Valley",  37.6997, -122.0833,
  "94552", "Castro Valley",  37.7150, -122.0400,
  "94541", "Hayward",        37.6688, -122.0808,
  "94544", "Hayward",        37.6300, -122.0600,
  "94545", "Hayward",        37.6350, -122.1100,
  "94577", "San Leandro",    37.7249, -122.1561,
  "94578", "San Leandro",    37.7050, -122.1300,
  "94536", "Fremont",        37.5650, -121.9850,
  "94538", "Fremont",        37.5485, -121.9886,
  "94539", "Fremont",        37.5250, -121.9300,
  "94587", "Union City",     37.5934, -122.0438,
  "94560", "Newark",         37.5297, -122.0402,
  "94601", "Oakland",        37.7770, -122.2170,
  "94602", "Oakland",        37.7988, -122.2307,
  "94607", "Oakland",        37.8044, -122.2712,
  "94609", "Oakland",        37.8364, -122.2673,
  "94610", "Oakland",        37.8100, -122.2400,
  "94611", "Oakland",        37.8300, -122.2200,
  "94612", "Oakland",        37.8113, -122.2682,
  "94618", "Oakland",        37.8450, -122.2400,
  "94501", "Alameda",        37.7652, -122.2416,
  "94704", "Berkeley",       37.8688, -122.2590,
  "94705", "Berkeley",       37.8610, -122.2450,
  "94801", "Richmond",       37.9358, -122.3477,
  "94102", "San Francisco",  37.7790, -122.4194,
  "94103", "San Francisco",  37.7726, -122.4099,
  "94107", "San Francisco",  37.7621, -122.3971,
  "94109", "San Francisco",  37.7893, -122.4167,
  "94110", "San Francisco",  37.7556, -122.4048,
  "94114", "San Francisco",  37.7580, -122.4350,
  "94115", "San Francisco",  37.7859, -122.4350,
  "94117", "San Francisco",  37.7739, -122.4547,
  "94118", "San Francisco",  37.7828, -122.4600,
  "94122", "San Francisco",  37.7631, -122.4800,
  "94143", "San Francisco",  37.7631, -122.4578,
  "94014", "Daly City",      37.6879, -122.4702,
  "94080", "South SF",       37.6547, -122.4077,
  "94010", "Burlingame",     37.5779, -122.3481,
  "94401", "San Mateo",      37.5630, -122.3255,
  "94063", "Redwood City",   37.4852, -122.2364,
  "94301", "Palo Alto",      37.4419, -122.1430,
  "94040", "Mountain View",  37.3861, -122.0839,
  "94086", "Sunnyvale",      37.3688, -122.0363,
  "95050", "Santa Clara",    37.3541, -121.9552,
  "95112", "San Jose",       37.3382, -121.8863,
  "95128", "San Jose",       37.3150, -121.9400,
  "94901", "San Rafael",     37.9735, -122.5311,
  "94590", "Vallejo",        38.1041, -122.2566
)

calc_driving_miles <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  c_ang <- 2 * asin(pmin(1, sqrt(a)))
  round(3958.8 * c_ang * 1.25, 1)
}

app_theme <- bs_theme(
  version = 5,
  preset = "zephyr",
  primary = "#15803D",    # Rich Forest / Emerald Green
  secondary = "#DB2777",  # Vibrant Rose Pink
  success = "#16A34A",    # Bright Leaf Green
  danger = "#DB2777",     # Deep Rose Pink (for high cost / alert emphasis)
  info = "#EC4899",       # Soft Magenta Pink
  bg = "#FFFBFD",         # Subtle Blush-Tinted White Background
  fg = "#14261C",         # Deep Botanical Charcoal Text
  base_font = font_google("Plus Jakarta Sans"),
  heading_font = font_google("Plus Jakarta Sans"),
  code_font = font_google("JetBrains Mono")
) %>%
  bs_add_rules("
    .navbar { background-color: #FFFFFF !important; border-bottom: 2px solid #FCE7F3; box-shadow: 0 2px 10px rgba(219, 39, 119, 0.06); }
    .navbar .nav-link.active { color: #15803D !important; font-weight: 700; border-bottom: 3px solid #DB2777; }
    .card { border: 1px solid #FCE7F3; border-radius: 14px; box-shadow: 0 4px 16px rgba(20, 83, 45, 0.05); }
    .card-header { background-color: #F0FDF4; border-bottom: 1px solid #DCFCE7; color: #14532D; }
    .bslib-value-box { border-radius: 14px; box-shadow: 0 4px 16px rgba(20, 83, 45, 0.07); }
    .sidebar { background-color: #FFFFFF !important; border-right: 1px solid #FBCFE8; }
    .section-label { font-size: 0.75rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.06em; color: #DB2777; margin-top: 0.4rem; margin-bottom: 0.4rem; }
    .hero-banner { background: linear-gradient(135deg, #14532D 0%, #15803D 52%, #BE185D 100%); color: #FFFFFF; border-radius: 18px; padding: 2.5rem; box-shadow: 0 10px 25px rgba(190, 24, 93, 0.18); }
    .step-badge { display: inline-flex; align-items: center; justify-content: center; width: 32px; height: 32px; border-radius: 50%; background-color: #FCE7F3; color: #BE185D; font-weight: 700; margin-right: 10px; border: 1px solid #F9A8D4; }
    .text-pink { color: #DB2777 !important; }
    .text-green { color: #15803D !important; }
    .bg-pink-header { background-color: #BE185D !important; color: #FFFFFF !important; }
    .bg-green-header { background-color: #15803D !important; color: #FFFFFF !important; }
    .bg-forest-header { background-color: #14532D !important; color: #FFFFFF !important; }
  ")

ui <- page_navbar(
  id = "main_nav",
  title = tags$span(
    icon("hospital", class = "me-2 text-pink"),
    strong("Bay Area Hospital Price & Quality Finder", class = "text-green")
  ),
  theme = app_theme,
  fillable = FALSE,
  
  # =========================================================================
  # TAB 1: LANDING PAGE / OVERVIEW & HOW TO USE
  # =========================================================================
  nav_panel(
    title = "Overview",
    value = "tab_home",
    icon = icon("house"),
    
    div(
      class = "container py-4",
      
      # Hero Section
      div(
        class = "hero-banner mb-4",
        layout_columns(
          col_widths = c(8, 4),
          div(
            span(class = "badge mb-2 px-3 py-2 fw-semibold", style = "background-color: #FCE7F3; color: #9D174D;", "San Francisco Bay Area Healthcare Transparency Project"),
            h1(class = "fw-bold display-6 mb-3", "Decoding Hospital Pricing: Analyzing Negotiated Price Variation Across Bay Area Hospitals"),
            p(class = "lead mb-4", style = "opacity: 0.94;",
              "The exact same MRI, colonoscopy, or blood test can vary by up to 14.4x across Bay Area hospitals—with near-zero difference in clinical quality ratings. Compare real CMS hospital rates, uncover cash-vs.-insurance savings, and evaluate insurer pricing consistency."),
            div(
              class = "d-flex flex-wrap gap-3",
              actionButton(
                "go_to_calc_btn",
                "Open Price Calculator",
                icon = icon("calculator"),
                class = "btn-light btn-lg fw-bold px-4 shadow-sm",
                style = "color: #14532D;"
              ),
              actionButton(
                "go_to_iapds_btn",
                "Explore Disparity Lab (IAPDS)",
                icon = icon("scale-unbalanced"),
                class = "btn-outline-light btn-lg fw-semibold px-4"
              )
            )
          ),
          div(
            class = "d-flex flex-column justify-content-center gap-3 p-3 rounded-4",
            style = "background-color: rgba(255, 255, 255, 0.14); border: 1px solid rgba(252, 231, 243, 0.3);",
            div(
              h3(class = "fw-bold mb-0", "13 Hospitals"),
              tags$small("Major Bay Area acute-care facilities audited")
            ),
            hr(class = "my-1", style = "border-color: rgba(255,255,255,0.28);"),
            div(
              h3(class = "fw-bold mb-0", "8 Procedures"),
              tags$small("Standardized outpatient imaging, GI & lab CPTs")
            ),
            hr(class = "my-1", style = "border-color: rgba(255,255,255,0.28);"),
            div(
              h3(class = "fw-bold mb-0", "r ≈ 0"),
              tags$small("Correlation between hospital price & CMS star ratings")
            )
          )
        )
      ),
      
      # Purpose & About Us Row
      layout_columns(
        col_widths = c(6, 6),
        class = "mb-4",
        
        card(
          card_header(strong(icon("bullseye", class = "me-2 text-pink"), "Purpose of This Tool")),
          card_body(
            p("Federal rules require every U.S. hospital to publish machine-readable files containing their cash discounts and insurance-negotiated rates. However, these files are hundreds of megabytes of complex billing schemas that ordinary patients cannot easily read."),
            p(class = "mb-0",
              "We built this platform to turn raw federal compliance files into an actionable decision tool for ",
              strong("uninsured patients, families on high-deductible health plans, and Bay Area health advocates"),
              "—highlighting not only which hospital costs least, but when paying cash undercuts your own insurance and how consistently hospitals price care across insurers.")
          )
        ),
        
        card(
          card_header(strong(icon("users", class = "me-2 text-pink"), "About the Project & Team")),
          card_body(
            p("Created as a Bay Area data science research showcase initiative focused on healthcare affordability and public data accessibility."),
            tags$ul(
              class = "mb-0",
              tags$li(strong("Who We Are:"), " Data science students passionate about using open civic and healthcare datasets to solve practical consumer problems in our community."),
              tags$li(strong("Why the Bay Area:"), " High living costs and complex hospital network consolidation make shopping for plannable outpatient care critical for East Bay, Peninsula, and San Francisco residents."),
              tags$li(strong("Open Methodology:"), " Built end-to-end in R and R Shiny using official CMS v3.0 standard charge files and CMS Care Compare quality ratings.")
            )
          )
        )
      ),
      
      # How to Use Walkthrough
      card(
        card_header(strong(icon("compass", class = "me-2 text-pink"), "How to Use This Website")),
        card_body(
          layout_columns(
            col_widths = c(4, 4, 4),
            div(
              class = "p-2",
              div(class = "mb-2", span(class = "step-badge", "1"), strong("Configure Your Search")),
              p(class = "text-muted small mb-0",
                "Head to the ", strong("Find Lowest Cost"), " tab, pick your medical procedure, payment method (Self-Pay Cash or In-Network Insurance), starting ZIP code, and maximum driving distance—or select 'No distance limit'.")
            ),
            div(
              class = "p-2",
              div(class = "mb-2", span(class = "step-badge", "2"), strong("Calculate & Spot Arbitrage")),
              p(class = "text-muted small mb-0",
                "Click ", strong("Calculate Lowest Cost"), " to rank Bay Area hospitals by estimated out-of-pocket cost. If you have insurance, our tool automatically alerts you whenever a hospital's self-pay cash price is cheaper than your insured rate.")
            ),
            div(
              class = "p-2",
              div(class = "mb-2", span(class = "step-badge", "3"), strong("Inspect Disparity & Quality")),
              p(class = "text-muted small mb-0",
                "Explore the ", strong("Disparity Lab (IAPDS)"), " and ", strong("Price vs. Quality"), " tabs to see how unevenly hospitals price identical procedures across insurers and verify CMS quality star ratings before scheduling.")
            )
          )
        )
      )
    )
  ),
  
  # =========================================================================
  # TAB 2: INTERACTIVE PATIENT PRICE & ARBITRAGE FINDER
  # =========================================================================
  nav_panel(
    title = "Find Lowest Cost",
    value = "tab_calculator",
    icon = icon("magnifying-glass-dollar"),
    
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 350,
        open = "always",
        
        div(class = "section-label", "Step 1 · Procedure & Patient"),
        selectInput(
          "procedure",
          "Medical Procedure (CPT Code)",
          choices = c(
            "Select a procedure..." = "",
            setNames(
              unique(prices_df$cpt_code),
              unique(paste0(prices_df$procedure_name, " (", prices_df$cpt_code, ")"))
            )
          ),
          selected = ""
        ),
        radioButtons(
          "patient_type",
          "Patient Age Group",
          choices = c("All Patients", "Adult", "Pediatric"),
          selected = "All Patients",
          inline = TRUE
        ),
        
        hr(class = "my-2", style = "border-color: #FBCFE8;"),
        div(class = "section-label", "Step 2 · Payment & Insurance"),
        selectInput(
          "payment_method",
          "How Will You Pay?",
          choices = c(
            "Select payment method..." = "",
            "Self-Pay / Cash (Uninsured)",
            "Insurance (In-Network)",
            "Gross Chargemaster (List Price)"
          ),
          selected = ""
        ),
        
        conditionalPanel(
          condition = "input.payment_method == 'Insurance (In-Network)'",
          selectInput(
            "payer_group",
            "Insurance Carrier",
            choices = c(
              "Select your insurance carrier..." = "",
              sort(setdiff(unique(prices_df$payer_group), c("Uninsured / Self-Pay", "Uninsured / List Price")))
            ),
            selected = ""
          ),
          uiOutput("plan_selector_ui"),
          div(
            class = "p-2 mt-2 rounded-3",
            style = "background-color: #FDF2F8; border: 1px solid #FBCFE8;",
            tags$small(strong("Personal Out-of-Pocket Estimator"), class = "d-block mb-1 text-pink"),
            numericInput("deductible", "Remaining Deductible ($)", value = 1500, min = 0, max = 20000, step = 100),
            sliderInput("coinsurance", "Coinsurance After Deductible", min = 0, max = 50, value = 20, step = 5, post = "%")
          )
        ),
        
        hr(class = "my-2", style = "border-color: #FBCFE8;"),
        div(class = "section-label", "Step 3 · Location & Quality"),
        checkboxInput(
          "unlimited_drive",
          strong("No distance limit — show best hospital anywhere in the Bay Area"),
          value = FALSE
        ),
        conditionalPanel(
          condition = "!input.unlimited_drive",
          textInput("user_zip", "Your Starting ZIP Code", value = "", placeholder = "e.g., 94588, 94612, 94107"),
          sliderInput(
            "max_miles",
            "Maximum Driving Distance (miles)",
            min = 5, max = 60, value = 25, step = 5, post = " mi"
          )
        ),
        selectInput(
          "min_stars",
          "Minimum CMS Star Rating",
          choices = c("Any Rating" = 0, "3+ Stars" = 3, "4+ Stars" = 4, "5 Stars Only" = 5),
          selected = 0
        ),
        
        hr(class = "my-3", style = "border-color: #FBCFE8;"),
        actionButton(
          "calculate_btn",
          "Calculate Lowest Cost",
          icon = icon("calculator"),
          class = "btn-primary btn-lg w-100 fw-bold shadow-sm"
        )
      ),
      
      div(
        class = "container-fluid py-2",
        uiOutput("main_results_ui")
      )
    )
  ),
  
  # =========================================================================
  # TAB 3: DISPARITY & CONSISTENCY LAB (IAPDS)
  # =========================================================================
  nav_panel(
    title = "Disparity Lab (IAPDS)",
    value = "tab_iapds",
    icon = icon("scale-unbalanced"),
    
    div(
      class = "container py-3",
      
      card(
        class = "mb-4",
        card_body(
          h4(class = "fw-bold mb-1 text-green", "Insurance-Adjusted Price Disparity Score (IAPDS)"),
          p(class = "text-muted mb-2",
            "Two hospitals can have similar average prices while treating insurers completely differently. Our composite IAPDS (0–100) combines within-hospital insurer price dispersion (CV), cross-hospital relative markup, and CMS quality alignment."),
          div(
            class = "d-flex align-items-center gap-3",
            strong("Select Procedure to Inspect:", class = "text-pink"),
            selectInput(
              "iapds_cpt",
              label = NULL,
              choices = setNames(unique(iapds_df$cpt_code), unique(paste0(iapds_df$procedure_name, " (", iapds_df$cpt_code, ")"))),
              width = "340px"
            )
          )
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(strong("Hospital IAPDS Ranking (0 = Consistent Green, 100 = High Disparity Pink)")),
          card_body(plotlyOutput("iapds_bar_plot", height = "420px"))
        ),
        card(
          card_header(strong("Within-Hospital Insurer Price Spread (Min Green vs. Max Pink)")),
          card_body(plotlyOutput("insurer_spread_plot", height = "420px"))
        )
      ),
      
      card(
        class = "mt-4",
        card_header(strong("IAPDS & Pricing Consistency Breakdown Table")),
        card_body(DTOutput("iapds_table"))
      )
    )
  ),
  
  # =========================================================================
  # TAB 4: PRICE VS QUALITY & SYSTEM BENCHMARKS
  # =========================================================================
  nav_panel(
    title = "Price vs. Quality",
    value = "tab_quality",
    icon = icon("chart-line"),
    
    div(
      class = "container py-3",
      
      card(
        class = "mb-4",
        card_body(
          h4(class = "fw-bold mb-1 text-green", "Key Finding: Higher Hospital Prices Do Not Buy Higher Quality"),
          p(class = "text-muted mb-0",
            "Across 13 Bay Area hospitals, cash prices vary dramatically for identical outpatient procedures—yet correlation with CMS Care Compare Star Ratings is statistically near zero.")
        )
      ),
      
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header(
            div(
              class = "d-flex justify-content-between align-items-center",
              strong("Cash Price vs. CMS Star Rating"),
              selectInput(
                "insight_cpt",
                label = NULL,
                choices = setNames(unique(prices_df$cpt_code), unique(prices_df$procedure_name)),
                width = "240px"
              )
            )
          ),
          card_body(plotlyOutput("quality_scatter_plot", height = "400px"))
        ),
        card(
          card_header(strong("Median Cash Price by Health System")),
          card_body(plotlyOutput("system_bar_plot", height = "400px"))
        )
      )
    )
  ),
  
  # =========================================================================
  # TAB 5: PATIENT BILLING & ARBITRAGE GUIDE
  # =========================================================================
  nav_panel(
    title = "Patient Billing Guide",
    value = "tab_guide",
    icon = icon("book-medical"),
    
    div(
      class = "container py-3",
      h3(class = "fw-bold mb-3 text-green", "How to Use Hospital Price Data to Lower Your Bill"),
      
      layout_columns(
        col_widths = c(4, 4, 4),
        card(
          card_header(class = "bg-green-header fw-bold", "1. Cash-vs.-Insurance Arbitrage"),
          card_body(
            p("If you have a high-deductible plan you haven't met yet, you pay ", strong("100% of your insurer's negotiated rate"), ". At several Bay Area hospitals, the ", strong("Self-Pay Cash Price"), " is lower than the insured rate."),
            p(class = "text-pink small mb-0", strong("Important Caveat: "), "Cash payments typically do NOT count toward your annual deductible or out-of-pocket maximum. Always verify with your insurer before opting out of insurance.")
          )
        ),
        card(
          card_header(class = "bg-pink-header fw-bold", "2. Shopping In-Network Hospitals"),
          card_body(
            p("Even within the exact same insurance carrier, negotiated rates vary dramatically across Bay Area hospitals for identical outpatient scans and procedures."),
            p(class = "text-muted small mb-0", "Choosing a lower-rate in-network hospital keeps your spending counting toward your deductible while saving thousands out-of-pocket.")
          )
        ),
        card(
          card_header(class = "bg-forest-header fw-bold", "3. California Financial Aid"),
          card_body(
            p("Under ", strong("California's Hospital Fair Pricing Act"), ", uninsured and high-cost patients earning up to 400% of the Federal Poverty Level qualify for free or discounted hospital care."),
            p(class = "text-muted small mb-0", "Always request a written Good Faith Estimate and ask the hospital's financial counselor about charity care eligibility.")
          )
        )
      )
    )
  ),
  
  # =========================================================================
  # TAB 6: RESEARCH GAPS, LIMITATIONS & FUTURE ROADMAP
  # =========================================================================
  nav_panel(
    title = "Methodology & Limitations",
    value = "tab_limitations",
    icon = icon("database"),
    
    div(
      class = "container py-3",
      
      card(
        class = "mb-4",
        card_header(strong(icon("microscope", class = "me-2 text-pink"), "Gaps in Prior Tools & Research — And How Our Project Expands Beyond Them")),
        card_body(
          p("Existing commercial trackers (such as Turquoise Health, Hospital Ledger, FAIR Health Consumer, and Healthcare Bluebook) as well as regional consumer reports and academic studies establish that wide price variation exists—but leave critical practical and analytical gaps for local patients:"),
          layout_columns(
            col_widths = c(6, 6),
            tags$ul(
              class = "mb-0",
              tags$li(strong("No Cash-vs.-Insurance Arbitrage Detection:"), " Existing tools display cash and negotiated rates separately without flagging when self-pay cash undercuts a high-deductible patient's own negotiated insurance rate."),
              tags$li(strong("Missing Pricing Consistency Metrics:"), " Prior research focuses on average price levels rather than measuring how inconsistently an individual hospital prices identical care across insurers (which we quantify via our composite IAPDS score).")
            ),
            tags$ul(
              class = "mb-0",
              tags$li(strong("Apples-to-Oranges Billing Artifacts:"), " Raw file aggregators frequently mix modifier-26 radiologist reading fees, $1.00 non-dollar placeholders, and inpatient per-diem caps into outpatient searches—which our R cleaning pipeline explicitly isolates and removes."),
              tags$li(strong("Siloed Cost vs. Quality Views:"), " Most consumer lookup tools omit clinical quality ratings or require employer logins, whereas our open Bay Area platform integrates CMS Care Compare Star Ratings and custom ZIP-code travel radius filtering in one place.")
            )
          )
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(strong(icon("triangle-exclamation", class = "me-2 text-pink"), "Current Data & Methodological Limitations")),
          card_body(
            tags$ul(
              class = "mb-0",
              tags$li(strong("Static Snapshots & Update Lag:"), " Hospital Machine-Readable Files are updated periodically (typically quarterly or annually) rather than in real time, meaning posted charges may lag recent contract renegotiations."),
              tags$li(strong("Facility vs. Professional Physician Fees:"), " Published standard charges reflect hospital facility fees and may exclude separate professional bills from independent radiologists, anesthesiologists, or endoscopists."),
              tags$li(strong("Insurance Benefit Design & Deductible Caveats:"), " Negotiated rates reflect contracted allowed amounts—not flat copays—and paying cash outside insurance generally does not count toward annual deductibles or out-of-pocket maximums."),
              tags$li(strong("Incomplete Hospital Reporting & Pediatric Ratings:"), " Some facilities omit flat dollar rates on percentage-based contracts or do not perform all 8 CPT codes, and pediatric specialty hospitals (UCSF Benioff Children's Oakland) are unrated in CMS's adult star system.")
            )
          )
        ),
        card(
          card_header(strong(icon("rocket", class = "me-2 text-green"), "Future Roadmap & Planned Improvements")),
          card_body(
            tags$ul(
              class = "mb-0",
              tags$li(strong("Automated Quarterly MRF Scraper:"), " Build a scheduled R/GitHub Actions pipeline to automatically fetch updated hospital cms-hpt.txt files and refresh prices quarterly."),
              tags$li(strong("Bundled Episode Cost Modeling:"), " Link separate professional reading/anesthesia CPT fees (modifier 26) with hospital facility charges to display total end-to-end episode estimates."),
              tags$li(strong("Live Insurer Network Verification & Routing:"), " Integrate health-plan provider directory APIs to verify active in-network status per plan and replace straight-line road approximations with live traffic routing."),
              tags$li(strong("Expanded Procedure & Ambulatory Surgery Center (ASC) Coverage:"), " Expand beyond acute-care hospitals to include freestanding Bay Area imaging and surgery centers, which often offer substantially lower outpatient rates.")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$go_to_calc_btn, {
    nav_select("main_nav", "tab_calculator")
  })
  
  observeEvent(input$go_to_iapds_btn, {
    nav_select("main_nav", "tab_iapds")
  })
  
  output$plan_selector_ui <- renderUI({
    req(input$payment_method == "Insurance (In-Network)", input$payer_group != "")
    
    avail_plans <- prices_df %>%
      filter(
        payment_method == "Insurance (In-Network)",
        payer_group == input$payer_group
      ) %>%
      pull(plan_label) %>%
      unique() %>%
      sort()
    
    selectInput(
      "plan_label",
      "Specific Plan",
      choices = c("All Plans (Lowest Available Rate)" = "ALL", avail_plans),
      selected = "ALL"
    )
  })
  
  calc_results <- eventReactive(input$calculate_btn, {
    validate(
      need(input$procedure != "", "Please select a medical procedure in Step 1."),
      need(input$payment_method != "", "Please select a payment method in Step 2.")
    )
    
    if (input$payment_method == "Insurance (In-Network)") {
      validate(need(input$payer_group != "", "Please select your insurance carrier in Step 2."))
    }
    
    zip_info <- NULL
    if (!isTRUE(input$unlimited_drive)) {
      clean_zip <- substr(trimws(input$user_zip), 1, 5)
      validate(need(grepl("^[0-9]{5}$", clean_zip), "Please enter a valid 5-digit Bay Area ZIP code (or check 'No distance limit')."))
      
      zip_match <- bay_area_zips %>% filter(zip == clean_zip)
      validate(need(nrow(zip_match) > 0, paste0("ZIP code '", clean_zip, "' was not recognized as a Bay Area ZIP. Try a Bay Area ZIP (e.g., 94588, 94612, 94107) or check 'No distance limit'.")))
      zip_info <- zip_match[1, ]
    }
    
    min_star_num <- as.numeric(input$min_stars)
    
    df <- prices_df %>%
      filter(
        cpt_code == input$procedure,
        payment_method == input$payment_method,
        is.na(cms_star_rating) | cms_star_rating >= min_star_num
      )
    
    if (input$patient_type == "Pediatric") {
      df <- df %>% filter(patient_group %in% c("Pediatric", "Pediatric Only", "Both (Adult & Pediatric)"))
    } else if (input$patient_type == "Adult") {
      df <- df %>% filter(patient_group %in% c("Adult", "Both (Adult & Pediatric)"))
    }
    
    if (input$payment_method == "Insurance (In-Network)") {
      df <- df %>% filter(payer_group == input$payer_group)
      if (!is.null(input$plan_label) && input$plan_label != "ALL") {
        df <- df %>% filter(plan_label == input$plan_label)
      }
    }
    
    if (!is.null(zip_info)) {
      df <- df %>%
        mutate(est_miles = calc_driving_miles(zip_info$z_lat, zip_info$z_lon, lat, lon)) %>%
        filter(est_miles <= input$max_miles)
    } else {
      df <- df %>% mutate(est_miles = NA_real_)
    }
    
    validate(need(nrow(df) > 0, "No hospitals matched your exact criteria. Try increasing your maximum driving distance, lowering the minimum star rating, or selecting 'All Plans'."))
    
    summarized <- df %>%
      group_by(hospital_display, health_system, city, est_miles, star_label, patient_group) %>%
      summarise(
        allowed_price   = min(effective_price, na.rm = TRUE),
        cash_benchmark  = suppressWarnings(min(hospital_cash_price, na.rm = TRUE)),
        rate_basis      = first(rate_basis[which.min(effective_price)]),
        matched_plans   = paste(unique(plan_label), collapse = "; "),
        .groups = "drop"
      ) %>%
      mutate(cash_benchmark = if_else(is.infinite(cash_benchmark), NA_real_, cash_benchmark))
    
    if (input$payment_method == "Insurance (In-Network)") {
      ded   <- coalesce(input$deductible, 0)
      coins <- coalesce(input$coinsurance, 0) / 100
      summarized <- summarized %>%
        mutate(
          patient_oop = pmin(allowed_price, ded) + pmax(0, allowed_price - ded) * coins,
          cash_arbitrage_diff = patient_oop - cash_benchmark,
          cash_beats_ins = !is.na(cash_benchmark) & cash_benchmark < patient_oop,
          arbitrage_status = case_when(
            is.na(cash_benchmark) ~ "No Cash Price Listed",
            cash_beats_ins ~ paste0("Yes — Cash Saves ", scales::dollar(cash_arbitrage_diff, accuracy = 1)),
            TRUE ~ "No — Insurance is Cheaper"
          )
        )
    } else {
      summarized <- summarized %>%
        mutate(
          patient_oop = allowed_price,
          cash_arbitrage_diff = NA_real_,
          cash_beats_ins = FALSE,
          arbitrage_status = "N/A (Viewing Non-Insurance Price)"
        )
    }
    
    ranked <- summarized %>%
      arrange(patient_oop, est_miles) %>%
      mutate(
        rank = row_number(),
        savings_vs_max = max(patient_oop) - patient_oop
      )
    
    list(
      data = ranked,
      payment_method = input$payment_method,
      unlimited_drive = isTRUE(input$unlimited_drive),
      zip_info = zip_info
    )
  })
  
  output$main_results_ui <- renderUI({
    if (input$calculate_btn == 0) {
      return(
        card(
          class = "text-center p-5 mt-3",
          card_body(
            icon("hand-pointer", class = "fa-3x text-pink mb-3"),
            h3(class = "fw-bold text-green", "Ready to Compare Bay Area Hospital Prices"),
            p(class = "text-muted mx-auto", style = "max-width: 560px;",
              "Choose your procedure, payment method, and starting ZIP code (or check 'No distance limit') in the sidebar on the left, then click ",
              strong("Calculate Lowest Cost", class = "text-green"), " to find the best hospital option."),
            div(
              class = "d-flex justify-content-center gap-4 mt-4 text-muted small",
              span(icon("hospital", class = "me-1 text-pink"), "13 Bay Area Hospitals"),
              span(icon("file-medical", class = "me-1 text-green"), "8 Standardized CPT Codes"),
              span(icon("star", class = "me-1 text-pink"), "CMS Quality + Cash Arbitrage")
            )
          )
        )
      )
    }
    
    res <- calc_results()
    df  <- res$data
    
    arbitrage_hits <- df %>% filter(cash_beats_ins) %>% arrange(cash_benchmark)
    
    arbitrage_banner <- if (res$payment_method == "Insurance (In-Network)" && nrow(arbitrage_hits) > 0) {
      best_cash <- arbitrage_hits[1, ]
      div(
        class = "alert shadow-sm rounded-3 mb-3",
        style = "background-color: #FDF2F8; border: 1px solid #F472B6; color: #831843;",
        role = "alert",
        div(
          class = "d-flex align-items-start gap-2",
          icon("lightbulb", class = "fa-lg mt-1 text-pink"),
          div(
            strong("Cash-vs.-Insurance Arbitrage Alert: Self-Pay Cash is Cheaper!"),
            p(class = "mb-1 small",
              sprintf("At %s, the Self-Pay Discounted Cash Price (%s) is %s lower than your estimated insurance out-of-pocket cost (%s).",
                      best_cash$hospital_display,
                      scales::dollar(best_cash$cash_benchmark, accuracy = 1),
                      scales::dollar(best_cash$cash_arbitrage_diff, accuracy = 1),
                      scales::dollar(best_cash$patient_oop, accuracy = 1))),
            tags$small(
              strong("Important Caveat: "),
              "Paying cash outside your insurance typically does NOT count toward your annual deductible or out-of-pocket maximum. Confirm with your insurer and hospital billing office before deciding."
            )
          )
        )
      )
    } else {
      NULL
    }
    
    dist_subtitle <- if (res$unlimited_drive) {
      paste0(df$hospital_display[1], " · All Bay Area (No distance limit)")
    } else {
      paste0(df$hospital_display[1], " · ", df$est_miles[1], " mi from ", res$zip_info$area_name)
    }
    
    ratio_txt <- if (nrow(df) < 2 || min(df$allowed_price) <= 0) {
      "1 hospital matched"
    } else {
      paste0(round(max(df$allowed_price) / min(df$allowed_price), 1), "x hospital rate spread")
    }
    
    tagList(
      arbitrage_banner,
      
      layout_columns(
        fill = FALSE,
        value_box(
          title = "Lowest Estimated Cost",
          value = scales::dollar(df$patient_oop[1], accuracy = 1),
          p(class = "mb-0 small", dist_subtitle),
          showcase = icon("circle-check", class = "fa-2x"),
          theme = "success"
        ),
        value_box(
          title = "Highest Estimated Cost",
          value = scales::dollar(max(df$patient_oop), accuracy = 1),
          p(class = "mb-0 small", df$hospital_display[nrow(df)]),
          showcase = icon("triangle-exclamation", class = "fa-2x"),
          theme = "danger"
        ),
        value_box(
          title = "Potential Patient Savings",
          value = scales::dollar(max(df$patient_oop) - min(df$patient_oop), accuracy = 1),
          p(class = "mb-0 small", ratio_txt),
          showcase = icon("piggy-bank", class = "fa-2x"),
          theme = "primary"
        )
      ),
      
      navset_card_underline(
        title = strong("Hospital Cost, Quality & Arbitrage Comparison"),
        
        nav_panel(
          title = "Visual Price Ranking",
          icon = icon("chart-bar"),
          card_body(
            plotlyOutput("price_bar_chart", height = "470px")
          )
        ),
        
        nav_panel(
          title = "Full Comparison Table",
          icon = icon("table"),
          card_body(
            div(
              class = "d-flex justify-content-between align-items-center mb-2",
              span(class = "text-muted small", "Compare out-of-pocket estimates, self-pay cash benchmarks, and CMS star ratings."),
              downloadButton("download_filtered", "Download CSV", class = "btn-sm btn-outline-primary")
            ),
            DTOutput("hospital_table")
          )
        )
      )
    )
  })
  
  output$price_bar_chart <- renderPlotly({
    res <- calc_results()
    df  <- res$data
    
    # Green-to-Pink palette mapped to CMS Star Ratings
    star_colors <- c(
      "5 / 5 Stars" = "#15803D",                   # Deep Emerald Green
      "4 / 5 Stars" = "#4ADE80",                   # Fresh Mint Green
      "3 / 5 Stars" = "#F472B6",                   # Soft Rose Pink
      "2 / 5 Stars" = "#BE185D",                   # Deep Berry Pink
      "Pediatric Specialty (Unrated)" = "#C026D3"  # Orchid Pink
    )
    
    p <- ggplot(df, aes(
      x = reorder(hospital_display, -patient_oop),
      y = patient_oop,
      fill = star_label,
      text = paste0(
        "<b>", hospital_display, "</b><br>",
        "System: ", health_system, "<br>",
        if_else(is.na(est_miles), "", paste0("Distance: ", est_miles, " mi<br>")),
        "CMS Rating: ", star_label, "<br>",
        "Est. Out-of-Pocket: ", scales::dollar(patient_oop, accuracy = 1), "<br>",
        "Hospital Rate: ", scales::dollar(allowed_price, accuracy = 1), "<br>",
        if_else(is.na(cash_benchmark), "", paste0("Hospital Cash Price: ", scales::dollar(cash_benchmark, accuracy = 1), "<br>")),
        "Savings vs Highest: ", scales::dollar(savings_vs_max, accuracy = 1)
      )
    )) +
      geom_col(width = 0.72) +
      coord_flip() +
      scale_fill_manual(values = star_colors) +
      scale_y_continuous(labels = scales::dollar_format(), expand = expansion(mult = c(0, 0.08))) +
      labs(x = NULL, y = "Estimated Patient Out-of-Pocket Cost ($)", fill = "CMS Quality") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.major.y = element_blank(), legend.position = "bottom")
    
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.18, x = 0))
  })
  
  output$hospital_table <- renderDT({
    res <- calc_results()
    df  <- res$data %>%
      transmute(
        Rank = rank,
        Hospital = hospital_display,
        System = health_system,
        Distance = if_else(is.na(est_miles), "Any (Unlimited)", paste0(est_miles, " mi")),
        `CMS Quality` = star_label,
        `Est. Out-of-Pocket` = patient_oop,
        `Hospital Rate` = allowed_price,
        `Self-Pay Cash Price` = cash_benchmark,
        `Cash Beats Insurance?` = arbitrage_status,
        `Savings vs. Highest` = savings_vs_max
      )
    
    datatable(df, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "ftp")) %>%
      formatCurrency(c("Est. Out-of-Pocket", "Hospital Rate", "Self-Pay Cash Price", "Savings vs. Highest"), digits = 0)
  })
  
  output$download_filtered <- downloadHandler(
    filename = function() paste0("bay_area_hospital_comparison_", Sys.Date(), ".csv"),
    content = function(file) write_csv(calc_results()$data, file)
  )
  
  # =========================================================================
  # TAB 3: IAPDS & PRICING CONSISTENCY LAB (GREEN TO PINK)
  # =========================================================================
  output$iapds_bar_plot <- renderPlotly({
    req(input$iapds_cpt)
    sub_df <- iapds_df %>% filter(cpt_code == input$iapds_cpt)
    
    p <- ggplot(sub_df, aes(
      x = reorder(hospital_display, iapds_score),
      y = iapds_score,
      fill = iapds_score,
      text = paste0(
        "<b>", hospital_display, "</b><br>",
        "IAPDS Score: ", iapds_score, " / 100<br>",
        "Insurer CV: ", round(within_hosp_cv * 100, 1), "%<br>",
        "Max/Min Insurer Ratio: ", ins_max_min_ratio, "x<br>",
        "Plans Analyzed: ", n_plans_quoted
      )
    )) +
      geom_col(width = 0.7) +
      coord_flip() +
      scale_fill_gradient(low = "#16A34A", high = "#DB2777") +
      scale_y_continuous(limits = c(0, 105)) +
      labs(x = NULL, y = "IAPDS Disparity Score (0–100)", fill = "IAPDS") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.major.y = element_blank(), legend.position = "none")
    
    ggplotly(p, tooltip = "text")
  })
  
  output$insurer_spread_plot <- renderPlotly({
    req(input$iapds_cpt)
    sub_df <- iapds_df %>% filter(cpt_code == input$iapds_cpt)
    
    p <- ggplot(sub_df, aes(y = reorder(hospital_display, median_ins_rate))) +
      geom_segment(aes(x = min_ins_rate, xend = max_ins_rate, yend = hospital_display), color = "#F9A8D4", linewidth = 2.2) +
      geom_point(aes(x = min_ins_rate, text = paste0(hospital_display, "<br>Lowest Plan: ", scales::dollar(min_ins_rate))), color = "#16A34A", size = 3.5) +
      geom_point(aes(x = median_ins_rate, text = paste0(hospital_display, "<br>Median Plan: ", scales::dollar(median_ins_rate))), color = "#15803D", size = 3.5) +
      geom_point(aes(x = max_ins_rate, text = paste0(hospital_display, "<br>Highest Plan: ", scales::dollar(max_ins_rate))), color = "#DB2777", size = 3.5) +
      scale_x_continuous(labels = scales::dollar_format()) +
      labs(x = "Negotiated Rate Range Across Plans ($)", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iapds_table <- renderDT({
    req(input$iapds_cpt)
    sub_df <- iapds_df %>%
      filter(cpt_code == input$iapds_cpt) %>%
      arrange(desc(iapds_score)) %>%
      transmute(
        Hospital = hospital_display,
        System = health_system,
        `CMS Quality` = star_label,
        `Plans Quoted` = n_plans_quoted,
        `Min Plan Rate` = min_ins_rate,
        `Median Plan Rate` = median_ins_rate,
        `Max Plan Rate` = max_ins_rate,
        `Insurer Max/Min Ratio` = paste0(ins_max_min_ratio, "x"),
        `Within-Hospital CV` = paste0(round(within_hosp_cv * 100, 1), "%"),
        `IAPDS Score (0-100)` = iapds_score
      )
    
    datatable(sub_df, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "ftp")) %>%
      formatCurrency(c("Min Plan Rate", "Median Plan Rate", "Max Plan Rate"), digits = 0)
  })
  
  # =========================================================================
  # TAB 4: PRICE VS QUALITY & SYSTEM BENCHMARKS (GREEN & PINK)
  # =========================================================================
  output$quality_scatter_plot <- renderPlotly({
    req(input$insight_cpt)
    
    scatter_df <- prices_df %>%
      filter(
        cpt_code == input$insight_cpt,
        payment_method == "Self-Pay / Cash (Uninsured)",
        !is.na(cms_star_rating)
      ) %>%
      group_by(hospital_display, health_system, cms_star_rating) %>%
      summarise(cash_price = median(effective_price, na.rm = TRUE), .groups = "drop")
    
    green_pink_palette <- c(
      "#15803D", "#DB2777", "#16A34A", "#EC4899", "#14532D",
      "#BE185D", "#22C55E", "#F472B6", "#4D7C0F", "#9D174D"
    )
    
    p <- ggplot(scatter_df, aes(
      x = cms_star_rating,
      y = cash_price,
      color = health_system,
      text = paste0(
        "<b>", hospital_display, "</b><br>",
        "System: ", health_system, "<br>",
        "CMS Rating: ", cms_star_rating, " / 5 Stars<br>",
        "Cash Price: ", scales::dollar(cash_price, accuracy = 1)
      )
    )) +
      geom_jitter(width = 0.08, height = 0, size = 4, alpha = 0.9) +
      scale_color_manual(values = green_pink_palette) +
      scale_x_continuous(breaks = 2:5, limits = c(1.7, 5.3)) +
      scale_y_continuous(labels = scales::dollar_format()) +
      labs(x = "CMS Care Compare Star Rating (1–5 Stars)", y = "Self-Pay Cash Price ($)", color = "Health System") +
      theme_minimal(base_size = 13)
    
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.25, x = 0))
  })
  
  output$system_bar_plot <- renderPlotly({
    req(input$insight_cpt)
    
    sys_df <- prices_df %>%
      filter(
        cpt_code == input$insight_cpt,
        payment_method == "Self-Pay / Cash (Uninsured)"
      ) %>%
      group_by(health_system) %>%
      summarise(median_cash = median(effective_price, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(sys_df, aes(
      x = reorder(health_system, median_cash),
      y = median_cash,
      text = paste0("<b>", health_system, "</b><br>Median Cash: ", scales::dollar(median_cash, accuracy = 1))
    )) +
      geom_col(fill = "#DB2777", width = 0.68) +
      coord_flip() +
      scale_y_continuous(labels = scales::dollar_format(), expand = expansion(mult = c(0, 0.1))) +
      labs(x = NULL, y = "Median Cash Price ($)") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui, server)