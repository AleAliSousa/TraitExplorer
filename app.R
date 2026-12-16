# TraitExplorer
# Shiny interface for exploring the Evo-Trait-Data repository,
# with first-class specimen tracking, comparative trait search, region and
# structure-profile comparison within a species, and cross-source trait reconciliation.
#
# Public data is fetched from GitHub (see data_layer.R) and cached under
# .gh_cache/<owner>__<repo>__<branch>/ next to this file. The optional Neuron methods tab reads the
# restricted comparison CSVs directly from TRAIT_NEURON_COMPARISON_DIR; they never enter
# the public feed or GitHub cache.

required_packages <- c("shiny", "DT", "dplyr", "stringr", "plotly")

missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop(
    "Please install the missing R package(s): ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

library(shiny)
library(DT)
library(dplyr)
library(stringr)
library(plotly)

# Safe fallback for null coalescence
`%||%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x)) y else x

# A small number of rows in body_ecology / brain_mass carry a bare specimen
# ID (e.g. "1", "204") in the Species column instead of a taxon name --
# a data-layer issue upstream, not something to guess-fix here. Drop those
# tokens from the species picker so they don't clutter the top of the list
# (numbers sort before letters); the underlying rows are untouched.
species_choices_from <- function(species_vec) {
  sp <- unique(species_vec)
  sp <- sp[!is.na(sp) & nzchar(sp) & !grepl("^[0-9]+$", sp)]
  sort(sp)
}

app_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (is.null(app_file) || !nzchar(app_file)) app_file <- "app.R"
app_dir <- dirname(normalizePath(app_file, winslash = "/", mustWork = FALSE))
config_path <- file.path(app_dir, "config.R")
if (file.exists(config_path)) source(config_path, local = TRUE)

# local = TRUE is load-bearing: Shiny sources app.R into a private per-app
# environment (not globalenv), so data_layer.R must be sourced into THAT
# same environment -- otherwise its assignments (CACHE_DIR, GITHUB_OWNER,
# ...) land in globalenv where app_dir (defined above, in the private env)
# isn't visible, and CACHE_DIR's `file.path(app_dir, ...)` default errors
# with "object 'app_dir' not found".
source(file.path(app_dir, "data_layer.R"), local = TRUE)
source(file.path(app_dir, "neuron_methods.R"), local = TRUE)

# --------------------------------------------------
# INITIALIZE DATA
# --------------------------------------------------

initial_data <- load_all_data()
initial_neuron_methods <- load_neuron_methods()
if (nzchar(Sys.getenv("TRAIT_NEURON_COMPARISON_DIR", unset = "")) ||
    dir.exists(nm_public_directory()))
  message(initial_neuron_methods$message)
# Build picker choices column by column. Whole-cortex and V1 files may gain
# different optional columns, so they need not have identical schemas.
nm_sources <- sort(unique(c(initial_neuron_methods$whole$source, initial_neuron_methods$v1$source)))
nm_methods <- sort(unique(c(initial_neuron_methods$whole$lab_method, initial_neuron_methods$v1$lab_method)))
nm_species <- sort(unique(c(initial_neuron_methods$whole$species, initial_neuron_methods$v1$species,
                            initial_neuron_methods$pairs$species)))
nm_sex_values <- sort(unique(c("Not reported", nm_demographic_display(c(
  initial_neuron_methods$whole$sex_as_published,
  initial_neuron_methods$v1$sex_as_published
)))))
nm_age_group_values <- sort(unique(c("Not reported", nm_demographic_display(c(
  initial_neuron_methods$whole$age_group,
  initial_neuron_methods$v1$age_group
)))))
nm_roles <- unique(c("primary", sort(setdiff(unique(c(initial_neuron_methods$whole$plot_role,
                                                    initial_neuron_methods$v1$plot_role)), "primary"))))
nm_method_colors <- function(methods) {
  known <- c("HH IF" = "#2563eb", "Kaas IF/flow" = "#b45309", "Stereology" = "#059669")
  extra <- setdiff(sort(unique(methods)), names(known))
  if (length(extra)) c(known, stats::setNames(grDevices::hcl.colors(length(extra), "Dark 3"), extra))
  else known
}
nm_charvet_colors <- function(labels) {
  known <- c(
    "Giannaris measured individual" = "#047857",
    "Giannaris measured cohort mean" = "#047857",
    "Collins mass-inferred V1" = "#b45309",
    "Collins V1 map pending signoff" = "#d97706",
    "Suner count-only hemisphere" = "#2563eb",
    "Suner count-only cohort mean" = "#2563eb",
    "Historical mixed-species count" = "#7c3aed",
    "Occipital proxy (not exact V1)" = "#64748b",
    "Excluded nine-piece diagnostic" = "#dc2626"
  )
  extra <- setdiff(sort(unique(labels)), names(known))
  if (length(extra)) c(known, stats::setNames(grDevices::hcl.colors(length(extra), "Dark 3"), extra))
  else known
}

message(
  "TraitExplorer ready (public data: ", GITHUB_OWNER, "/", GITHUB_REPO, "@", GITHUB_BRANCH, "):\n",
  "  Cache dir: ", CACHE_DIR, "\n",
  "  Files indexed: ", nrow(initial_data$index_tbl), "\n",
  "  Specimen records: ", nrow(initial_data$specimen_data$crosswalk), "\n",
  "  Trait records: ", nrow(initial_data$trait_data$combined), " across ",
  length(unique(initial_data$trait_data$combined$Domain)), " domains (from ",
  length(initial_data$trait_data$dataset_tables), " source datasets)"
)

# Trait Search pickers. Variables are found by category: Domain, then Measure
# class. The source dataset (the merge a value came from) is a provenance
# filter, listed under its display name (_keys/dataset_labels.csv).
TRAIT_ALL_DOMAINS  <- "All Domains (Combined)"
TRAIT_ALL_CLASSES  <- "All measure classes"
TRAIT_ALL_DATASETS <- "All source datasets"
trait_domain_choices <- function(td) c(TRAIT_ALL_DOMAINS, sort(unique(td$combined$Domain)))
trait_class_choices <- function(td, dom = TRAIT_ALL_DOMAINS) {
  cls <- if (identical(dom, TRAIT_ALL_DOMAINS)) td$combined$Measure_class
         else td$combined$Measure_class[td$combined$Domain == dom]
  c(TRAIT_ALL_CLASSES, sort(unique(cls)))
}
trait_dataset_choices <- function(td) {
  ds <- names(td$dataset_tables)
  ds <- setNames(ds, dataset_display(ds, td$dataset_labels))
  c(TRAIT_ALL_DATASETS, ds[order(names(ds))])
}

# --------------------------------------------------
# UI
# --------------------------------------------------

ui <- fluidPage(
  titlePanel(
    div(
      span("TraitExplorer", style = "font-weight: 700; color: #1a365d;"),
      span(" | Specimen & Comparative Trait Browser", style = "font-size: 0.6em; color: #718096; font-weight: 400;")
    ),
    windowTitle = "TraitExplorer"
  ),

  tags$head(
    tags$style(HTML("
      body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif; background-color: #f8fafc; }
      .specimen-card { background: #ffffff; border: 1px solid #e2e8f0; border-radius: 8px; padding: 18px; margin-top: 18px; box-shadow: 0 1px 3px rgba(0,0,0,0.06); }
      .status-box { padding: 10px 16px; border: 1px solid #cbd5e1; border-radius: 6px; background: #ffffff; margin-bottom: 12px; }
      .badge-fossil { background-color: #b91c1c; color: white; padding: 3px 8px; border-radius: 4px; font-size: 0.82em; font-weight: 600; }
      .badge-bio { background-color: #1d4ed8; color: white; padding: 3px 8px; border-radius: 4px; font-size: 0.82em; font-weight: 600; }
      .badge-invivo { background-color: #047857; color: white; padding: 3px 8px; border-radius: 4px; font-size: 0.82em; font-weight: 600; }
      .badge-matched { background-color: #10b981; color: white; padding: 2px 7px; border-radius: 4px; font-size: 0.8em; }
      .badge-probable { background-color: #f59e0b; color: white; padding: 2px 7px; border-radius: 4px; font-size: 0.8em; }
      .conflict-alert { background-color: #fef3c7; color: #92400e; border: 1px solid #fde68a; border-radius: 6px; padding: 12px 16px; margin-bottom: 14px; }
      .rule-box { background-color: #eff6ff; color: #1e40af; border: 1px solid #bfdbfe; border-radius: 6px; padding: 12px 16px; margin-bottom: 14px; }
      .detail-header { font-size: 1.2em; font-weight: 700; color: #1e293b; border-bottom: 2px solid #e2e8f0; padding-bottom: 6px; margin-bottom: 12px; }
      .prop-label { font-weight: 600; color: #64748b; min-width: 150px; display: inline-block; }
      .small-note { color: #64748b; font-size: 0.88em; }
      .dossier-box { max-height: 500px; overflow-y: auto; background: #ffffff; border: 1px solid #e2e8f0; border-radius: 6px; padding: 18px; line-height: 1.5; }
      .nav-tabs > li > a { font-weight: 600; }
      .btn-download { margin-top: 6px; margin-bottom: 6px; }
      .home-card { background: #ffffff; border: 1px solid #e2e8f0; border-radius: 8px; padding: 16px; min-height: 190px; box-shadow: 0 1px 3px rgba(0,0,0,0.05); }
      .stat-pill { display: inline-block; background: #eff6ff; color: #1e3a8a; border-radius: 999px; padding: 4px 12px; margin: 3px 6px 3px 0; font-weight: 600; }
    "))
  ),

  fluidRow(
    column(
      12,
      div(
        style = "display:flex; align-items:center; gap:12px; margin-bottom:12px;",
        actionButton("refresh_data", "Refresh data from GitHub", class = "btn btn-sm btn-outline-primary"),
        uiOutput("data_status", inline = TRUE)
      )
    )
  ),

  tabsetPanel(
    id = "main_tabs",

    # ========================================================
    # TAB 0: START HERE (orientation + guided examples)
    # ========================================================
    tabPanel(
      "Start Here",
      br(),
      div(style = "max-width: 1000px;",
        div(class = "status-box",
          h4("What is in this database right now?", style = "margin-top: 0; font-weight: 700;"),
          uiOutput("home_counts")
        ),
        fluidRow(
          column(4, div(class = "home-card",
            h5("Find a specimen", style = "font-weight: 700;"),
            p(class = "small-note", "One physical brain across several papers, under several names. Search by nickname, catalogue number, collection, or species."),
            actionButton("ex_specimen", "Example: gibbon 'Disco'", class = "btn btn-sm btn-outline-primary")
          )),
          column(4, div(class = "home-card",
            h5("Search a trait value", style = "font-weight: 700;"),
            p(class = "small-note", "Every compiled value, every domain, one search box. Type several words to narrow down (all must match)."),
            actionButton("ex_trait", "Example: chimpanzee cerebellum volume", class = "btn btn-sm btn-outline-primary")
          )),
          column(4, div(class = "home-card",
            h5("Compare brain regions within a species", style = "font-weight: 700;"),
            p(class = "small-note", "Pair two kinds of measurement on the same brain regions -- e.g. mouse regional glucose metabolism against neuron numbers -- with a regression."),
            actionButton("ex_region", "Example: mouse CMRgl vs neurons", class = "btn btn-sm btn-outline-primary")
          ))
        ),
        br(),
        h5("The tabs, in one line each", style = "font-weight: 700;"),
        tags$ul(
          tags$li(strong("Specimen Search"), " -- identity of individual brains: who holds them, what each paper called them, which species they resolve to today."),
          tags$li(strong("Trait Search"), " -- look up compiled species-level values (volumes, cell counts, metabolic rates, behaviour, sleep ...). Click a row to see every field."),
          tags$li(strong("Species Coverage"), " -- for one species, how much of each domain is filled in."),
          tags$li(strong("Region Comparison"), " -- within one species, plot one regional measurement against another across brain regions; or for one region, across species."),
          if (isTRUE(initial_neuron_methods$enabled)) tags$li(strong("Neuron methods"), " -- inspect source-level primate cortex and V1 counts, plus descriptive comparisons to HH."),
          tags$li(strong("Repository Explorer"), " -- browse the data files behind the numbers and open them on GitHub. Publisher PDFs and supplements are held in a private repository and are not listed.")
        ),
        div(class = "rule-box",
          strong("Reading the numbers: "),
          "Values are compiled species means from the repository's harmonised merges; they may not include every source-level measurement in the repository. ",
          "Species names are harmonised through the repository's species key; specimen taxa show both the name as resolved for that individual and the species-level accepted name."
        )
      )
    ),

    # ========================================================
    # TAB 1: SPECIMEN SEARCH (PRIMARY & NEW)
    # ========================================================
    tabPanel(
      "Specimen Search",
      br(),
      tabsetPanel(
        id = "specimen_subtabs",
        type = "pills",

        # Sub-tab 1: Specimen Explorer & Crosswalk
        tabPanel(
          "Specimen Explorer",
          br(),
          sidebarLayout(
            sidebarPanel(
              textInput(
                "specimen_search",
                "Search specimens",
                placeholder = "Harry, Disco, YN85-38, Cro-Magnon, Zilles, Pongo..."
              ),
              selectInput("spec_filter_kind", "Specimen Kind", choices = "All"),
              selectInput("spec_filter_taxon", "Resolved Taxon / Species", choices = "All"),
              selectInput("spec_filter_collection", "Collection group", choices = "All"),
              selectInput("spec_filter_pub", "Source Publication", choices = "All"),
              selectInput("spec_filter_match", "Match Status", choices = "All"),
              selectInput("spec_filter_conflict", "Taxon Conflict", choices = c("All", "Has taxon conflict", "No conflict")),
              actionButton("reset_spec_filters", "Reset filters", class = "btn btn-sm btn-outline-secondary"),
              hr(),
              downloadButton("download_specimens", "Download filtered specimens (CSV)", class = "btn btn-sm btn-primary btn-download"),
              width = 3
            ),
            mainPanel(
              div(class = "status-box", uiOutput("specimen_status")),
              DTOutput("specimen_table"),
              uiOutput("specimen_inspector"),
              width = 9
            )
          )
        ),

        # Sub-tab 2: Fossil Comparisons
        tabPanel(
          "Fossil Comparisons",
          br(),
          div(class = "status-box",
            h4("Fossil Specimen Reconstructions & Cross-Method Comparison", style = "margin-top: 0; font-weight: 700;"),
            p("Comparison between Kochiyama et al. 2018 (GM+WM deformed onto endocast) and Weaver 2001 (virtual endocast)."),
            div(class = "conflict-alert",
              strong("Consumer Rule: "), "Fossil specimens carry ", code("specimen_kind = fossil_specimen"),
              " and must NEVER be pooled automatically into the extant ", em("Homo sapiens"), " species mean."
            )
          ),
          DTOutput("fossil_comparison_table"),
          br(),
          h5("All Published Fossil Specimen Crosswalk Records", style = "font-weight: 700;"),
          DTOutput("fossil_crosswalk_table")
        ),

        # Sub-tab 3: Published Specimen Tables
        tabPanel(
          "Published Specimen Tables",
          br(),
          sidebarLayout(
            sidebarPanel(
              selectInput(
                "paper_spec_table_select",
                "Select Specimen Table:",
                choices = names(initial_data$specimen_data$paper_tables)
              ),
              textInput("paper_spec_search", "Search within table:", placeholder = "species, code, measurement..."),
              downloadButton("download_paper_spec_table", "Download table (CSV)", class = "btn btn-sm btn-primary btn-download"),
              width = 3
            ),
            mainPanel(
              div(class = "status-box", uiOutput("paper_spec_status")),
              DTOutput("paper_spec_table"),
              width = 9
            )
          )
        ),

        # Sub-tab 4: Taxon Concepts & Collections
        tabPanel(
          "Taxon Concepts & Registries",
          br(),
          tabsetPanel(
            tabPanel(
              "Taxon Concepts",
              br(),
              div(class = "rule-box",
                strong("Taxon Concepts vs Specimens: "),
                "One individual with many labels is resolved at specimen level. One broad label pooling many individuals (e.g. pre-2001 ",
                em("Pongo pygmaeus s.l."), ") cannot be un-averaged and is pinned to its broad concept."
              ),
              DTOutput("taxon_concepts_table")
            ),
            tabPanel(
              "Collections Registry",
              br(),
              p("Documented specimen collections and institutions contributing physical material."),
              DTOutput("collections_table")
            ),
            tabPanel(
              "Evidence Sources",
              br(),
              p("Evidence sources registered for specimen identity claims, access classes, and repository locations."),
              DTOutput("sources_table")
            )
          )
        ),

        # Sub-tab 5: Specimen Dossiers & Notes
        tabPanel(
          "Specimen Dossiers",
          br(),
          sidebarLayout(
            sidebarPanel(
              selectInput(
                "dossier_select",
                "Select Dossier / Note:",
                choices = names(initial_data$specimen_data$notes)
              ),
              p(class = "small-note", "Detailed notes documenting specimen identities, overlaps, taxonomic histories, and data integrity boundaries."),
              width = 3
            ),
            mainPanel(
              div(class = "dossier-box", uiOutput("dossier_content")),
              width = 9
            )
          )
        )
      )
    ),

    # ========================================================
    # TAB 2: TRAIT SEARCH (HARMONIZED MERGES)
    # ========================================================
    tabPanel(
      "Trait Search",
      br(),
      sidebarLayout(
        sidebarPanel(
          textInput(
            "trait_search",
            "Search traits / records",
            placeholder = "Pan troglodytes sleep M1 cerebellum..."
          ),
          selectInput("trait_domain", "Domain", choices = trait_domain_choices(initial_data$trait_data)),
          selectInput("trait_class", "Measure class", choices = trait_class_choices(initial_data$trait_data)),
          selectInput("trait_dataset", "Source dataset (merge)",
                      choices = trait_dataset_choices(initial_data$trait_data)),
          p(class = "small-note", "Find variables by domain and measure class. A source dataset is where a ",
            "value came from, not a category; choosing one shows all of its columns."),
          selectInput("trait_column", "Search within", choices = "All fields"),
          numericInput("trait_limit", "Maximum rows", value = 1000, min = 50, max = 50000, step = 50),
          actionButton("reset_trait_filters", "Reset filters", class = "btn btn-sm btn-outline-secondary"),
          hr(),
          downloadButton("download_traits", "Download search results (CSV)", class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("trait_status")),
          DTOutput("trait_table"),
          br(),
          uiOutput("trait_detail_card"),
          width = 9
        )
      )
    ),

    # ========================================================
    # TAB: STRUCTURE PROFILE (all structures, one measurement, one species)
    # ========================================================
    tabPanel(
      "Structure Profile",
      br(),
      sidebarLayout(
        sidebarPanel(
          div(class = "small-note",
            "Every structure-level value held for one species and one kind of measurement, ",
            "on one unit scale. Two variables for the same structure stay side by side; ",
            "nothing is averaged across variables. Structures can be nested, so ",
            "percentages are not additive."),
          br(),
          selectizeInput("bs_species", "Species", choices = NULL,
                         options = list(placeholder = "Type a scientific name")),
          selectInput("bs_key", "Measurement", choices = NULL),
          selectInput("bs_ref", "Express as % of", choices = c("Absolute values" = "")),
          checkboxInput("bs_log", "Log10 axis", value = TRUE),
          sliderInput("bs_top", "Structures shown in the chart", min = 5, max = 150, value = 40, step = 5),
          selectizeInput("bs_compare", "Add species for comparison (optional, up to 3)",
                         choices = NULL, multiple = TRUE, options = list(maxItems = 3)),
          hr(),
          downloadButton("bs_download", "Download structure table (CSV)", class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("bs_status")),
          tabsetPanel(
            tabPanel("Chart", br(), plotly::plotlyOutput("bs_plot", height = "680px")),
            tabPanel("Table", br(), DTOutput("bs_table")),
            tabPanel("Structures x measurements", br(),
                     p(class = "small-note", "Which structures this species has data for, and for which kinds of measurement."),
                     DTOutput("bs_matrix"))
          ),
          width = 9
        )
      )
    ),

    # ========================================================
    # TAB: TRAIT RECONCILIATION (similar traits, different sources)
    # ========================================================
    tabPanel(
      "Trait Reconciliation",
      br(),
      sidebarLayout(
        sidebarPanel(
          div(class = "small-note",
            "Variables that look like the same trait from different sources (same structure, ",
            "measurement, unit and life-stage/sex scope, or the same name once the source tag ",
            "is removed), compared species by species. Raw trait-table columns are shown ",
            "beside the merges that supersede them in the Evo-Trait-Data app."),
          br(),
          selectizeInput("tr_verdict", "Verdict", choices = SR_VERDICTS,
                         selected = setdiff(SR_VERDICTS, "no shared species (complementary coverage)"),
                         multiple = TRUE),
          radioButtons("tr_kind", "Traits", choices = c("All" = "all", "Brain structures" = "S", "Other traits" = "N"), inline = TRUE),
          textInput("tr_search", "Variable contains", placeholder = "e.g. Neocortex, Gestation"),
          numericInput("tr_tol", "Flag a species when values differ by more than (%)", value = 10, min = 1, max = 100),
          hr(),
          div(class = "small-note",
            strong("same values"), ": >= 90% of shared species within 1%. ",
            strong("agree within 10%"), ": median ratio within 10% and >= 75% of species within 10%. ",
            strong("median agrees, wide scatter"), ": centred on 1 but under 75% within 10%. ",
            strong("consistent offset"), ": a steady ratio away from 1 (unit, boundary or definition difference). ",
            strong("different measurement basis"), ": the variable key records different bases."),
          br(),
          div(class = "rule-box",
            strong("Nothing is pooled or edited. "),
            "Record a decision in __compiled/label_decisions.csv (keep_separate / structure_alias); ",
            "it then appears in the Decision column."),
          downloadButton("tr_download_pairs", "Download candidate pairs (CSV)", class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("tr_status")),
          tabsetPanel(
            id = "tr_tabs",
            tabPanel("Candidate pairs", value = "pairs", br(),
                     p(class = "small-note", "Select a row to open the pair. Ratios are B / A on species means in base units."),
                     DTOutput("tr_pairs")),
            tabPanel("Pair detail", value = "detail", br(),
                     uiOutput("tr_pair_head"),
                     plotly::plotlyOutput("tr_pair_plot", height = "460px"),
                     DTOutput("tr_pair_table"),
                     downloadButton("tr_download_pair", "Download this comparison (CSV)", class = "btn btn-sm btn-outline-primary")),
            tabPanel("Reconciled view", value = "group", br(),
                     uiOutput("tr_group_head"),
                     selectizeInput("tr_precedence", "Precedence: the first variable with a value wins",
                                    choices = NULL, multiple = TRUE, width = "100%",
                                    options = list(plugins = list("remove_button"))),
                     DTOutput("tr_group_table"),
                     downloadButton("tr_download_group", "Download reconciled view (CSV)", class = "btn btn-sm btn-outline-primary"))
          ),
          width = 9
        )
      )
    ),

    # ========================================================
    # TAB 3: SPECIES DATA COVERAGE
    # ========================================================
    tabPanel(
      "Species Coverage",
      br(),
      sidebarLayout(
        sidebarPanel(
          selectizeInput(
            "coverage_species",
            "Species",
            choices = NULL,
            options = list(placeholder = "Start typing a species or common name", maxOptions = 50)
          ),
          p(class = "small-note",
            "Counts distinct variables (not records) recorded for this species in each harmonized domain. Species names are harmonised through the repository's species alias key (_keys/species_display_aliases.csv); a spelling that key does not yet cover still appears under its printed form."),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("coverage_status")),
          plotly::plotlyOutput("coverage_pie", height = "420px"),
          br(),
          DTOutput("coverage_table"),
          width = 9
        )
      )
    ),


    # ========================================================
    # TAB 3b: REGION COMPARISON (cross-domain, within species)
    # ========================================================
    tabPanel(
      "Region Comparison",
      br(),
      sidebarLayout(
        sidebarPanel(
          radioButtons("rc_mode", "Points are",
            choices = c("Brain regions within one species" = "regions", "Species, for one brain region" = "species"),
            selected = "regions"),
          conditionalPanel("input.rc_mode == 'regions'",
            selectizeInput("rc_species", "Species", choices = NULL,
              options = list(placeholder = "Start typing a species or common name"))
          ),
          conditionalPanel("input.rc_mode == 'species'",
            selectizeInput("rc_region", "Brain region (concept)", choices = NULL,
              options = list(placeholder = "Start typing a region"))
          ),
          selectizeInput("rc_x", "X variable", choices = NULL, options = list(placeholder = "domain: measure (unit)")),
          selectizeInput("rc_y", "Y variable", choices = NULL, options = list(placeholder = "domain: measure (unit)")),
          checkboxInput("rc_log", "log10 axes (and log-log regression)", TRUE),
          checkboxInput("rc_proxy", "Allow proxy links (overlapping / containing structure definitions)", TRUE),
          checkboxInput("rc_labels", "Label points", TRUE),
          p(class = "small-note",
            "Variables are listed only if the selected species (or region) has them in at least two brain regions (or species). ",
            "Regions from different domains are paired through _keys/anatomy_crosswalk.csv; 'direct' = same structure, 'proxy' = overlapping definition, 'own name' = identical name, not yet reviewed."),
          hr(),
          downloadButton("rc_download", "Download paired data (CSV)", class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("rc_status")),
          plotly::plotlyOutput("rc_plot", height = "520px"),
          br(),
          h5("Paired observations", style = "font-weight: 700;"),
          DTOutput("rc_table"),
          br(),
          uiOutput("rc_unpaired"),
          width = 9
        )
      )
    ),
    # ========================================================
    # OPTIONAL LOCAL VIEW: SOURCE-LEVEL NEURON METHODS
    # ========================================================
    if (isTRUE(initial_neuron_methods$enabled)) tabPanel(
      "Neuron methods",
      value = "neuron_methods",
      br(),
      div(class = "rule-box",
          strong("Dataset: "), initial_neuron_methods$data_label,
          if (identical(initial_neuron_methods$data_mode, "published_source_subset"))
            " — reviewed published-source observations and labelled calculations; the full audit remains local."
          else
            " — local comparison audit, including rows outside the reviewed public subset."),
      sidebarLayout(
        sidebarPanel(
          radioButtons("nm_view", "View", choices = c(
            "Whole cortex, neurons per hemisphere" = "whole",
            "Other source / HH ratio" = "ratio",
            "V1, neurons per hemisphere" = "v1",
            if (isTRUE(initial_neuron_methods$charvet_enabled))
              c("Charvet Figure 7 reassessment" = "charvet")
          ), selected = "whole"),
          conditionalPanel("input.nm_view != 'charvet'",
            selectizeInput("nm_source", "Source paper (comparison numerator in ratio view)",
              choices = nm_sources, multiple = TRUE,
              options = list(placeholder = "All sources")),
            selectizeInput("nm_method", "Method group (comparison numerator in ratio view)",
              choices = nm_methods, multiple = TRUE,
              options = list(placeholder = "All methods")),
            selectizeInput("nm_species", "Taxon", choices = nm_species, multiple = TRUE,
              options = list(placeholder = "All taxa")),
            selectInput("nm_sex", "Sex as published (ratio numerator in ratio view)",
              choices = c("All" = "All", stats::setNames(nm_sex_values, nm_sex_values)),
              selected = "All"),
            selectInput("nm_age_group", "Age group (ratio numerator in ratio view)",
              choices = c("All" = "All", stats::setNames(nm_age_group_values, nm_age_group_values)),
              selected = "All"),
            checkboxGroupInput("nm_roles", "Observation roles", choices = nm_roles,
              selected = "primary"),
            selectInput("nm_quality", "Quality / shared specimen",
              choices = c("All" = "all", "Unflagged only" = "uncaveated",
                          "Flagged or shared specimen only" = "caveated"),
              selected = "all"),
            p(class = "small-note", "Primary normal observations are selected by default. Check another role to inspect reused values, duplicate records, individual cohort components, alternative counts, or epilepsy cases. Individual components overlap their cohort summaries. Non-V1 proxy rows can appear in the table but are never plotted as V1. Age and sex may describe a source cohort rather than every specimen; inspect the demographic source locus. Not reported means no source-backed value was found.")
          ),
          conditionalPanel("input.nm_view == 'charvet'",
            checkboxInput("nm_charvet_diagnostic", "Show excluded nine-piece Collins diagnostic", FALSE),
            p(class = "small-note", "The seven-piece Collins V1 map is visually inferred and awaits human signoff. The nine-piece candidate includes non-V1 pieces and is hidden by default.")
          ),
          hr(),
          downloadButton("nm_download", "Download filtered rows (CSV)",
            class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          conditionalPanel("input.nm_view != 'charvet'",
            div(class = "status-box", uiOutput("nm_status")),
            conditionalPanel("input.nm_view == 'whole' || input.nm_view == 'ratio'",
              div(class = "rule-box",
                strong("Anatomical boundaries differ: "),
                "For rhesus, ",
                tags$a("HH2007", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC1805542/",
                       target = "_blank", rel = "noopener noreferrer"),
                " includes hippocampus and piriform cortex in its cerebral-cortex preparation. ",
                tags$a("Collins 2010", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC2936588/",
                       target = "_blank", rel = "noopener noreferrer"),
                " reports a dissected cortical sheet; its exact gray/white and allocortical boundary is not documented. ",
                "These scopes are not established as matched; the boundary difference alone does not explain the count gap or provide a correction factor. For baboons, ",
                tags$a("HH2008", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC2527956/",
                       target = "_blank", rel = "noopener noreferrer"),
                " says hippocampus was excluded, while the general ",
                tags$a("Gabi2010", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC2980814/",
                       target = "_blank", rel = "noopener noreferrer"),
                " description includes it; treat that reused-cohort boundary as uncertain. ",
                "Inspect each row's anatomical scope and source link before interpreting a ratio."
              )
            ),
            plotly::plotlyOutput("nm_plot", height = "540px"),
            p(class = "small-note", "Hollow circles mark caveats or shared specimens; hollow squares mark individual components, and hollow diamonds mark other context rows. Select a table row for the source link and full specimen details."),
            DTOutput("nm_table"),
            uiOutput("nm_detail"),
            div(class = "rule-box",
              strong("Interpretation: "),
              "Counts refer to one measured or inferred hemisphere. HH2007, Gabi2010, and Azevedo2009 bilateral means were divided by two; Collins, Young, and Turner values were not doubled. Cortex boundaries, tissue scopes, cohorts, and methods vary. Other-source/HH ratios describe different cohorts and are not a universal method correction. ",
              "Mass, surface area, and volume appear only when reported for that row's sampled structure; blank fields mean no matching measurement. Giannaris 2012 has paired measured V1 volumes for individuals; Suner 1996 has individual counts but no corresponding individual V1 volumes. Collins 2016's 344 g is whole-brain mass, not chimp neocortex. Suner used a 3D optical disector density × volume method, not an optical fractionator. O'Kusky 1982 is a mixed-macaque historical estimate, not an exact species match."
            )
          ),
          conditionalPanel("input.nm_view == 'charvet'",
            div(class = "status-box", uiOutput("nm_charvet_status")),
            h4("A. Neuron count and volume basis"),
            plotly::plotlyOutput("nm_charvet_volume_plot", height = "520px"),
            p(class = "small-note", "Giannaris points have paired measured V1 counts and Cavalieri volumes. Collins x coordinates are inferred from V1 mass using 1.036 g/cm³. Christensen is processed occipital cortex, not exact V1. Suner and O'Kusky have no paired V1 volume, so they appear only in panel B."),
            h4("B. Counts with and without reported volume"),
            plotly::plotlyOutput("nm_charvet_count_plot", height = "430px"),
            p(class = "small-note", "Cohort means and their individual components overlap; the symbols and hover identify each. Suner's ten hemispheres come from five animals. This between-cohort contrast is not a method correction."),
            h4("Figure 7 source audit"),
            DTOutput("nm_charvet_table"),
            uiOutput("nm_charvet_detail"),
            h4("Charvet 2013/2017 whole-cortex history (separate anatomy)"),
            DTOutput("nm_charvet_history_table"),
            uiOutput("nm_charvet_history_detail")
          ),
          width = 9
        )
      )
    ),
    # ========================================================
    # TAB 4: REPOSITORY EXPLORER
    # ========================================================
    tabPanel(
      "Repository Explorer",
      br(),
      sidebarLayout(
        sidebarPanel(
          textInput("file_search", "Search files", placeholder = "species, Stephan, TableS1, brain..."),
          selectInput("file_extension", "File type", choices = "All"),
          selectInput("file_year", "Year", choices = "All"),
          checkboxInput("file_papers_only", "Paper folders only", FALSE),
          checkboxInput("file_public_only", "Public/comparative data only", FALSE),
          actionButton("reset_file_filters", "Reset filters", class = "btn btn-sm btn-outline-secondary"),
          hr(),
          downloadButton("download_selected_file", "Download selected file", class = "btn btn-sm btn-primary btn-download"),
          width = 3
        ),
        mainPanel(
          div(class = "status-box", uiOutput("repo_status")),
          DTOutput("file_table"),
          br(),
          verbatimTextOutput("file_details"),
          width = 9
        )
      )
    ),

    # ========================================================
    # TAB 5: ABOUT
    # ========================================================
    tabPanel(
      "About",
      br(),
      div(style = "max-width: 850px;",
        h3("TraitExplorer"),
        p("Interactive browser for the Evo-Trait-Data comparative trait database and harmonized specimen crosswalk."),
        p(strong("Data source: "), sprintf("github.com/%s/%s@%s", GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH)),
        p(strong("Terms: "), "Code: MIT licence. Data: Evo-Trait-Data. Our compilation of the data is CC BY 4.0; values taken from published sources keep their own terms and must be cited with the source named in each record (",
          tags$a(href = "https://github.com/AleAliSousa/Evo-Trait-Data/blob/main/LICENSING.md", target = "_blank", "LICENSING.md"),
          ", ",
          tags$a(href = "https://github.com/AleAliSousa/Evo-Trait-Data/blob/main/THIRD_PARTY.md", target = "_blank", "THIRD_PARTY.md"),
          ")."),
        p(class = "small-note", "Public trait and specimen tables come from that GitHub repository and are cached under .gh_cache/ (one sub-folder per owner, repository and branch). The optional local Neuron methods view reads separate restricted comparison CSVs directly from TRAIT_NEURON_COMPARISON_DIR when configured; those rows are never added to the public feed or cache."),
        p(class = "small-note", uiOutput("about_loaded_at", inline = TRUE)),
        hr(),
        h4("Specimen Information Architecture"),
        p("TraitExplorer implements the Evo-Trait-Data specimen identity model resolving two distinct data-integrity problems:"),
        tags$ol(
          tags$li(strong("One individual, many labels: "), "Resolvable at the specimen level (e.g. gibbon Disco / GPZ-5542 or orangutan YN85-38). A single physical individual tracked across publications under conflicting labels is given one stable canonical ID and resolved with evidence."),
          tags$li(strong("One label, many individuals: "), "Taxon concepts pooling multiple animals (such as pre-2001 Pongo pygmaeus s.l. pooling Bornean and Sumatran animals). A pooled mean under a broad concept cannot be un-averaged and is pinned to its concept.")
        ),
        h4("Fossil Hominin Rule"),
        p("Fossil specimens (such as Late Pleistocene early Homo sapiens and Neanderthals) carry ", code("specimen_kind = fossil_specimen"), " and must never be pooled into extant species means."),
        h4("Structure Profile"),
        p("For one species, every structure-level value held for one kind of measurement on one unit scale, optionally as a % of a reference (e.g. weighed whole-brain mass) and beside up to three other species. Complements Region Comparison, which plots one measurement against another."),
        h4("Trait Reconciliation"),
        p("Pairs of variables that look like the same trait from different sources, compared species by species, with a reconciled view that applies a precedence order you choose (first available wins) and names the source of each value. Nothing is averaged or edited; decisions belong in __compiled/label_decisions.csv."),
        h4("Search Behavior"),
        p("All search boxes perform multi-term matching (AND logic): entering 'Pan troglodytes sleep' returns records that match all terms across all fields.")
      )
    )
  )
)

# --------------------------------------------------
# SERVER
# --------------------------------------------------

server <- function(input, output, session) {

  rv <- reactiveValues(
    index_tbl = initial_data$index_tbl,
    specimen_data = initial_data$specimen_data,
    trait_data = initial_data$trait_data,
    harmonized = initial_data$harmonized,
    label_register = initial_data$label_register,
    loaded_at = initial_data$loaded_at
  )

  # These rows stay outside rv and load_all_data(): a public-data refresh cannot
  # pull them into the GitHub cache, the compiled feed, or any existing tab.
  nm_or <- function(x, default) if (is.null(x) || !length(x)) default else x
  nm_filtered <- reactive({
    if (identical(input$nm_view, "charvet"))
      return(initial_neuron_methods$v1[FALSE, , drop = FALSE])
    d <- nm_filter_view(
      initial_neuron_methods,
      view = nm_or(input$nm_view, "whole"),
      sources = nm_or(input$nm_source, character()),
      methods = nm_or(input$nm_method, character()),
      species = nm_or(input$nm_species, character()),
      roles = nm_or(input$nm_roles, "primary"),
      quality = nm_or(input$nm_quality, "all")
    )
    nm_filter_demographics(d, nm_or(input$nm_sex, "All"),
                           nm_or(input$nm_age_group, "All"),
                           if (identical(input$nm_view, "ratio")) "other_" else "")
  })

  # The Christensen occipital proxy can be inspected as requested context,
  # but it is never passed to the exact-V1 Plotly data.
  nm_non_v1_context <- reactive({
    empty <- initial_neuron_methods$v1[FALSE, , drop = FALSE]
    if (!isTRUE(initial_neuron_methods$enabled) ||
        !identical(input$nm_view, "v1") ||
        !"region_proxy_excluded" %in% nm_or(input$nm_roles, "primary")) return(empty)
    d <- nm_filter_observations(
      initial_neuron_methods$v1,
      sources = nm_or(input$nm_source, character()),
      methods = nm_or(input$nm_method, character()),
      species = nm_or(input$nm_species, character()),
      roles = "region_proxy_excluded",
      quality = nm_or(input$nm_quality, "all"),
      conditions = "all",
      v1_only = FALSE
    )
    nm_filter_demographics(d, nm_or(input$nm_sex, "All"),
                           nm_or(input$nm_age_group, "All"))
  })
  nm_visible_rows <- reactive({
    d <- nm_filtered()
    if (identical(input$nm_view, "v1")) rbind(d, nm_non_v1_context()) else d
  })
  nm_charvet_data <- reactive({
    nm_charvet_rows(initial_neuron_methods, show_diagnostic = isTRUE(input$nm_charvet_diagnostic))
  })
  nm_charvet_volume <- reactive({
    d <- nm_charvet_data()
    if (!nrow(d)) return(d)
    d[is.finite(d$volume_mm3), , drop = FALSE]
  })
  nm_charvet_symbol <- function(status) {
    symbols <- c(
      measured_individual = "circle", exact_V1_measured = "diamond",
      exact_V1_inferred = "circle-open", V1_map_pending_signoff = "triangle-up-open",
      count_only_individual = "circle", count_only = "diamond",
      legacy_count_only = "x", region_proxy = "x",
      diagnostic_excluded = "cross"
    )
    out <- unname(symbols[status])
    out[is.na(out)] <- "circle"
    out
  }

  output$nm_status <- renderUI({
    d <- nm_filtered()
    view <- input$nm_view %||% "whole"
    tagList(
      strong(nrow(d)), " source-level ",
      switch(view, whole = "whole-cortex observations", ratio = "between-cohort ratios",
             v1 = "exact-V1 observations", charvet = "observations"), " shown. ",
      if (view == "v1" && nrow(nm_non_v1_context()))
        span(class = "small-note", nrow(nm_non_v1_context()),
             " selected excluded-context row(s) are in the table/export only; they are not plotted as V1. "),
      if ("individual_component" %in% nm_or(input$nm_roles, "primary"))
        span(class = "small-note",
             "Individual components overlap source cohort summaries and should not be counted as additional independent cohorts. "),
      if (view == "ratio") span(class = "small-note",
        "The numerator is a different cohort from the HH denominator. Papio matches are genus-level proxies; Cebus/Sapajus synonymy is labelled. Turner left and right hemispheres are one animal.")
      else if (view == "v1") span(class = "small-note",
        "Non-V1 occipital proxies, including Christensen 2007, are excluded from this plot. Miller/Collins chimp V1 rows reuse one chimpanzee.")
      else span(class = "small-note",
        "HH2008 and HH2015 reuse earlier cases. Young 09-27 duplicates Collins 2010; epileptic baboons have a separate condition.")
    )
  })

  output$nm_plot <- plotly::renderPlotly({
    d <- nm_filtered()
    if (!nrow(d)) return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    view <- input$nm_view %||% "whole"
    d$nm_x <- d$species
    if (view == "ratio") {
      d$nm_x <- ifelse(grepl("genus", d$taxon_match, ignore.case = TRUE),
        paste0(d$species, " (genus proxy)"),
        ifelse(grepl("Cebus/Sapajus", d$taxon_match, fixed = TRUE),
          paste0(d$species, " (Cebus/Sapajus)"), d$species))
    }
    d$nm_y <- if (view == "ratio") d$other_over_hh else d$neurons / 1e6
    d$nm_hover <- if (view == "ratio") nm_ratio_hover(d) else nm_observation_hover(d)
    d$nm_symbol <- factor(if (view == "ratio") nm_ratio_symbol(d) else nm_observation_symbol(d),
                          levels = c("circle", "circle-open", "square-open", "diamond-open"))
    pl <- plotly::plot_ly(
      d, x = ~nm_x, y = ~nm_y, color = ~lab_method,
      colors = nm_method_colors(d$lab_method),
      symbol = ~nm_symbol, symbols = c("circle", "circle-open", "square-open", "diamond-open"),
      type = "scatter", mode = "markers", hovertext = ~nm_hover, hoverinfo = "text",
      marker = list(size = 12, line = list(width = 1.5))
    )
    if (view == "ratio") {
      pl <- pl %>% plotly::layout(
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                           yref = "y", y0 = 1, y1 = 1,
                           line = list(color = "#64748b", dash = "dash", width = 1))))
    }
    pl %>% plotly::layout(
      xaxis = list(title = "Reported taxon / comparison label", tickangle = -35,
                   categoryorder = "array", categoryarray = sort(unique(d$nm_x))),
      yaxis = if (view == "ratio")
        list(title = "Other source / HH neurons", type = "linear") else
        list(title = "Neurons per hemisphere (millions)", type = "log", dtick = 1),
      legend = list(orientation = "h", y = -0.3),
      margin = list(t = 25, b = 135)
    )
  })

  nm_table_data <- reactive({
    d <- nm_visible_rows()
    if (!nrow(d)) return(data.frame(Message = "No observations match these filters."))
    if (identical(input$nm_view, "ratio")) {
      table <- data.frame(
        Taxon = d$species,
        `Published numerator taxon` = d$other_species_as_published,
        `Published HH taxon` = d$hh_species_as_published,
        `Other source` = d$other_source, `HH source` = d$hh_source,
        `Other specimen` = d$other_specimen, `HH specimen` = d$hh_specimen,
        `Other anatomical scope` = d$other_scope,
        `HH anatomical scope` = d$hh_scope,
        `Other sex` = nm_demographic_display(d$other_sex_as_published),
        `HH sex` = nm_demographic_display(d$hh_sex_as_published),
        `Other age` = nm_demographic_display(d$other_age_as_published),
        `HH age` = nm_demographic_display(d$hh_age_as_published),
        `Other age group` = nm_demographic_display(d$other_age_group),
        `HH age group` = nm_demographic_display(d$hh_age_group),
        `Other demographic locus` = nm_demographic_display(d$other_demographic_source_locus),
        `HH demographic locus` = nm_demographic_display(d$hh_demographic_source_locus),
        `Other neurons (M)` = round(d$other_neurons / 1e6, 3),
        `HH neurons (M)` = round(d$hh_neurons / 1e6, 3),
        Ratio = round(d$other_over_hh, 4),
        `Taxon match` = d$taxon_match, `Quality flag` = d$quality_flag,
        `Shared specimen` = d$other_duplicate_group,
        check.names = FALSE
      )
      if (all(c("release_basis", "derivation_note") %in% names(d))) {
        table$`Ratio basis` <- d$release_basis
        table$`Ratio derivation` <- d$derivation_note
      }
      table
    } else {
      table <- data.frame(
        Taxon = d$species, `Published taxon` = d$species_as_published,
        Source = d$source, Specimen = d$specimen,
        Hemisphere = d$hemisphere_basis, Region = d$region,
        `Anatomical scope` = d$scope,
        `Sex as published` = nm_demographic_display(d$sex_as_published),
        `Age as published` = nm_demographic_display(d$age_as_published),
        `Age group` = nm_demographic_display(d$age_group),
        `Demographic source locus` = nm_demographic_display(d$demographic_source_locus),
        `Neurons (M)` = round(d$neurons / 1e6, 3),
        `Method group` = d$lab_method, Role = d$plot_role,
        Plot = ifelse(identical(input$nm_view, "v1") &
                        (d$region != "V1" | d$plot_role == "region_proxy_excluded"),
                      "Excluded non-V1 context", "Shown"),
        Condition = d$condition, `Quality flag` = d$quality_flag,
        `Shared specimen` = d$duplicate_group,
        check.names = FALSE
      )
      if (all(c("release_basis", "derivation_note") %in% names(d))) {
        table$`Neuron count basis` <- d$release_basis
        table$`Count derivation` <- d$derivation_note
      }
      table
    }
  })

  output$nm_table <- renderDT({
    datatable(nm_table_data(), rownames = FALSE, selection = "single",
              filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })

  nm_detail_value <- function(row, field) {
    x <- row[[field]]
    if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(as.character(x[1]))))
      "Not reported" else as.character(x[1])
  }
  nm_detail_field <- function(label, value) tags$p(strong(paste0(label, ": ")), value)
  nm_source_link <- function(url, label) {
    if (!grepl("^https?://", url)) return(NULL)
    tags$a(label, href = url, target = "_blank", rel = "noopener noreferrer")
  }
  nm_paper_detail <- function(row, prefix, title) {
    field <- function(name) nm_detail_value(row, paste0(prefix, name))
    tagList(
      h5(title),
      nm_detail_field("Source and locus", paste(field("source"), field("source_locus"), sep = ", ")),
      nm_detail_field("Published taxon", field("species_as_published")),
      nm_detail_field("Specimen", field("specimen")),
      nm_detail_field("Hemisphere", paste(field("hemisphere_basis"), field("hemisphere"), sep = "; ")),
      nm_detail_field("Anatomical scope", field("scope")),
      nm_detail_field("Method", field("method")),
      nm_detail_field("Sex as published", field("sex_as_published")),
      nm_detail_field("Age as published", field("age_as_published")),
      nm_detail_field("Age group", field("age_group")),
      nm_detail_field("Demographic source locus", field("demographic_source_locus")),
      nm_source_link(field("demographic_source_url"), "Open age/sex source"),
      if (paste0(prefix, "release_basis") %in% names(row))
        nm_detail_field("Neuron count basis", field("release_basis")),
      if (paste0(prefix, "derivation_note") %in% names(row))
        nm_detail_field("Count derivation", field("derivation_note")),
      if (field("age_years") != "Not reported") nm_detail_field("Age (years)", field("age_years")),
      if (field("neuron_ci95_halfwidth") != "Not reported")
        nm_detail_field("Neuron 95% CI half-width (neurons)", field("neuron_ci95_halfwidth")),
      nm_detail_field("Condition", field("condition")),
      nm_detail_field("Quality caveat", field("quality_flag")),
      nm_detail_field("Shared specimen group", field("duplicate_group")),
      nm_source_link(field("source_url"), "Open primary source")
    )
  }

  output$nm_detail <- renderUI({
    d <- nm_visible_rows()
    idx <- input$nm_table_rows_selected
    if (!length(idx) || !nrow(d) || idx[1] > nrow(d))
      return(p(class = "small-note", "Select a table row for source and specimen details."))
    row <- d[idx[1], , drop = FALSE]
    if (identical(input$nm_view, "ratio")) {
      div(class = "specimen-card",
        h4(paste0(row$species, ": ", signif(row$other_over_hh, 3), "× HH")),
        nm_detail_field("Taxon match", nm_detail_value(row, "taxon_match")),
        nm_detail_field("Interpretation", "Descriptive ratio across different specimens/cohorts and potentially different cortical boundaries. Compare the two paper-specific anatomical scope fields above and below."),
        if ("release_basis" %in% names(row))
          nm_detail_field("Ratio basis", nm_detail_value(row, "release_basis")),
        if ("derivation_note" %in% names(row))
          nm_detail_field("Ratio derivation", nm_detail_value(row, "derivation_note")),
        nm_paper_detail(row, "other_", "Comparison numerator"),
        hr(), nm_paper_detail(row, "hh_", "HH denominator")
      )
    } else {
      div(class = "specimen-card",
        h4(paste0(row$species, " — ", row$source)),
        nm_paper_detail(row, "", "Observation"),
        nm_detail_field("Region", nm_detail_value(row, "region")),
        nm_detail_field("Neurons per hemisphere", format(row$neurons, big.mark = ",", scientific = FALSE)),
        nm_detail_field("Observation role", nm_detail_value(row, "plot_role")),
        nm_detail_field("Tissue mass (g)", nm_detail_value(row, "tissue_mass_g")),
        nm_detail_field("Surface area (mm²)", nm_detail_value(row, "surface_area_mm2")),
        nm_detail_field("Volume (mm³)", nm_detail_value(row, "volume_mm3")),
        nm_detail_field("Source note", nm_detail_value(row, "notes"))
      )
    }
  })

  output$nm_download <- downloadHandler(
    filename = function() paste0("TraitExplorer_NeuronMethods_",
                                  input$nm_view %||% "whole", "_",
                                  format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      rows <- if (identical(input$nm_view, "charvet")) nm_charvet_data() else nm_visible_rows()
      write.csv(rows, file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  output$nm_charvet_status <- renderUI({
    d <- nm_charvet_data()
    if (!nrow(d)) return("Focused Charvet audit is unavailable in this local directory.")
    tagList(
      strong(nrow(d)), " Figure 7 audit and individual rows: ",
      sum(d$plot_status == "measured_individual"), " Giannaris paired count/volume subjects; ",
      sum(d$plot_status == "count_only_individual"), " Suner count-only hemispheres. ",
      if (isTRUE(input$nm_charvet_diagnostic))
        span(style = "color:#b91c1c; font-weight:600;",
             "The nine-piece Collins diagnostic is shown for inspection; it includes non-V1 pieces."),
      span(class = "small-note", " The cohort means are summaries of their individual rows, not additional animals."),
      if (nzchar(initial_neuron_methods$charvet_warning))
        p(style = "color:#b91c1c;", initial_neuron_methods$charvet_warning)
    )
  })

  output$nm_charvet_volume_plot <- plotly::renderPlotly({
    d <- nm_charvet_volume()
    if (!nrow(d)) return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    d$neuron_m <- d$neurons / 1e6
    d$nm_hover <- nm_charvet_hover(d)
    d$nm_symbol <- factor(nm_charvet_symbol(d$plot_status),
      levels = c("circle", "diamond", "circle-open", "triangle-up-open", "x", "cross"))
    plotly::plot_ly(
      d, x = ~volume_mm3, y = ~neuron_m, color = ~status_label,
      colors = nm_charvet_colors(d$status_label),
      symbol = ~nm_symbol,
      symbols = c("circle", "diamond", "circle-open", "triangle-up-open", "x", "cross"),
      type = "scatter", mode = "markers", hovertext = ~nm_hover, hoverinfo = "text",
      marker = list(size = 12, line = list(width = 1.5))
    ) %>% plotly::layout(
      xaxis = list(title = "V1 / occipital volume (mm³): measured or inferred as labelled"),
      yaxis = list(title = "Neurons (millions)"),
      legend = list(orientation = "h", y = -0.26),
      margin = list(t = 25, b = 105, l = 70)
    )
  })

  output$nm_charvet_count_plot <- plotly::renderPlotly({
    d <- nm_charvet_data()
    if (!nrow(d)) return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    d$neuron_m <- d$neurons / 1e6
    d$nm_hover <- nm_charvet_hover(d)
    d$nm_symbol <- factor(nm_charvet_symbol(d$plot_status),
      levels = c("circle", "diamond", "circle-open", "triangle-up-open", "x", "cross"))
    plotly::plot_ly(
      d, x = ~neuron_m, y = ~status_label, color = ~status_label,
      colors = nm_charvet_colors(d$status_label),
      symbol = ~nm_symbol,
      symbols = c("circle", "diamond", "circle-open", "triangle-up-open", "x", "cross"),
      type = "scatter", mode = "markers", hovertext = ~nm_hover, hoverinfo = "text",
      marker = list(size = 11, line = list(width = 1.5)), showlegend = FALSE
    ) %>% plotly::layout(
      xaxis = list(title = "Neurons per hemisphere (millions)"),
      yaxis = list(title = "Evidence group", automargin = TRUE),
      margin = list(t = 20, b = 55, l = 235)
    )
  })

  output$nm_charvet_table <- renderDT({
    d <- nm_charvet_data()
    if (!nrow(d)) return(datatable(data.frame(Message = "No focused Charvet rows.")))
    datatable(data.frame(
      Point = d$point_id, Evidence = d$status_label,
      Source = d$source, Specimen = d$specimen, Region = d$region,
      `Anatomical scope` = d$scope,
      `Sex as published` = nm_demographic_display(d$sex_as_published),
      `Age as published` = nm_demographic_display(d$age_as_published),
      `Age group` = nm_demographic_display(d$age_group),
      `Demographic source locus` = nm_demographic_display(d$demographic_source_locus),
      `Neurons (M)` = round(d$neurons / 1e6, 3),
      `Volume (mm³)` = round(d$volume_mm3, 1),
      `Volume basis` = d$volume_status,
      `Source locus` = d$source_locus,
      `Quality caveat` = d$quality_flag,
      check.names = FALSE
    ), rownames = FALSE, selection = "single", filter = "top",
    options = list(pageLength = 15, scrollX = TRUE))
  })

  output$nm_charvet_detail <- renderUI({
    d <- nm_charvet_data()
    idx <- input$nm_charvet_table_rows_selected
    if (!length(idx) || !nrow(d) || idx[1] > nrow(d))
      return(p(class = "small-note", "Select an audit row for its source and measurement basis."))
    row <- d[idx[1], , drop = FALSE]
    div(class = "specimen-card",
      h4(paste(row$source, row$specimen, sep = " — ")),
      nm_detail_field("Evidence class", nm_detail_value(row, "status_label")),
      nm_detail_field("Region", nm_detail_value(row, "region")),
      nm_detail_field("Anatomical scope", nm_detail_value(row, "scope")),
      nm_detail_field("Neurons", format(row$neurons, big.mark = ",", scientific = FALSE)),
      nm_detail_field("Volume (mm³)", nm_detail_value(row, "volume_mm3")),
      nm_detail_field("Volume basis", nm_detail_value(row, "volume_status")),
      nm_detail_field("Method", nm_detail_value(row, "method")),
      nm_detail_field("Hemisphere", paste(nm_detail_value(row, "hemisphere_basis"),
                                           nm_detail_value(row, "hemisphere"), sep = "; ")),
      nm_detail_field("Sex as published", nm_detail_value(row, "sex_as_published")),
      nm_detail_field("Age as published", nm_detail_value(row, "age_as_published")),
      nm_detail_field("Age group", nm_detail_value(row, "age_group")),
      nm_detail_field("Demographic source locus", nm_detail_value(row, "demographic_source_locus")),
      nm_source_link(nm_detail_value(row, "demographic_source_url"), "Open age/sex source"),
      if (nm_detail_value(row, "age_years") != "Not reported")
        nm_detail_field("Age (years)", nm_detail_value(row, "age_years")),
      if (nm_detail_value(row, "neuron_ci95_halfwidth") != "Not reported")
        nm_detail_field("Neuron 95% CI half-width (neurons)", nm_detail_value(row, "neuron_ci95_halfwidth")),
      nm_detail_field("Quality caveat", nm_detail_value(row, "quality_flag")),
      nm_detail_field("Shared group", nm_detail_value(row, "duplicate_group")),
      nm_detail_field("Source locus/file", paste(nm_detail_value(row, "source_locus"),
                                                  nm_detail_value(row, "source_file"), sep = "; ")),
      nm_detail_field("Audit note", nm_detail_value(row, "notes")),
      nm_source_link(nm_detail_value(row, "source_url"), "Open primary source")
    )
  })

  output$nm_charvet_history_table <- renderDT({
    d <- initial_neuron_methods$history
    if (!nrow(d)) return(datatable(data.frame(Message = "No whole-cortex history file in this directory.")))
    datatable(data.frame(
      Taxon = d$taxon, Species = d$species,
      `2013 specimen` = d$charvet2013_specimen,
      `2013 sex` = nm_demographic_display(d$charvet2013_sex_as_published),
      `2013 age` = nm_demographic_display(d$charvet2013_age_as_published),
      `2013 age group` = nm_demographic_display(d$charvet2013_age_group),
      `2017 sex` = nm_demographic_display(d$charvet2017_sex_as_published),
      `2017 age` = nm_demographic_display(d$charvet2017_age_as_published),
      `2017 age group` = nm_demographic_display(d$charvet2017_age_group),
      `HH sex` = nm_demographic_display(d$hh2007_sex_as_published),
      `HH age` = nm_demographic_display(d$hh2007_age_as_published),
      `HH age group` = nm_demographic_display(d$hh2007_age_group),
      `2013 neurons (M)` = round(d$charvet2013_neurons / 1e6, 3),
      `2017 neurons (M)` = round(d$charvet2017_neurons / 1e6, 3),
      `HH neurons (M)` = round(d$hh2007_neurons / 1e6, 3),
      `2013 / HH` = round(d$charvet2013_over_hh, 3),
      `2017 / HH` = round(d$charvet2017_over_hh, 3),
      `Overlap note` = d$overlap_note,
      check.names = FALSE
    ), rownames = FALSE, selection = "single", filter = "top",
    options = list(pageLength = 10, scrollX = TRUE))
  })

  output$nm_charvet_history_detail <- renderUI({
    d <- initial_neuron_methods$history
    idx <- input$nm_charvet_history_table_rows_selected
    if (!length(idx) || !nrow(d) || idx[1] > nrow(d))
      return(p(class = "small-note", "The 2013 and 2017 whole-cortex releases overlap; select a row for source links."))
    row <- d[idx[1], , drop = FALSE]
    div(class = "specimen-card",
      h5(paste(row$taxon, "— overlapping whole-cortex releases")),
      nm_detail_field("Specimen in 2013", nm_detail_value(row, "charvet2013_specimen")),
      nm_detail_field("Overlap", nm_detail_value(row, "overlap_note")),
      nm_detail_field("2013 sex as published", nm_detail_value(row, "charvet2013_sex_as_published")),
      nm_detail_field("2013 age as published", nm_detail_value(row, "charvet2013_age_as_published")),
      nm_detail_field("2013 age group", nm_detail_value(row, "charvet2013_age_group")),
      nm_detail_field("2013 demographic locus", nm_detail_value(row, "charvet2013_demographic_source_locus")),
      nm_source_link(nm_detail_value(row, "charvet2013_demographic_source_url"), "Open 2013 age/sex source"),
      nm_source_link(nm_detail_value(row, "charvet2013_url"), "Charvet 2013 primary source"),
      tags$br(),
      nm_detail_field("2017 sex as published", nm_detail_value(row, "charvet2017_sex_as_published")),
      nm_detail_field("2017 age as published", nm_detail_value(row, "charvet2017_age_as_published")),
      nm_detail_field("2017 age group", nm_detail_value(row, "charvet2017_age_group")),
      nm_detail_field("2017 demographic locus", nm_detail_value(row, "charvet2017_demographic_source_locus")),
      nm_source_link(nm_detail_value(row, "charvet2017_demographic_source_url"), "Open 2017 age/sex source"),
      nm_source_link(nm_detail_value(row, "charvet2017_url"), "Charvet 2017 primary source"),
      tags$br(),
      nm_detail_field("HH sex as published", nm_detail_value(row, "hh2007_sex_as_published")),
      nm_detail_field("HH age as published", nm_detail_value(row, "hh2007_age_as_published")),
      nm_detail_field("HH age group", nm_detail_value(row, "hh2007_age_group")),
      nm_detail_field("HH demographic locus", nm_detail_value(row, "hh2007_demographic_source_locus")),
      nm_source_link(nm_detail_value(row, "hh2007_demographic_source_url"), "Open HH age/sex source"),
      nm_source_link(nm_detail_value(row, "hh2007_url"), "HH 2007 primary source")
    )
  })

  # Repopulates every dropdown that depends on loaded data. Called once at
  # startup and again after a refresh, so a data-shape change (a removed
  # collection, a new domain) is reflected without restarting the app.
  sync_choices <- function() {
    if (nrow(rv$specimen_data$crosswalk)) {
      updateSelectInput(session, "spec_filter_kind",
        choices = c("All", sort(unique(na.omit(rv$specimen_data$crosswalk$specimen_kind)))))
      # Species choices use the harmonised accepted_name (one animal, one
      # name: 'Rattus norwegicus' and 'Rattus norvegicus' are the same entry)
      # plus the published binomials, so an old label can still be chosen.
      updateSelectInput(session, "spec_filter_taxon",
        choices = c("All", sort(unique(c(na.omit(rv$specimen_data$crosswalk$accepted_name), na.omit(rv$specimen_data$crosswalk$resolved_taxon), na.omit(rv$specimen_data$crosswalk$published_taxon))))))
      updateSelectInput(session, "spec_filter_collection",
        choices = c("All", sort(unique(na.omit(rv$specimen_data$crosswalk$collection_group)))))
      updateSelectInput(session, "spec_filter_pub",
        choices = c("All", sort(unique(na.omit(rv$specimen_data$crosswalk$source_publication)))))
      updateSelectInput(session, "spec_filter_match",
        choices = c("All", sort(unique(na.omit(rv$specimen_data$crosswalk$match)))))
    }

    updateSelectInput(session, "paper_spec_table_select",
      choices = names(rv$specimen_data$paper_tables))
    updateSelectInput(session, "dossier_select",
      choices = names(rv$specimen_data$notes))
    updateSelectInput(session, "trait_domain", choices = trait_domain_choices(rv$trait_data))
    updateSelectInput(session, "trait_class", choices = trait_class_choices(rv$trait_data))
    updateSelectInput(session, "trait_dataset", choices = trait_dataset_choices(rv$trait_data))

    updateSelectInput(session, "file_extension",
      choices = c("All", sort(unique(rv$index_tbl$extension[rv$index_tbl$extension != ""]))))
    updateSelectInput(session, "file_year",
      choices = c("All", sort(unique(na.omit(rv$index_tbl$year)), decreasing = TRUE)))

    species_choices <- species_choices_from(rv$trait_data$combined$Species)
    keep_selected <- if (isTRUE(input$coverage_species %in% species_choices)) input$coverage_species else ""
    sp_labels <- species_display_label(species_choices, rv$trait_data$species_keys)
    updateSelectizeInput(session, "coverage_species",
      choices = c("", stats::setNames(species_choices, sp_labels)), selected = keep_selected, server = TRUE)
  }
  # This first call runs at server startup, before any reactive consumer
  # (observer/reactive/render) exists -- reading a reactiveValues field
  # there needs isolate(). The call inside the refresh observeEvent() below
  # is already inside a reactive consumer and needs no isolate().
  isolate(sync_choices())

  observeEvent(input$refresh_data, {
    withProgress(message = "Refreshing from GitHub...", {
      fresh <- load_all_data(force_tree = TRUE, force_content = TRUE)
      rv$index_tbl <- fresh$index_tbl
      rv$specimen_data <- fresh$specimen_data
      rv$trait_data <- fresh$trait_data
      rv$harmonized <- fresh$harmonized
      rv$label_register <- fresh$label_register
      rv$loaded_at <- fresh$loaded_at
    })
    sync_choices()
  })

  output$data_status <- renderUI({
    tagList(
      tags$span(
        class = "small-note",
        sprintf("github.com/%s/%s@%s", GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH),
        " | last loaded: ", format(rv$loaded_at, "%Y-%m-%d %H:%M:%S"),
        " | ", format(nrow(rv$index_tbl), big.mark = ","), " files, ",
        format(nrow(rv$specimen_data$crosswalk), big.mark = ","), " specimen records, ",
        format(nrow(rv$trait_data$combined), big.mark = ","), " trait records"
      )
    )
  })

  output$about_loaded_at <- renderUI({
    paste0("Last loaded from GitHub: ", format(rv$loaded_at, "%Y-%m-%d %H:%M:%S"))
  })

  observeEvent(input$reset_spec_filters, {
    updateTextInput(session, "specimen_search", value = "")
    updateSelectInput(session, "spec_filter_kind", selected = "All")
    updateSelectInput(session, "spec_filter_taxon", selected = "All")
    updateSelectInput(session, "spec_filter_collection", selected = "All")
    updateSelectInput(session, "spec_filter_pub", selected = "All")
    updateSelectInput(session, "spec_filter_match", selected = "All")
    updateSelectInput(session, "spec_filter_conflict", selected = "All")
  })

  # Filtered specimen crosswalk
  filtered_specimens <- reactive({
    dat <- rv$specimen_data$crosswalk
    if (!nrow(dat)) return(dat)

    # Note: `col %in% x` (not `col == x`) throughout -- `==` against a column
    # that has NA in OTHER rows returns NA for those rows, and R's row
    # indexing keeps an NA-indexed row as a spurious all-NA row rather than
    # dropping it. `%in%` treats NA as simply not matching, which is what a
    # dropdown filter should do.
    f_kind <- input$spec_filter_kind %||% "All"
    if (f_kind != "All") {
      dat <- dat[dat$specimen_kind %in% f_kind, , drop = FALSE]
    }
    f_taxon <- input$spec_filter_taxon %||% "All"
    if (f_taxon != "All") {
      dat <- dat[dat$accepted_name %in% f_taxon | dat$resolved_taxon %in% f_taxon | dat$published_taxon %in% f_taxon, , drop = FALSE]
    }
    f_coll <- input$spec_filter_collection %||% "All"
    if (f_coll != "All") {
      dat <- dat[dat$collection_group %in% f_coll, , drop = FALSE]
    }
    f_pub <- input$spec_filter_pub %||% "All"
    if (f_pub != "All") {
      dat <- dat[dat$source_publication %in% f_pub, , drop = FALSE]
    }
    f_match <- input$spec_filter_match %||% "All"
    if (f_match != "All") {
      dat <- dat[dat$match %in% f_match, , drop = FALSE]
    }
    # isTRUE() only ever evaluates a single value; called on a whole column it
    # silently collapsed to one FALSE for every row, so this filter never
    # actually filtered. `%in% TRUE` checks each row and treats NA as "no".
    f_conflict <- input$spec_filter_conflict %||% "All"
    if (f_conflict == "Has taxon conflict") {
      dat <- dat[as.logical(dat$taxon_conflict) %in% TRUE, , drop = FALSE]
    } else if (f_conflict == "No conflict") {
      dat <- dat[!(as.logical(dat$taxon_conflict) %in% TRUE), , drop = FALSE]
    }

    query <- str_squish(input$specimen_search %||% "")
    if (nzchar(query)) {
      row_indices <- match(rownames(dat), rownames(rv$specimen_data$crosswalk))
      sub_blob <- rv$specimen_data$search_blob[row_indices]
      keep <- match_terms(sub_blob, query)
      dat <- dat[keep, , drop = FALSE]
    }

    dat
  })

  output$specimen_status <- renderUI({
    dat <- filtered_specimens()
    n_unique <- length(unique(dat$canonical_specimen))
    tagList(
      strong(format(nrow(dat), big.mark = ",")),
      " matching specimen records",
      span(paste0(" (representing ", n_unique, " unique canonical individuals)")),
      if (length(unique(dat$canonical_specimen)) < nrow(rv$specimen_data$crosswalk)) {
        span(class = "small-note", " | Select a row in the table to inspect details, cross-study tracking, and measurements.")
      }
    )
  })

  output$specimen_table <- renderDT({
    dat <- filtered_specimens()
    if (!nrow(dat)) {
      return(datatable(data.frame(Message = "No matching specimens found.")))
    }

    display_df <- dat %>%
      transmute(
        `Canonical ID` = canonical_specimen,
        `Name / Label` = specimen_name,
        `Primary ID` = primary_identifier,
        `Alternate IDs` = alternate_identifiers,
        `Species (accepted)` = accepted_name,
        `Resolved Taxon` = resolved_taxon,
        `Published Taxon` = published_taxon,
        `Concept` = taxon_concept,
        `Kind` = specimen_kind,
        `Collection Group` = collection_group,
        `Collection (as printed)` = collection,
        `Origin / Qualifier` = collection_qualifier,
        `Publication` = source_publication,
        `Match` = match,
        `Sex` = sex
      )

    datatable(
      display_df,
      rownames = FALSE,
      selection = "single",
      filter = "top",
      options = list(
        pageLength = 15,
        lengthMenu = c(10, 15, 25, 50, 100),
        scrollX = TRUE,
        autoWidth = TRUE,
        searchHighlight = TRUE
      )
    )
  })

  # Selected specimen
  selected_specimen_row <- reactive({
    idx <- input$specimen_table_rows_selected
    dat <- filtered_specimens()
    if (!length(idx) || !nrow(dat) || idx > nrow(dat)) return(NULL)
    dat[idx, , drop = FALSE]
  })

  # Specimen Inspector Panel
  output$specimen_inspector <- renderUI({
    sel <- selected_specimen_row()
    if (is.null(sel)) {
      return(div(
        class = "specimen-card",
        p(class = "small-note", "Click on any specimen row in the table above to open its comprehensive identity inspector, cross-study tracking, published measurements, and dossier notes.")
      ))
    }

    canon <- sel$canonical_specimen
    all_recs <- rv$specimen_data$crosswalk[rv$specimen_data$crosswalk$canonical_specimen == canon, , drop = FALSE]

    # Look up taxon concept
    # `%in%`, not `==`: a specimen with no taxon_concept (most rows) would
    # otherwise compare NA against every registry row, index all of them as
    # NA rows, and crash the `%||%` fallbacks below with a length-9 vector.
    tc_row <- rv$specimen_data$taxon_concepts[rv$specimen_data$taxon_concepts$taxon_concept %in% sel$taxon_concept, , drop = FALSE]

    # Look up evidence sources
    ev_ids <- strsplit(sel$evidence_source_ids %||% "", "[; ]+")[[1]]
    ev_ids <- ev_ids[nzchar(ev_ids)]
    ev_df <- rv$specimen_data$sources[rv$specimen_data$sources$source_id %in% ev_ids, , drop = FALSE]

    # Look up physical measurements
    measurements <- lookup_specimen_measurements(
      canon, sel$primary_identifier, sel$alternate_identifiers, sel$specimen_name,
      paper_tables = rv$specimen_data$paper_tables
    )

    # Look up related dossier note
    dossier_name <- lookup_specimen_dossier(
      canon, sel$note, sel$published_taxon, sel$resolved_taxon,
      primary_id = sel$primary_identifier, specimen_name = sel$specimen_name,
      notes = rv$specimen_data$notes
    )

    tagList(
      div(
        class = "specimen-card",
        div(class = "detail-header",
          span(paste("Specimen Inspector: ", canon)),
          if (!is.na(sel$specimen_name) && nzchar(sel$specimen_name)) span(paste0(" ('", sel$specimen_name, "')"), style = "color: #4b5563; font-weight: 500;"),
          span(
            class = if (sel$specimen_kind == "fossil_specimen") "badge-fossil" else if (sel$specimen_kind == "in_vivo_subject") "badge-invivo" else "badge-bio",
            style = "margin-left: 10px;",
            sel$specimen_kind
          )
        ),

        # Taxon Conflict Alert if present
        if (isTRUE(as.logical(sel$taxon_conflict))) {
          div(class = "conflict-alert",
            strong("Taxon Conflict Detected: "),
            "Sources disagree on the taxonomic assignment of this physical animal across studies or classifications. See resolved taxon and provenance notes below."
          )
        },

        tabsetPanel(
          # Inspector Tab 1: Identity & Taxonomy
          tabPanel(
            "Identity & Taxonomy",
            br(),
            div(class = "row",
              div(class = "col-md-6",
                p(span(class = "prop-label", "Canonical Specimen:"), strong(canon)),
                p(span(class = "prop-label", "House / Specimen Name:"), sel$specimen_name %||% "N/A"),
                p(span(class = "prop-label", "Primary Identifier:"), strong(sel$primary_identifier %||% "N/A")),
                p(span(class = "prop-label", "Alternate Identifiers:"), sel$alternate_identifiers %||% "None"),
                p(span(class = "prop-label", "Collection Group:"), strong(sel$collection_group %||% "N/A")),
                p(span(class = "prop-label", "Collection (as printed):"), sel$collection %||% "N/A"),
                if (!is.na(sel$collection_qualifier %||% NA) && nzchar(sel$collection_qualifier %||% "")) {
                  p(span(class = "prop-label", "Origin / Qualifier:"), em(sel$collection_qualifier),
                    span(class = "small-note", " (e.g. the source colony an animal came from -- not necessarily who holds its brain now)"))
                },
                p(span(class = "prop-label", "Sex:"), sel$sex %||% "Not recorded"),
                p(span(class = "prop-label", "Match Status:"), span(class = if (sel$match == "matched") "badge-matched" else "badge-probable", sel$match %||% "N/A"))
              ),
              div(class = "col-md-6",
                p(span(class = "prop-label", "Resolved Taxon:"), strong(sel$resolved_taxon %||% "Unresolved", style = "color: #1e3a8a;")),
                p(span(class = "prop-label", "Species (accepted name):"), strong(sel$accepted_name %||% "Unresolved"),
                  if (!is.na(sel$taxon_resolution_basis %||% NA) && !(sel$taxon_resolution_basis %in% c("exact", "exact_taxonomy_key"))) {
                    span(class = "small-note", paste0(" (via ", sel$taxon_resolution_basis, " -- see specimen_taxon_resolution.csv)"))
                  }),
                p(span(class = "prop-label", "Published Taxon:"), em(sel$published_taxon %||% "N/A")),
                p(span(class = "prop-label", "Verbatim Printed Label:"), code(sel$printed_name %||% "N/A")),
                p(span(class = "prop-label", "Taxon Concept:"), sel$taxon_concept %||% "N/A"),
                if (nrow(tc_row)) {
                  tagList(
                    p(span(class = "prop-label", "Concept Decomposable:"), if (isTRUE(as.logical(tc_row$decomposable))) "Yes (named individuals)" else "NO (pooled mean - do not un-average)"),
                    p(span(class = "prop-label", "Believed Composition:"), tc_row$believed_composition %||% "N/A")
                  )
                }
              )
            ),
            hr(),
            h5("Provenance & Evidence Note:", style = "font-weight: 700;"),
            p(sel$note %||% "No specific notes recorded.")
          ),

          # Inspector Tab 2: Cross-Study Occurrences
          tabPanel(
            paste0("Cross-Study Tracking (", nrow(all_recs), " citations)"),
            br(),
            p("All recorded occurrences and citations of this same physical individual across published studies in the crosswalk:"),
            renderDT({
              datatable(
                all_recs %>%
                  transmute(
                    Publication = source_publication,
                    Reference = item_reference,
                    `Printed Taxon` = printed_name,
                    `Published Taxon` = published_taxon,
                    `Resolved Taxon` = resolved_taxon,
                    `Collection Group` = collection_group,
                    Collection = collection,
                    Match = match,
                    Note = note
                  ),
                rownames = FALSE,
                options = list(pageLength = 5, dom = "tip", scrollX = TRUE)
              )
            })
          ),

          # Inspector Tab 3: Backing Evidence Sources
          tabPanel(
            paste0("Evidence Sources (", nrow(ev_df), ")"),
            br(),
            if (nrow(ev_df)) {
              renderDT({
                datatable(
                  ev_df %>%
                    transmute(
                      `Source ID` = source_id,
                      `Label` = source_label,
                      `Type` = source_type,
                      `Publication Status` = publication_status,
                      `Access Class` = access_class,
                      `Repository Location` = repository_location,
                      Note = note
                    ),
                  rownames = FALSE,
                  options = list(pageLength = 5, dom = "tip", scrollX = TRUE)
                )
              })
            } else {
              p("No registered evidence sources linked.")
            }
          ),

          # Inspector Tab 4: Physical Measurements
          tabPanel(
            paste0("Measurements (", length(measurements), " sources)"),
            br(),
            if (length(measurements)) {
              tagList(
                p("Published physical and anatomical measurements matched for this specimen:"),
                lapply(names(measurements), function(m_lbl) {
                  tagList(
                    h6(strong(m_lbl), style = "color: #1e3a8a; margin-top: 12px;"),
                    renderDT({
                      datatable(
                        measurements[[m_lbl]],
                        rownames = FALSE,
                        options = list(dom = "t", scrollX = TRUE)
                      )
                    })
                  )
                })
              )
            } else {
              p("No direct row matches found in the curated paper measurement tables for this identifier.")
            }
          ),

          # Inspector Tab 5: Dossier Note
          if (!is.null(dossier_name) && dossier_name %in% names(rv$specimen_data$notes)) {
            tabPanel(
              "Specimen Dossier",
              br(),
              div(class = "dossier-box",
                shiny::markdown(rv$specimen_data$notes[[dossier_name]])
              )
            )
          }
        )
      )
    )
  })

  # ---- Fossil Comparison Tables ----
  output$fossil_comparison_table <- renderDT({
    fc <- rv$specimen_data$fossil_comp
    if (!nrow(fc)) return(datatable(data.frame(Message = "No comparison records found.")))
    datatable(
      fc,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })

  output$fossil_crosswalk_table <- renderDT({
    fcw <- rv$specimen_data$fossil_crosswalk
    if (!nrow(fcw)) return(datatable(data.frame(Message = "No fossil crosswalk records found.")))
    datatable(
      fcw,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })

  # ---- Published Specimen Tables ----
  selected_paper_table <- reactive({
    tbl_name <- input$paper_spec_table_select
    if (!tbl_name %in% names(rv$specimen_data$paper_tables)) return(data.frame())
    dat <- rv$specimen_data$paper_tables[[tbl_name]]
    query <- str_squish(input$paper_spec_search %||% "")
    if (nzchar(query) && nrow(dat)) {
      blob <- make_fast_search_blob(dat)
      keep <- match_terms(blob, query)
      dat <- dat[keep, , drop = FALSE]
    }
    dat
  })

  output$paper_spec_status <- renderUI({
    dat <- selected_paper_table()
    tagList(
      strong(format(nrow(dat), big.mark = ",")),
      " records in table ",
      strong(input$paper_spec_table_select)
    )
  })

  output$paper_spec_table <- renderDT({
    dat <- selected_paper_table()
    if (!nrow(dat)) return(datatable(data.frame(Message = "No records found.")))
    datatable(
      dat,
      rownames = FALSE,
      selection = "single",
      filter = "top",
      options = list(
        pageLength = 15,
        lengthMenu = c(10, 15, 25, 50),
        scrollX = TRUE,
        searchHighlight = TRUE
      )
    )
  })

  output$download_paper_spec_table <- downloadHandler(
    filename = function() {
      paste0("SpecimenTable_", gsub("[^A-Za-z0-9_]+", "_", input$paper_spec_table_select), "_", format(Sys.time(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      write.csv(selected_paper_table(), file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  output$download_specimens <- downloadHandler(
    filename = function() {
      paste0("SpecimenCrosswalk_Search_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(filtered_specimens(), file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  # ---- Registries Tables ----
  output$taxon_concepts_table <- renderDT({
    datatable(
      rv$specimen_data$taxon_concepts,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })

  output$collections_table <- renderDT({
    datatable(
      rv$specimen_data$collections,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })

  output$sources_table <- renderDT({
    datatable(
      rv$specimen_data$sources,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })

  output$dossier_content <- renderUI({
    d_name <- input$dossier_select
    if (!d_name %in% names(rv$specimen_data$notes)) {
      return(p("Selected note not found."))
    }
    shiny::markdown(rv$specimen_data$notes[[d_name]])
  })

  # ---- Trait Search Tab ----
  observe({
    ds <- input$trait_dataset %||% TRAIT_ALL_DATASETS
    if (ds == TRAIT_ALL_DATASETS) {
      cols <- c("All fields", names(rv$trait_data$combined))
    } else if (ds %in% names(rv$trait_data$dataset_tables)) {
      cols <- c("All fields", names(rv$trait_data$dataset_tables[[ds]]))
    } else {
      cols <- "All fields"
    }
    updateSelectInput(session, "trait_column", choices = cols)
  })
  # the measure classes of the chosen domain
  observe({
    cls <- trait_class_choices(rv$trait_data, input$trait_domain %||% TRAIT_ALL_DOMAINS)
    keep <- isolate(input$trait_class %||% TRAIT_ALL_CLASSES)
    updateSelectInput(session, "trait_class", choices = cls,
                      selected = if (keep %in% cls) keep else TRAIT_ALL_CLASSES)
  })

  observeEvent(input$reset_trait_filters, {
    updateTextInput(session, "trait_search", value = "")
    updateSelectInput(session, "trait_domain", selected = TRAIT_ALL_DOMAINS)
    updateSelectInput(session, "trait_class", selected = TRAIT_ALL_CLASSES)
    updateSelectInput(session, "trait_dataset", selected = TRAIT_ALL_DATASETS)
    updateSelectInput(session, "trait_column", selected = "All fields")
    updateNumericInput(session, "trait_limit", value = 1000)
  })

  trait_results <- reactive({
    dom <- input$trait_domain %||% TRAIT_ALL_DOMAINS
    cls <- input$trait_class %||% TRAIT_ALL_CLASSES
    ds <- input$trait_dataset %||% TRAIT_ALL_DATASETS
    # Rows: every dataset (the combined columns), or one source dataset (all
    # of its columns). Then the category filters: Domain, then Measure class.
    whole <- ds == TRAIT_ALL_DATASETS
    dat <- if (whole) {
      rv$trait_data$combined
    } else if (ds %in% names(rv$trait_data$dataset_tables)) {
      rv$trait_data$dataset_tables[[ds]]
    } else {
      data.frame()
    }
    in_cat <- rep(TRUE, nrow(dat))
    if (nrow(dat)) {
      d_dom <- if (whole) dat$Domain else category_value(dat$domain, "Unclassified")
      d_cls <- if (whole) dat$Measure_class else category_value(dat$measure_class, "other")
      if (dom != TRAIT_ALL_DOMAINS) in_cat <- in_cat & d_dom == dom
      if (cls != TRAIT_ALL_CLASSES) in_cat <- in_cat & d_cls == cls
      dat <- dat[in_cat, , drop = FALSE]
    }

    if (!nrow(dat)) {
      attr(dat, "match_count") <- 0
      return(dat)
    }

    query <- str_squish(input$trait_search %||% "")
    query <- sr_rewrite_label_query(query, rv$label_register, label_served())$query   # an old label is searched as the label that serves the trait now
    if (!nzchar(query)) {
      out <- head(dat, input$trait_limit)
      attr(out, "match_count") <- nrow(dat)
      return(out)
    }

    # Search within specific column or all fields
    if (input$trait_column == "All fields" || !input$trait_column %in% names(dat)) {
      blob <- if (whole) rv$trait_data$search_blob[in_cat] else make_fast_search_blob(dat)
      keep <- match_terms(blob, query)
    } else {
      col_val <- tolower(ifelse(is.na(dat[[input$trait_column]]), "", as.character(dat[[input$trait_column]])))
      keep <- match_terms(col_val, query)
    }

    hits <- dat[keep, , drop = FALSE]
    total_hits <- nrow(hits)
    out <- head(hits, input$trait_limit)
    attr(out, "match_count") <- total_hits
    out
  })

  output$trait_status <- renderUI({
    dat <- trait_results()
    total <- attr(dat, "match_count") %||% nrow(dat)
    tagList(
      strong(format(total, big.mark = ",")),
      " matching trait records in ",
      strong(paste(c(
        input$trait_domain %||% TRAIT_ALL_DOMAINS,
        if (!identical(input$trait_class %||% TRAIT_ALL_CLASSES, TRAIT_ALL_CLASSES)) input$trait_class,
        if (!identical(input$trait_dataset %||% TRAIT_ALL_DATASETS, TRAIT_ALL_DATASETS))
          paste0("source dataset: ", dataset_display(input$trait_dataset, rv$trait_data$dataset_labels))),
        collapse = " > ")),
      if (total > nrow(dat)) paste0(" (displaying first ", format(nrow(dat), big.mark = ","), ")") else NULL
    )
  })

  output$trait_table <- renderDT({
    dat <- trait_results()
    if (!nrow(dat)) return(datatable(data.frame(Message = "No matching trait records found.")))
    datatable(
      dat,
      rownames = FALSE,
      selection = "single",
      filter = "top",
      options = list(
        pageLength = 20,
        lengthMenu = c(10, 20, 50, 100),
        scrollX = TRUE,
        searchHighlight = TRUE
      )
    )
  })

  output$trait_detail_card <- renderUI({
    idx <- input$trait_table_rows_selected
    dat <- trait_results()
    if (!length(idx) || !nrow(dat) || idx > nrow(dat)) return(NULL)
    sel <- dat[idx, ]
    # Hemispheres: a doubled or one-hemisphere value is said to be one at the
    # top of the card, with the same species' value on the other footing.
    hemi <- sr_hemi_col(sel)
    also <- if (nzchar(hemi) && all(c("Species", "Variable", "Value") %in% names(sel)))
      sr_hemi_partners(rv$trait_data$combined, sel) else character(0)

    div(
      class = "specimen-card",
      h5("Selected Record Inspector", style = "font-weight: 700; color: #1e3a8a;"),
      if (nzchar(hemi)) div(class = "conflict-alert", style = "margin-bottom: 8px;",
        strong("Hemispheres: "), hemi,
        if (length(also)) tagList(tags$br(), span(class = "small-note", "Same species, other footing: ",
                                                  paste(also, collapse = " | ")))),
      div(class = "row",
        lapply(names(sel), function(col) {
          val <- as.character(sel[[col]])
          if (is.na(val) || !nzchar(val)) val <- "(empty)"
          div(class = "col-md-4", style = "margin-bottom: 8px;",
            span(class = "prop-label", paste0(col, ":")),
            strong(val)
          )
        })
      )
    )
  })

  output$download_traits <- downloadHandler(
    filename = function() {
      paste0("TraitExplorer_Search_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(trait_results(), file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  # ---- Species Coverage Tab ----
  coverage_summary <- reactive({
    sp <- input$coverage_species
    combined <- rv$trait_data$combined
    if (!nzchar(sp %||% "") || !nrow(combined)) return(data.frame())
    rows <- combined[!is.na(combined$Species) & combined$Species == sp, , drop = FALSE]
    if (!nrow(rows)) return(data.frame())
    rows <- rows[!is.na(rows$Domain), , drop = FALSE]
    if (!nrow(rows)) return(data.frame())
    rows %>%
      group_by(Domain) %>%
      summarise(
        n_variables = n_distinct(Variable),
        n_records = n(),
        classes = paste(sort(unique(Measure_class)), collapse = "; "),
        variables = paste(sort(unique(Variable)), collapse = "; "),
        .groups = "drop"
      ) %>%
      arrange(desc(n_variables))
  })

  output$coverage_status <- renderUI({
    sp <- input$coverage_species
    if (!nzchar(sp %||% "")) {
      return(p(class = "small-note",
                "Select a species to see how many variables are available for it, by domain."))
    }
    dat <- coverage_summary()
    if (!nrow(dat)) {
      return(div(class = "conflict-alert",
                  strong("No data found for: "), sp,
                  ". Try a different spelling -- species names are not harmonized across domains."))
    }
    tagList(
      strong(sp, style = "font-style: italic;"), " -- ",
      strong(format(sum(dat$n_variables), big.mark = ",")), " distinct variables across ",
      strong(nrow(dat)), " of ", strong(length(unique(rv$trait_data$combined$Domain))), " domains",
      " (", format(sum(dat$n_records), big.mark = ","), " total records)"
    )
  })

  output$coverage_pie <- plotly::renderPlotly({
    dat <- coverage_summary()
    if (!nrow(dat)) return(plotly::plotly_empty(type = "pie"))
    plotly::plot_ly(
      dat, labels = ~Domain, values = ~n_variables, type = "pie",
      textinfo = "label+value", hoverinfo = "label+value+percent",
      marker = list(line = list(color = "#ffffff", width = 1))
    ) %>%
      plotly::layout(showlegend = TRUE, margin = list(t = 10, b = 10))
  })

  output$coverage_table <- renderDT({
    dat <- coverage_summary()
    if (!nrow(dat)) return(datatable(data.frame(Message = "No data for this species.")))
    datatable(
      dat %>%
        transmute(Domain = Domain, `Measure classes` = classes, Variables = n_variables,
                  Records = n_records, `Variable Names` = variables),
      rownames = FALSE, filter = "top",
      options = list(pageLength = 20, scrollX = TRUE)
    )
  })


  # ---- Start Here Tab ----
  output$home_counts <- renderUI({
    comb <- rv$trait_data$combined
    rg <- rv$trait_data$region
    n_species <- length(species_choices_from(comb$Species))
    n_dom <- length(unique(comb$Domain))
    n_ds <- length(rv$trait_data$dataset_tables)
    n_spec <- length(unique(rv$specimen_data$crosswalk$canonical_specimen))
    n_regions <- if (nrow(rg)) length(unique(rg$Concept)) else 0
    tagList(
      span(class = "stat-pill", paste0(format(nrow(comb), big.mark = ","), " trait values")),
      span(class = "stat-pill", paste0(n_species, " species")),
      span(class = "stat-pill", paste0(n_dom, " trait domains")),
      span(class = "stat-pill", paste0(n_ds, " source datasets (merges)")),
      span(class = "stat-pill", paste0(format(n_spec, big.mark = ","), " individual specimens tracked")),
      span(class = "stat-pill", paste0(n_regions, " brain-region concepts")),
      span(class = "stat-pill", paste0(format(nrow(rv$index_tbl), big.mark = ","), " source files")),
      p(class = "small-note", style = "margin-top: 8px;",
        "Source: ", sprintf("github.com/%s/%s@%s", GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH),
        if (USING_LOCAL_REPO) span(style = "color:#b45309; font-weight:600;", " | PREVIEWING LOCAL CHECKOUT (TRAIT_DATA_LOCAL_DIR) -- not the published GitHub data") else NULL,
        " | last loaded ", format(rv$loaded_at, "%Y-%m-%d %H:%M"), ". Use 'Refresh data from GitHub' after the repository changes.")
    )
  })

  observeEvent(input$ex_specimen, {
    updateTabsetPanel(session, "main_tabs", selected = "Specimen Search")
    updateTabsetPanel(session, "specimen_subtabs", selected = "Specimen Explorer")
    updateTextInput(session, "specimen_search", value = "Disco")
  })
  observeEvent(input$ex_trait, {
    updateTabsetPanel(session, "main_tabs", selected = "Trait Search")
    updateSelectInput(session, "trait_domain", selected = TRAIT_ALL_DOMAINS)
    updateSelectInput(session, "trait_class", selected = TRAIT_ALL_CLASSES)
    updateSelectInput(session, "trait_dataset", selected = TRAIT_ALL_DATASETS)
    updateTextInput(session, "trait_search", value = "Pan troglodytes Cerebellum_Vol")
  })
  observeEvent(input$ex_region, {
    updateTabsetPanel(session, "main_tabs", selected = "Region Comparison")
    updateRadioButtons(session, "rc_mode", selected = "regions")
    rc_pending$species <- "Mus musculus"
    rc_pending$x <- "CMR: CMRgl (umol/100g/min)"
    rc_pending$y <- "cellcounts: N.n (neurons)"
    updateSelectizeInput(session, "rc_species", selected = "Mus musculus")
  })

  # ---- Region Comparison Tab ----
  # Pending selections let the example button set species, X and Y even
  # though the X/Y choices are only computed once the species is known.
  rc_pending <- reactiveValues(species = NULL, x = NULL, y = NULL)

  rc_base <- reactive({
    rg <- rv$trait_data$region
    if (!nrow(rg)) return(rg)
    if (!isTRUE(input$rc_proxy)) rg <- rg[rg$link_class != "proxy", , drop = FALSE]
    rg
  })

  # Collapse to one value per (Species, Concept, VariableKey): prefer direct
  # links over proxy over own-name. The rows are served cells of the compiled
  # table (one per species, subspecies and label), so a value is the table's
  # value, the one Trait Search shows; there is no median over reports. Only
  # where several cells map to one concept (several labels, or a subspecies
  # filed under its species) is the median of those cells plotted; n_values
  # counts them. Hemispheres says whether a plotted value is doubled or one
  # hemisphere (sr_hemi_join: it names how many of the cells carry the note).
  rc_collapsed <- reactive({
    rg <- rc_base()
    if (!nrow(rg)) return(rg)
    rank <- c(direct = 1L, proxy = 2L, `own name` = 3L)
    rg$link_rank <- rank[rg$link_class]
    rg$link_rank[is.na(rg$link_rank)] <- 4L
    rg %>%
      group_by(Species, Concept, VariableKey) %>%
      filter(link_rank == min(link_rank)) %>%
      summarise(
        Value = stats::median(Value, na.rm = TRUE),
        n_values = dplyr::n(),
        Terms = paste(sort(unique(Term)), collapse = "; "),
        Structures = paste(sort(unique(Structure)), collapse = "; "),
        link_class = dplyr::first(link_class),
        link_relation = paste(sort(unique(link_relation)), collapse = "; "),
        Sources = paste(sort(unique(na.omit(Source))), collapse = " | "),
        Hemispheres = sr_hemi_join(Hemispheres),
        Domain = dplyr::first(Domain),
        .groups = "drop"
      )
  })

  # Populate species / region pickers (species with >= 2 variables that each
  # cover >= 2 regions are the ones where a within-species plot is possible).
  observe({
    cd <- rc_collapsed()
    if (!nrow(cd)) return()
    sp_ok <- cd %>%
      group_by(Species, VariableKey) %>% summarise(n = dplyr::n(), .groups = "drop") %>%
      filter(n >= 2) %>% group_by(Species) %>% summarise(k = dplyr::n(), .groups = "drop") %>%
      filter(k >= 2) %>% pull(Species)
    sp_ok <- species_choices_from(sp_ok)
    if (!length(sp_ok)) sp_ok <- character(0)
    labels <- as.character(species_display_label(sp_ok, rv$trait_data$species_keys))
    sel <- isolate(input$rc_species)
    if (!is.null(isolate(rc_pending$species))) sel <- isolate(rc_pending$species)
    if (is.null(sel) || !sel %in% sp_ok) sel <- if ("Mus musculus" %in% sp_ok) "Mus musculus" else sp_ok[1]
    updateSelectizeInput(session, "rc_species", choices = stats::setNames(sp_ok, labels), selected = sel, server = TRUE)

    rg_ok <- cd %>%
      group_by(Concept, VariableKey) %>% summarise(n = dplyr::n(), .groups = "drop") %>%
      filter(n >= 3) %>% group_by(Concept) %>% summarise(k = dplyr::n(), .groups = "drop") %>%
      filter(k >= 2) %>% pull(Concept) %>% sort()
    sel_r <- isolate(input$rc_region)
    if (is.null(sel_r) || !sel_r %in% rg_ok) sel_r <- if ("Cerebellum" %in% rg_ok) "Cerebellum" else rg_ok[1]
    updateSelectizeInput(session, "rc_region", choices = rg_ok, selected = sel_r, server = TRUE)
  })

  # Rows in scope for the current mode: one species (points = regions) or
  # one region concept (points = species).
  rc_scope <- reactive({
    cd <- rc_collapsed()
    if (!nrow(cd)) return(cd)
    if (identical(input$rc_mode, "species")) {
      req(input$rc_region)
      out <- cd[cd$Concept %in% input$rc_region, , drop = FALSE]
      out$Point <- out$Species
    } else {
      req(input$rc_species)
      out <- cd[cd$Species %in% input$rc_species, , drop = FALSE]
      out$Point <- out$Concept
    }
    out
  })

  # Variable choices: those with >= 2 points in scope. Keep the current
  # selection when still valid; apply a pending example selection once.
  observe({
    sc <- rc_scope()
    vars <- if (nrow(sc)) {
      sc %>% group_by(VariableKey) %>% summarise(n = dplyr::n(), .groups = "drop") %>%
        filter(n >= 2) %>% arrange(VariableKey)
    } else data.frame(VariableKey = character(), n = integer())
    choices <- vars$VariableKey
    # paste0() on zero-length input returns one string, not zero, so an empty
    # scope used to crash setNames() below and end the whole session.
    labels <- if (length(choices)) paste0(vars$VariableKey, "  [", vars$n, " points]") else character(0)
    cur_x <- isolate(input$rc_x); cur_y <- isolate(input$rc_y)
    px <- isolate(rc_pending$x); py <- isolate(rc_pending$y)
    if (!is.null(px) && px %in% choices) cur_x <- px
    if (!is.null(py) && py %in% choices) cur_y <- py
    if (!is.null(px) || !is.null(py) || !is.null(isolate(rc_pending$species))) {
      rc_pending$x <- NULL; rc_pending$y <- NULL; rc_pending$species <- NULL
    }
    if (is.null(cur_x) || !cur_x %in% choices) {
      pref <- grep("^CMR: CMRgl", choices, value = TRUE)
      cur_x <- if (length(pref)) pref[1] else choices[1]
    }
    if (is.null(cur_y) || !cur_y %in% choices || identical(cur_y, cur_x)) {
      pref <- grep("^cellcounts: N.n", choices, value = TRUE)
      cur_y <- if (length(pref) && !identical(pref[1], cur_x)) pref[1] else setdiff(choices, cur_x)[1]
    }
    updateSelectizeInput(session, "rc_x", choices = stats::setNames(choices, labels), selected = cur_x)
    updateSelectizeInput(session, "rc_y", choices = stats::setNames(choices, labels), selected = cur_y)
  })

  rc_pairs <- reactive({
    sc <- rc_scope()
    req(input$rc_x, input$rc_y)
    if (!nrow(sc)) return(data.frame())
    x <- sc[sc$VariableKey %in% input$rc_x, , drop = FALSE]
    y <- sc[sc$VariableKey %in% input$rc_y, , drop = FALSE]
    if (!nrow(x) || !nrow(y)) return(data.frame())
    out <- dplyr::inner_join(
      x %>% transmute(Point, Species, Concept, X = Value, X_structure = Structures, X_terms = Terms, X_link = link_class, X_relation = link_relation, X_n = n_values, X_sources = Sources, X_hemispheres = Hemispheres),
      y %>% transmute(Point, Y = Value, Y_structure = Structures, Y_terms = Terms, Y_link = link_class, Y_relation = link_relation, Y_n = n_values, Y_sources = Sources, Y_hemispheres = Hemispheres),
      by = "Point"
    )
    out <- out[is.finite(out$X) & is.finite(out$Y), , drop = FALSE]
    if (isTRUE(input$rc_log)) out <- out[out$X > 0 & out$Y > 0, , drop = FALSE]
    out
  })

  rc_fit <- reactive({
    d <- rc_pairs()
    if (nrow(d) < 3) return(NULL)
    xx <- if (isTRUE(input$rc_log)) log10(d$X) else d$X
    yy <- if (isTRUE(input$rc_log)) log10(d$Y) else d$Y
    fit <- stats::lm(yy ~ xx)
    sm <- summary(fit)
    list(
      fit = fit,
      n = nrow(d),
      slope = unname(coef(fit)[2]),
      intercept = unname(coef(fit)[1]),
      slope_se = sm$coefficients[2, 2],
      r2 = sm$r.squared,
      p = sm$coefficients[2, 4],
      pearson = suppressWarnings(stats::cor(xx, yy)),
      spearman = suppressWarnings(stats::cor(d$X, d$Y, method = "spearman"))
    )
  })

  output$rc_status <- renderUI({
    d <- rc_pairs()
    if (!nrow(rv$trait_data$region)) {
      why <- attr(rv$trait_data$region, "build_error")
      return(p(class = "small-note", "No region-level data could be built from the loaded domains.",
               if (!is.null(why)) tagList(br(), strong("Reason: "), code(why))))
    }
    if (is.null(input$rc_x) || is.null(input$rc_y) || !nzchar(input$rc_x %||% "") || !nzchar(input$rc_y %||% "")) {
      return(p(class = "small-note", "Choose a species (or region) and two variables."))
    }
    scope_lbl <- if (identical(input$rc_mode, "species")) paste0("region ", strong(input$rc_region), "; points = species") else tagList("species ", em(input$rc_species), "; points = brain regions")
    if (!nrow(d)) {
      return(div(class = "conflict-alert", strong("No brain regions carry both variables"), " for ", scope_lbl,
        ". Pick another pair, or allow proxy links. The list below shows which regions have only one of the two."))
    }
    f <- rc_fit()
    tagList(
      strong(nrow(d)), " paired points for ", scope_lbl, ". ",
      tags$br(),
      if (!is.null(f)) {
        scale_lbl <- if (isTRUE(input$rc_log)) "log10-log10" else "linear"
        span(
          sprintf("OLS (%s): slope = %.3f +/- %.3f (SE), intercept = %.3f, R\u00b2 = %.3f, p = %.3g. Pearson r = %.3f; Spearman rho = %.3f.",
                  scale_lbl, f$slope, f$slope_se, f$intercept, f$r2, f$p, f$pearson, f$spearman)
        )
      } else span(class = "small-note", "At least 3 paired points are needed for a regression."),
      tags$br(),
      span(class = "small-note",
        "Pairings: ", paste(names(table(paste(d$X_link, "x", d$Y_link))), table(paste(d$X_link, "x", d$Y_link)), sep = " = ", collapse = "; "),
        ". Values are the compiled table's species values, the numbers Trait Search shows (the mean of the reports counted for each cell; no median over reports); ",
        "where several cells map to one concept (several labels, or a subspecies filed under its species) their median is plotted. ",
        "Points are not phylogenetically independent in species mode, and regional values within a species share one animal sample -- treat the fit as descriptive."),
      if (isTRUE(input$rc_proxy) && any(d$X_link == "proxy" | d$Y_link == "proxy"))
        div(class = "small-note", style = "margin-top: 6px;",
            strong("Proxy links: "), sum(d$X_link == "proxy" | d$Y_link == "proxy"), " of ", nrow(d),
            " points pair structures whose definitions only overlap or contain one another (proxy); untick 'Allow proxy links' to drop them."),
      if (any(nzchar(d$X_hemispheres) | nzchar(d$Y_hemispheres)))
        div(class = "small-note", style = "margin-top: 6px;",
            strong("Hemispheres: "), sum(nzchar(d$X_hemispheres) | nzchar(d$Y_hemispheres)), " of ", nrow(d),
            " points include a value that is 2 x one hemisphere (doubled, by the source or by this project) or one hemisphere as measured; see the Hemispheres columns of the table and the hover text.")
    )
  })

  output$rc_plot <- plotly::renderPlotly({
    d <- rc_pairs()
    if (!nrow(d)) return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    f <- rc_fit()
    xlab <- input$rc_x; ylab <- input$rc_y
    hover <- paste0(
      "<b>", d$Point, "</b>",
      if (identical(input$rc_mode, "species")) "" else paste0("<br>Species: ", d$Species),
      "<br>X: ", signif(d$X, 4), sr_hemi_suffix(d$X_hemispheres), "  [", d$X_structure, "; ", d$X_link, "]",
      "<br>Y: ", signif(d$Y, 4), sr_hemi_suffix(d$Y_hemispheres), "  [", d$Y_structure, "; ", d$Y_link, "]",
      "<br>X source: ", substr(d$X_sources, 1, 80),
      "<br>Y source: ", substr(d$Y_sources, 1, 80)
    )
    col <- ifelse(d$X_link == "direct" & d$Y_link == "direct", "#1d4ed8", ifelse(d$X_link == "own name" | d$Y_link == "own name", "#6b7280", "#f59e0b"))
    pl <- plotly::plot_ly(
      d, x = ~X, y = ~Y, type = "scatter",
      mode = if (isTRUE(input$rc_labels)) "markers+text" else "markers",
      text = if (isTRUE(input$rc_labels)) d$Point else NULL,
      textposition = if (isTRUE(input$rc_labels)) "top center" else NULL,
      textfont = if (isTRUE(input$rc_labels)) list(size = 10, color = "#374151") else NULL,
      hovertext = hover, hoverinfo = "text",
      marker = list(size = 10, color = col, line = list(color = "#ffffff", width = 1)),
      name = "paired points"
    )
    if (!is.null(f)) {
      xs <- seq(min(d$X), max(d$X), length.out = 100)
      ys <- if (isTRUE(input$rc_log)) 10^(f$intercept + f$slope * log10(xs)) else f$intercept + f$slope * xs
      pl <- pl %>% plotly::add_trace(x = xs, y = ys, type = "scatter", mode = "lines", inherit = FALSE,
        line = list(color = "#b91c1c", width = 2), hoverinfo = "skip",
        name = sprintf("OLS fit (slope %.2f, R\u00b2 %.2f)", f$slope, f$r2))
    }
    ax_type <- if (isTRUE(input$rc_log)) "log" else "linear"
    pl %>% plotly::layout(
      xaxis = list(title = xlab, type = ax_type),
      yaxis = list(title = ylab, type = ax_type),
      legend = list(orientation = "h", y = -0.2),
      margin = list(t = 20)
    )
  })

  output$rc_table <- renderDT({
    d <- rc_pairs()
    if (!nrow(d)) return(datatable(data.frame(Message = "No paired observations.")))
    datatable(
      d %>% transmute(
        Point, Species,
        `X value` = signif(X, 5), `X structure(s)` = X_structure, `X link` = X_link, `X cells` = X_n, `X hemispheres` = X_hemispheres,
        `Y value` = signif(Y, 5), `Y structure(s)` = Y_structure, `Y link` = Y_link, `Y cells` = Y_n, `Y hemispheres` = Y_hemispheres,
        `X sources` = X_sources, `Y sources` = Y_sources
      ),
      rownames = FALSE, filter = "top",
      options = list(pageLength = 15, scrollX = TRUE)
    )
  })

  output$rc_unpaired <- renderUI({
    sc <- rc_scope()
    if (!nrow(sc) || is.null(input$rc_x) || is.null(input$rc_y)) return(NULL)
    x_pts <- unique(sc$Point[sc$VariableKey %in% input$rc_x])
    y_pts <- unique(sc$Point[sc$VariableKey %in% input$rc_y])
    only_x <- setdiff(x_pts, y_pts); only_y <- setdiff(y_pts, x_pts)
    if (!length(only_x) && !length(only_y)) return(NULL)
    tags$details(
      tags$summary(style = "cursor:pointer; font-weight:600; color:#475569;",
        sprintf("Unpaired: %d with X only, %d with Y only (click to show)", length(only_x), length(only_y))),
      if (length(only_x)) p(class = "small-note", strong("X only: "), paste(sort(only_x), collapse = ", ")),
      if (length(only_y)) p(class = "small-note", strong("Y only: "), paste(sort(only_y), collapse = ", ")),
      p(class = "small-note", "A structure measured in both domains under names the anatomy crosswalk does not yet link will appear here on both sides; add the link upstream in _keys/anatomy_crosswalk.csv.")
    )
  })

  output$rc_download <- downloadHandler(
    filename = function() {
      lbl <- if (identical(input$rc_mode, "species")) input$rc_region else input$rc_species
      paste0("TraitExplorer_RegionComparison_", gsub("[^A-Za-z0-9]+", "_", lbl %||% "data"), "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      d <- rc_pairs()
      d$X_variable <- input$rc_x; d$Y_variable <- input$rc_y
      write.csv(d, file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  # ---- Repository Explorer Tab ----
  observeEvent(input$reset_file_filters, {
    updateTextInput(session, "file_search", value = "")
    updateSelectInput(session, "file_extension", selected = "All")
    updateSelectInput(session, "file_year", selected = "All")
    updateCheckboxInput(session, "file_papers_only", value = FALSE)
    updateCheckboxInput(session, "file_public_only", value = FALSE)
  })

  filtered_files <- reactive({
    dat <- rv$index_tbl

    if ((input$file_extension %||% "All") != "All") {
      dat <- filter(dat, extension == input$file_extension)
    }

    if ((input$file_year %||% "All") != "All") {
      dat <- filter(dat, year == input$file_year)
    }

    if (isTRUE(input$file_papers_only)) {
      dat <- filter(dat, is_paper_folder)
    }

    if (isTRUE(input$file_public_only)) {
      dat <- filter(dat, str_detect(relative_path, "(^|/)__Public(/|$)"))
    }

    query <- str_squish(input$file_search %||% "")
    if (nzchar(query)) {
      search_blob <- str_to_lower(paste(dat$relative_path, dat$filename, dat$study_folder, dat$author))
      keep <- match_terms(search_blob, query)
      dat <- dat[keep, , drop = FALSE]
    }

    dat
  })

  output$repo_status <- renderUI({
    dat <- filtered_files()
    tagList(
      strong(format(nrow(dat), big.mark = ",")),
      " matching files in repository",
      tags$br(),
      tags$small("PDFs and publisher supplements are held in a private source repository and are not listed.")
    )
  })

  output$file_table <- renderDT({
    dat <- filtered_files() %>%
      transmute(
        Study = study_folder,
        Author = author,
        Year = year,
        File = filename,
        Type = extension,
        Size_kB = size_kb,
        Folder = folder,
        GitHub = github_url
      )

    datatable(
      dat,
      rownames = FALSE,
      selection = "single",
      escape = FALSE,
      options = list(
        pageLength = 20,
        lengthMenu = c(10, 20, 50, 100),
        scrollX = TRUE,
        autoWidth = TRUE,
        columnDefs = list(
          list(targets = 7, render = JS("function(data){ return '<a href=\"' + data + '\" target=\"_blank\">open</a>'; }"))
        )
      )
    )
  })

  selected_file <- reactive({
    row <- input$file_table_rows_selected
    dat <- filtered_files()
    if (!length(row) || !nrow(dat) || row > nrow(dat)) return(NULL)
    dat[row, , drop = FALSE]
  })

  output$file_details <- renderPrint({
    row <- selected_file()
    if (is.null(row)) {
      cat("Select a file to see its provenance details.
")
      return(invisible())
    }
    print(row %>% select(relative_path, filename, extension, year, author, size_kb, github_url), row.names = FALSE)
  })

  output$download_selected_file <- downloadHandler(
    filename = function() {
      row <- selected_file()
      if (is.null(row)) "selected_file" else row$filename
    },
    content = function(file) {
      row <- selected_file()
      if (is.null(row)) stop("Select a file first.", call. = FALSE)
      cached <- gh_fetch(row$relative_path)
      if (is.null(cached)) stop("Could not download the selected file from GitHub (publisher PDFs and supplements are held in a private repository and cannot be downloaded here).", call. = FALSE)
      ok <- file.copy(cached, file, overwrite = TRUE)
      if (!ok) stop("Could not copy the selected file.", call. = FALSE)
    }
  )

  # ---- Structure Profile tab ----
  nz1 <- function(x) !is.null(x) && length(x) > 0 && !is.na(x[1]) && nzchar(x[1])
  harm <- reactive(rv$harmonized)

  observeEvent(harm(), {
    ch <- harm()$species_choices
    sel <- if (isTRUE(isolate(input$bs_species) %in% ch)) isolate(input$bs_species)
           else if ("Homo sapiens" %in% ch) "Homo sapiens" else unname(ch)[1]
    updateSelectizeInput(session, "bs_species", choices = ch, selected = sel, server = TRUE)
  })
  observeEvent(input$bs_species, {
    req(nz1(input$bs_species))
    h <- harm()
    updateSelectInput(session, "bs_key", choices = sr_keys_for(h$structure_rows, input$bs_species))
    others <- setdiff(unname(h$species_choices), input$bs_species)
    updateSelectizeInput(session, "bs_compare", choices = others, server = TRUE,
                         selected = intersect(isolate(input$bs_compare), others))
  })
  observeEvent(list(input$bs_species, input$bs_key), {
    req(nz1(input$bs_species), nz1(input$bs_key))
    h <- harm()
    refs <- sr_reference_choices(h$values, h$meta, input$bs_species, input$bs_key)
    keep <- if (isTRUE(isolate(input$bs_ref) %in% refs)) isolate(input$bs_ref) else ""
    updateSelectInput(session, "bs_ref", choices = c("Absolute values" = "", refs), selected = keep)
  })

  bs_prof <- reactive({
    req(nz1(input$bs_species), nz1(input$bs_key))
    h <- harm()
    sp <- unique(c(input$bs_species, input$bs_compare))
    p <- sr_profile(h$structure_rows, sp, input$bs_key)
    if (!nrow(p)) return(p)
    if (nz1(input$bs_ref)) {
      ref <- vapply(sp, function(s) sr_reference_value(h$values, h$meta, s, input$bs_ref), numeric(1))
      p$Reference <- input$bs_ref
      p$Reference_value <- unname(ref[p$Species])
      p$Pct_of_reference <- signif(100 * p$Value / p$Reference_value, 4)
    }
    p
  })

  output$bs_status <- renderUI({
    p <- bs_prof()
    if (!nrow(p)) return(span("No structure-level values for this species and measurement."))
    foc <- p[p$Species == input$bs_species, , drop = FALSE]
    n_multi <- length(unique(foc$Structure[foc$Same_structure_rows > 1]))
    tagList(
      strong(em(input$bs_species)), ": ", strong(length(unique(foc$Structure))),
      " structures, values in ", strong(foc$Unit[1]), ", from ", length(unique(foc$Dataset)), " source dataset(s).",
      if (nz1(input$bs_ref)) tagList(" Shown as % of ", code(input$bs_ref), "."),
      if (n_multi) div(class = "conflict-alert", style = "margin-top:8px;",
        strong(n_multi), " structure(s) are reported by more than one variable or dataset; ",
        "they are shown side by side, not averaged. See the Trait Reconciliation tab.")
    )
  })

  output$bs_plot <- plotly::renderPlotly({
    p <- bs_prof()
    validate(need(nrow(p) > 0, "No structure-level values for this species and measurement."))
    pct <- "Pct_of_reference" %in% names(p)
    p$y <- if (pct) p$Pct_of_reference else p$Value
    p <- p[is.finite(p$y) & (!isTRUE(input$bs_log) | p$y > 0), , drop = FALSE]
    validate(need(nrow(p) > 0, "Nothing to plot (no reference value, or no positive values on a log axis)."))
    nser <- tapply(paste(p$Variable, p$Dataset), p$Structure, function(x) length(unique(x)))
    p$Row <- ifelse(nser[p$Structure] > 1, paste0(p$Structure, " [", p$Variable, " | ", dataset_display(p$Dataset, rv$trait_data$dataset_labels), "]"), p$Structure)
    foc <- p[p$Species == input$bs_species, , drop = FALSE]
    rows <- utils::head(unique(foc$Row[order(-foc$y)]), input$bs_top)
    p <- p[p$Row %in% rows, , drop = FALSE]
    p$Row <- factor(p$Row, levels = rev(rows))
    p$hover <- sprintf("%s<br>%s<br>%s: %s %s%s<br>%s", p$Species, p$Row, p$Variable,
                       signif(p$Value, 4), p$Unit, sr_hemi_suffix(sr_hemi_col(p)),
                       dataset_display(p$Dataset, rv$trait_data$dataset_labels))
    plotly::plot_ly(p, x = ~y, y = ~Row, color = ~Species, type = "bar", orientation = "h",
                    text = ~hover, hoverinfo = "text") |>
      plotly::layout(barmode = "group",
                     xaxis = list(title = if (pct) paste0("% of ", input$bs_ref) else p$Unit[1],
                                  type = if (isTRUE(input$bs_log)) "log" else "linear"),
                     yaxis = list(title = ""), margin = list(l = 10), legend = list(orientation = "h"))
  })

  output$bs_table <- renderDT({
    p <- bs_prof()
    if (!nrow(p)) return(datatable(data.frame(Message = "No rows.")))
    p$Same_structure_rows <- NULL
    for (cl in intersect(c("Value", "Min", "Max", "Reference_value"), names(p))) p[[cl]] <- signif(p[[cl]], 5)
    datatable(p, rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE))
  })

  output$bs_matrix <- renderDT({
    req(nz1(input$bs_species))
    m <- sr_species_matrix(harm()$structure_rows, input$bs_species)
    if (!nrow(m)) return(datatable(data.frame(Message = "No structure-level values.")))
    datatable(m, rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE))
  })

  output$bs_download <- downloadHandler(
    filename = function() paste0("TraitExplorer_BrainStructures_", gsub("[^A-Za-z0-9]+", "_", input$bs_species), "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(bs_prof(), file, row.names = FALSE, na = ""),
    contentType = "text/csv"
  )

  # ---- Renamed and retired labels (data repository step 34) ----
  # An old label typed in a search box is searched as the label that serves the trait now, and a note says so.
  # An address ?label=OLD (several: OLD|OLD2) opens Trait Search at that label.
  label_served <- reactive(unique(rv$harmonized$values$Variable))   # a label the table still serves is never rewritten
  note_old_label <- function(id, text) {
    n <- sr_rewrite_label_query(text %||% "", rv$label_register, label_served())$notes
    if (length(n)) showNotification(paste(n, collapse = " "), id = id, type = "message", duration = 15) else removeNotification(id)
  }
  observeEvent(input$trait_search, note_old_label("note_trait_search_label", input$trait_search), ignoreInit = TRUE)
  observeEvent(input$tr_search, note_old_label("note_tr_search_label", input$tr_search), ignoreInit = TRUE)
  open_old_label_url <- function(search) {
    labs <- sr_labels_from_url(search); if (!length(labs)) return(invisible(NULL))
    r <- sr_resolve_labels(labs, rv$label_register, isolate(label_served()))
    for (n in r$note[nzchar(r$note)]) showNotification(n, type = "message", duration = NULL)
    pick <- r$label[1]; if (is.na(pick)) pick <- r$input[1]
    updateTabsetPanel(session, "main_tabs", selected = "Trait Search")
    updateTextInput(session, "trait_search", value = pick)
    invisible(pick)
  }
  observeEvent(session$clientData$url_search, open_old_label_url(session$clientData$url_search), once = TRUE)

  # ---- Trait Reconciliation tab ----
  tr_filtered <- reactive({
    d <- harm()$candidates
    if (!nrow(d)) return(d)
    d <- d[as.character(d$Verdict) %in% input$tr_verdict, , drop = FALSE]
    if (!identical(input$tr_kind, "all")) d <- d[startsWith(d$Group, paste0(input$tr_kind, "|")), , drop = FALSE]
    q <- tolower(trimws(sr_rewrite_label_query(input$tr_search %||% "", rv$label_register, label_served())$query))
    if (nzchar(q)) d <- d[grepl(q, tolower(d$Series_A), fixed = TRUE) | grepl(q, tolower(d$Series_B), fixed = TRUE), , drop = FALSE]
    d
  })

  output$tr_status <- renderUI({
    d <- harm()$candidates
    if (!nrow(d)) return(span("No candidate pairs were found."))
    v <- table(factor(as.character(d$Verdict), levels = SR_VERDICTS))
    tagList(strong(nrow(d)), " candidate pairs in ", length(unique(d$Group)), " groups. ",
            paste(sprintf("%s: %d", names(v), as.integer(v)), collapse = " | "),
            ". ", strong(sum(nzchar(d$Decision_on_record))), " with a decision on record.")
  })

  output$tr_pairs <- renderDT({
    d <- tr_filtered()
    if (!nrow(d)) return(datatable(data.frame(Message = "No candidate pairs match these filters.")))
    d$Group <- NULL; d$Verdict <- as.character(d$Verdict)
    names(d) <- gsub("_", " ", names(d))
    datatable(d, rownames = FALSE, selection = "single", filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })

  tr_sel <- reactive({
    i <- input$tr_pairs_rows_selected; d <- tr_filtered()
    if (!length(i) || !nrow(d) || i > nrow(d)) return(NULL)
    d[i, , drop = FALSE]
  })
  observeEvent(input$tr_pairs_rows_selected, updateTabsetPanel(session, "tr_tabs", selected = "detail"), ignoreInit = TRUE)

  tr_detail <- reactive({
    s <- tr_sel(); req(s); h <- harm()
    sr_pair_detail(h$values, h$meta, s$Series_A, s$Series_B, tol = input$tr_tol / 100)
  })

  output$tr_pair_head <- renderUI({
    s <- tr_sel()
    if (is.null(s)) return(div(class = "status-box", "Select a pair on the Candidate pairs tab."))
    d <- tr_detail()
    tagList(
      p(strong("A: "), code(s$Series_A), br(), strong("B: "), code(s$Series_B)),
      p(strong(as.character(s$Verdict)), " - ", s$Shared_species, " shared species; median B/A = ",
        s$Median_ratio_B_over_A, "; ", sum(d$Status == "DIFFERS"), " species differ by more than ",
        input$tr_tol, "%. Values in ", s$Unit, "."),
      if (nz1(s$Decision_on_record)) div(class = "rule-box", strong("Decision on record: "), s$Decision_on_record)
    )
  })

  output$tr_pair_plot <- plotly::renderPlotly({
    d <- tr_detail()
    d <- d[is.finite(d$Value_A) & is.finite(d$Value_B) & d$Value_A > 0 & d$Value_B > 0, , drop = FALSE]
    validate(need(nrow(d) > 0, "No shared species with positive values; coverage is listed below."))
    rng <- range(c(d$Value_A, d$Value_B))
    plotly::plot_ly(d, x = ~Value_A, y = ~Value_B, color = ~Status, type = "scatter", mode = "markers",
                    text = ~paste0(Species, "<br>B/A = ", Ratio_B_over_A), hoverinfo = "text") |>
      plotly::add_lines(x = rng, y = rng, inherit = FALSE, name = "A = B",
                        line = list(color = "grey", dash = "solid")) |>
      plotly::layout(xaxis = list(title = paste0("A (", tr_sel()$Unit, ")"), type = "log"),
                     yaxis = list(title = paste0("B (", tr_sel()$Unit, ")"), type = "log"))
  })

  output$tr_pair_table <- renderDT({
    datatable(tr_detail(), rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })

  tr_group_series <- reactive({
    s <- tr_sel(); req(s)
    g <- harm()$candidates; g <- g[g$Group == s$Group, , drop = FALSE]
    ser <- unique(c(g$Series_A, g$Series_B))
    n <- vapply(ser, function(x) c(g$Species_A, g$Species_B)[match(x, c(g$Series_A, g$Series_B))], numeric(1))
    ser[order(-n)]
  })
  observeEvent(tr_group_series(), {
    updateSelectizeInput(session, "tr_precedence", choices = tr_group_series(), selected = tr_group_series())
  })
  output$tr_group_head <- renderUI({
    if (is.null(tr_sel())) return(div(class = "status-box", "Select a pair on the Candidate pairs tab."))
    p(class = "small-note",
      "Every variable in this group, one column each. Preferred value takes the first variable in the ",
      "precedence list that has a value for the species, and Taken from names it: a fallback rule, ",
      "not an average. Remove and re-add variables to change the order. Species whose variables ",
      "differ by more than ", input$tr_tol, "% are flagged and listed first.")
  })
  tr_group <- reactive({
    h <- harm(); ser <- tr_group_series()
    prec <- if (length(input$tr_precedence)) input$tr_precedence else ser
    sr_reconciled_view(h$values, h$meta, ser, precedence = prec, tol = input$tr_tol / 100)
  })
  output$tr_group_table <- renderDT({
    d <- tr_group()
    if (!nrow(d)) return(datatable(data.frame(Message = "No values.")))
    num <- vapply(d, is.numeric, logical(1)); d[num] <- lapply(d[num], function(x) signif(x, 6))
    datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })

  output$tr_download_pairs <- downloadHandler(
    filename = function() paste0("TraitExplorer_Reconcile_candidates_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(tr_filtered(), file, row.names = FALSE, na = ""), contentType = "text/csv")
  output$tr_download_pair <- downloadHandler(
    filename = function() paste0("TraitExplorer_Reconcile_pair_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(tr_detail(), file, row.names = FALSE, na = ""), contentType = "text/csv")
  output$tr_download_group <- downloadHandler(
    filename = function() paste0("TraitExplorer_Reconciled_view_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(tr_group(), file, row.names = FALSE, na = ""), contentType = "text/csv")
}

shinyApp(ui, server)
