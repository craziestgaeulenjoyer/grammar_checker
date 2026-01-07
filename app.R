library(shiny)
library(DBI)
library(RPostgres)
library(stringi)
library(httr)
library(jsonlite)

# -----------------------------
# BASIC CLEANUP (LAST STEP)
# -----------------------------
correct_text_basic <- function(text) {
  if (is.null(text) || nchar(trimws(text)) == 0) return("")
  
  text <- stri_trim_both(text)
  text <- gsub("\\s+", " ", text)
  text <- gsub("\\s+([,.!?;:])", "\\1", text)
  text <- gsub("([,.!?;:])([^\\s])", "\\1 \\2", text)
  
  sentences <- unlist(strsplit(text, "(?<=[.!?])\\s+", perl = TRUE))
  sentences <- sapply(sentences, function(s)
    paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
  )
  
  text <- paste(sentences, collapse = " ")
  if (!grepl("[.!?]$", text)) text <- paste0(text, ".")
  text
}

# -----------------------------
# SPELLING FIXES
# -----------------------------
fix_spelling <- function(text) {
  
  rules <- c(
    # Education
    "studing"    = "studying",
    "studding"  = "studying",
    "collge"    = "college",
    "colege"    = "college",
    "colleg"    = "college",
    "universit" = "university",
    "univeristy"= "university",
    
    # TRUE misspellings only
    "realy"     = "really",
    "definately"= "definitely",
    "basicly"   = "basically",
    "probly"    = "probably",
    
    # Subjects
    "eglish"    = "English",
    "scince"    = "science",
    "enviroment"= "environment",
    
    # Verbs
    "lern"      = "learn",
    "teached"   = "taught",
    "speek"     = "speak",
    "writting"  = "writing",
    
    # Connectors
    "becuse"    = "because",
    "becoz"     = "because",
    "alot"      = "a lot"
  )
  
  for (w in names(rules)) {
    text <- gsub(
      paste0("\\b", w, "\\b"),
      rules[[w]],
      text,
      ignore.case = TRUE
    )
  }
  
  text
}

# -----------------------------
# ADVERB / ADJECTIVE FIXES
# -----------------------------
fix_adverbs <- function(text) {
  
  rules <- list(
    "\\breal (want|like|need|hope|think|try|believe|feel)\\b" =
      "really \\1",
    
    "\\bquick (run|learn|finish|do)\\b" =
      "quickly \\1",
    
    "\\bbad (hurt|feel|need)\\b" =
      "badly \\1",
    
    "\\bstrong (believe|feel)\\b" =
      "strongly \\1"
  )
  
  for (p in names(rules)) {
    text <- gsub(p, rules[[p]], text, ignore.case = TRUE)
  }
  
  text
}

# -----------------------------
# VERB + PREPOSITION FIXES (IMPORTANT)
# -----------------------------
fix_verb_prepositions <- function(text) {
  
  # GO + destination → GO TO
  destinations <- c(
    "school","college","university","work","home","market",
    "office","hospital","church","mall","park","store","library"
  )
  
  for (d in destinations) {
    text <- gsub(
      paste0("\\bgo ", d, "\\b"),
      paste("go to", d),
      text,
      ignore.case = TRUE
    )
  }
  
  # LISTEN → listen to
  text <- gsub("\\blisten ([A-Za-z]+)\\b", "listen to \\1", text, ignore.case = TRUE)
  
  # APPLY → apply for
  text <- gsub("\\bapply ([A-Za-z]+)\\b", "apply for \\1", text, ignore.case = TRUE)
  
  # DEPEND → depend on
  text <- gsub("\\bdepend in\\b", "depend on", text, ignore.case = TRUE)
  
  # DISCUSS (no preposition)
  text <- gsub("\\bdiscuss about\\b", "discuss", text, ignore.case = TRUE)
  
  # MARRIED → married to
  text <- gsub("\\bmarried with\\b", "married to", text, ignore.case = TRUE)
  
  # GOOD / BAD / INTERESTED
  text <- gsub("\\bgood ([A-Za-z]+)\\b", "good at \\1", text, ignore.case = TRUE)
  text <- gsub("\\bbad ([A-Za-z]+)\\b", "bad at \\1", text, ignore.case = TRUE)
  text <- gsub("\\binterested ([A-Za-z]+)\\b", "interested in \\1", text, ignore.case = TRUE)
  
  text
}

# -----------------------------
# QUESTIONS FIX
# -----------------------------

fix_questions <- function(text) {
  
  text <- gsub(
    "\\bis ([a-z]+) real\\b",
    "is that \\1 real",
    text,
    ignore.case = TRUE
  )
  
  text <- gsub(
    "\\bare ([a-z]+s) real\\b",
    "are those \\1 real",
    text,
    ignore.case = TRUE
  )
  
  text
}

# -----------------------------
# CONTINUOUS TENSE FIX
# -----------------------------
fix_continuous_tense <- function(text) {
  text <- gsub("\\bI ([a-z]+ing)\\b", "I am \\1", text, ignore.case = TRUE)
  text <- gsub("\\bHe ([a-z]+ing)\\b", "He is \\1", text, ignore.case = TRUE)
  text <- gsub("\\bShe ([a-z]+ing)\\b", "She is \\1", text, ignore.case = TRUE)
  text <- gsub("\\bWe ([a-z]+ing)\\b", "We are \\1", text, ignore.case = TRUE)
  text <- gsub("\\bThey ([a-z]+ing)\\b", "They are \\1", text, ignore.case = TRUE)
  text
}

# -----------------------------
# MISSING "BE" VERB
# -----------------------------
fix_missing_be <- function(text) {
  rules <- list(
    "\\bI tired\\b" = "I am tired",
    "\\bI happy\\b" = "I am happy",
    "\\bHe interested\\b" = "He is interested",
    "\\bShe interested\\b" = "She is interested"
  )
  
  for (p in names(rules)) {
    text <- gsub(p, rules[[p]], text, ignore.case = TRUE)
  }
  text
}

# -----------------------------
# LANGUAGE TOOL API
# -----------------------------
languagetool_check <- function(text) {
  res <- tryCatch(
    POST(
      "https://api.languagetool.org/v2/check",
      body = list(text = text, language = "en-US"),
      encode = "form",
      timeout(10)
    ),
    error = function(e) NULL
  )
  
  if (is.null(res) || res$status_code != 200) return(text)
  
  parsed <- fromJSON(content(res, "text"), simplifyVector = FALSE)
  corrected <- text
  
  for (m in rev(parsed$matches)) {
    if (length(m$replacements) > 0) {
      corrected <- paste0(
        substr(corrected, 1, m$offset),
        m$replacements[[1]]$value,
        substr(corrected, m$offset + m$length + 1, nchar(corrected))
      )
    }
  }
  corrected
}

# -----------------------------
# TEXT ANALYSIS
# -----------------------------
analyze_text <- function(text) {
  words <- unlist(strsplit(text, "\\s+"))
  sentences <- unlist(strsplit(text, "[.!?]+"))
  avg_len <- ifelse(length(words) > 0, mean(nchar(words)), 0)
  
  readability <- if (avg_len <= 4) "Simple"
  else if (avg_len <= 6) "Moderate"
  else "Complex"
  
  data.frame(
    Metric = c("Word count","Character count","Sentence count","Average word length","Readability"),
    Value = c(length(words), nchar(text), length(sentences), round(avg_len,2), readability)
  )
}

# -----------------------------
# UI
# -----------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { 
        background:#f5f7fb; 
        font-family:'Segoe UI'; 
      }

      .card { 
        background:white; 
        padding:20px; 
        border-radius:12px;
        box-shadow:0 8px 20px rgba(0,0,0,.05); 
        margin-bottom:20px; 
      }

      .btn-primary { 
        background:#2563eb; 
        border:none; 
        border-radius:8px; 
      }

      textarea { 
        border-radius:8px !important; 
      }

      textarea[readonly] {
        pointer-events: none;  
        background-color: #f9fafb;
        color: #111827;
        cursor: default;
      }
    "))
  ),
  
  fluidRow(
    column(12, align="center", h1("Grammar & Writing Style Checker"))
  ),
  
  fluidRow(
    column(
      5,
      div(class="card",
          h4("Enter text"),
          textAreaInput(
            "input_text",
            NULL,
            rows = 6,
            placeholder = "e.g. i realy want to go college"
          ),
          actionButton("check", "Check Grammar", class = "btn-primary")
      )
    ),
    
    column(
      7,
      div(class="card",
          h4("Corrected text"),
          verbatimTextOutput("corrected_text", placeholder = TRUE)
      ),
      div(class="card",
          h4("Text analysis"),
          tableOutput("analysis")
      )
    )
  )
)

# -----------------------------
# SERVER
# -----------------------------
server <- function(input, output, session) {
  observeEvent(input$check, {
    req(input$input_text)
    
    t <- input$input_text
    t <- fix_spelling(t)         
    t <- fix_adverbs(t)           
    t <- fix_verb_prepositions(t)
    t <- fix_questions(t)         
    t <- fix_continuous_tense(t)
    t <- fix_missing_be(t)
    t <- languagetool_check(t)   
    t <- correct_text_basic(t)   
    
    output$corrected_text <- renderText({
      t
    })
    output$analysis <- renderTable(analyze_text(t), striped = TRUE)
  })
}

shinyApp(ui, server)
