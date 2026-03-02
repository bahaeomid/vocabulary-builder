#load required libraries
library(shiny)
library(xml2)
library(tidyverse)
library(stringi)
library(tools)

# Increase file upload limit to 100 MB
options(shiny.maxRequestSize = 100*1024^2)  # size in bytes

#UI Details
ui <- fluidPage(
  titlePanel("📖 Vocabulary Builder"),
  
  tags$head(
    tags$style(HTML("
      .nav-tabs > li > a { padding: 6px 10px !important; font-size: 15px; border-radius: 10px 10px 0 0; }
      .nav-tabs { overflow-x: auto; white-space: nowrap; flex-wrap: nowrap;height: 36px !important;line-height: 1.2 !important; margin-bottom: 0; }
      .nav-tabs > li { float: none; display: inline-block; }
      .emoji-legend { display: flex; gap: 10px; margin-top: 5px; font-size: 13px; align-items: center; }
      .emoji-box { display: flex; align-items: center; gap: 3px; }
      .bullet-list { margin-left: 15px; line-height: 1.4em; }
      .related-link { display:inline-block; padding:2px 5px; border:1px solid #ddd; border-radius:4px; background-color:#fefefe; text-decoration:none; color:black; margin-bottom:3px; }
      .related-link:hover, .related-link:active { text-decoration: underline; background-color:#f0f0f0; cursor:pointer; }
      .copy-btn { border:none; background:none; cursor:pointer; font-size:12px; padding:0 2px; margin-left:3px; vertical-align:middle; }
      .main-panel-content { max-height: none; overflow-y: visible; }
      .active-indicator { position: fixed; bottom: 10px; left: 10px; width: 8px; height: 8px; border-radius: 50%; background-color: #bbb; transition: background-color 0.3s; z-index: 9999; }
      .comment-section { font-size:0.9em; background-color:#fff; border-radius:6px; border:1px solid #ddd; padding:8px; }
      .comment-header { font-weight:bold; margin-left:10px; cursor:pointer; }
      .comment-bullet { margin-left:15px; font-style:italic; font-size:0.9em; color:#555; }
      @media (max-width: 600px) {
        .nav-tabs > li > a { font-size: 13px; padding: 4px 8px !important; }
        .related-link { font-size: 12px; padding:1px 3px; }
        .bullet-list { margin-left: 10px; }
      }
    ")),
    tags$script(HTML("
  function copyWord(text, btn) {
    navigator.clipboard.writeText(text).then(function() {
      var original = btn.innerHTML;
      btn.innerHTML = '✅';
      setTimeout(function(){ btn.innerHTML = original; }, 800);
    }).catch(function(err){ console.log('Failed to copy: ', err); });
  }

  function toggleComments(id) {
    var el = document.getElementById(id);
    if(el.style.display === 'none') el.style.display = 'block';
    else el.style.display = 'none';
  }

  function pronounceWord(word) {
    if ('speechSynthesis' in window) {
      var msg = new SpeechSynthesisUtterance(word);
      msg.lang = 'en-US';
      window.speechSynthesis.speak(msg);
    } else {
      alert('Sorry, your browser does not support text-to-speech.');
    }
  }

  setInterval(function() {
    if (typeof Shiny !== 'undefined') {
      Shiny.setInputValue('keep_alive', new Date().getTime(), {priority: 'event'});
      var el = document.getElementById('active_dot');
      if(el) { el.style.backgroundColor = '#4CAF50'; setTimeout(function(){ el.style.backgroundColor = '#bbb'; }, 500); }
    }
  }, 30000);
  
    // Prevent Brave/Android from suspending the page
  let wakeLock = null;
  async function requestWakeLock() {
    try {
      if ('wakeLock' in navigator) {
        wakeLock = await navigator.wakeLock.request('screen');
        console.log('WakeLock active');
      }
    } catch (err) {
      console.log('WakeLock error:', err);
    }
  }
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState === 'visible') requestWakeLock();
    else if (wakeLock) { wakeLock.release(); wakeLock = null; }
  });
  requestWakeLock();
  
"))
    
  ),
  
  sidebarLayout(
    sidebarPanel(
      # Custom label area
      tags$div(
        tags$label("📤 Upload Your HTML File"),
        tags$div(
          style = "font-size: 0.8em; font-style: italic; color: #777; margin-top: -4px; margin-left: 4px; margin-bottom: 4px;",
          HTML('(Click <a href="https://www.notion.so/Vocabulary-Builder-10a64bc18fb280c5a9e8d065c88f6c2f?source=copy_link"
             target="_blank" style="color:#4da6ff; text-decoration:none; font-weight:500;">here</a> to export from Notion)')
        )),
      fileInput("html_file", NULL, accept = ".html"),
      uiOutput("category_selector_ui"),
      br(),
      # Word dropdown with next/prev buttons
      uiOutput("word_selector_ui"),
      br(),
      # Word count below dropdown
      htmlOutput("word_count_ui"),
      br(),
      uiOutput("emoji_legend_ui"),
      br(),
      htmlOutput("process_status"),
      uiOutput("unmatched_ui"),
      br(),
      verbatimTextOutput("debug_log")
    ),
    mainPanel(
      div(class="main-panel-content", uiOutput("word_info"))
    )
  ),
  div(id="active_dot", class="active-indicator")
)

#server details
server <- function(input, output, session) {
  
  # ---- Initiation ----
  # Automatically find the first HTML file in the data folder
  app_dir <- "data"
  html_files <- list.files(app_dir, pattern = "\\.html$", full.names = TRUE)
  local_html_path <- if(length(html_files) > 0) html_files[1] else NULL
  
  #Reactive storage
  vocab_data <- reactiveVal(NULL)
  debug_log <- reactiveVal("")
  auto_load_done <- reactiveVal(FALSE)
  is_uploaded_flag <- reactiveVal(FALSE)
  unmatched_highlights <- reactiveVal(character(0))
  status_msg <- reactiveVal("")
  output$process_status <- renderUI({ HTML(status_msg()) })
  
  # ---- Helper functions ----
  normalize_text <- function(x) {
    x %>%
      str_replace_all("\u00A0", " ") %>%
      str_replace_all("[[:punct:]]+$", "") %>%
      str_squish() %>%
      str_to_lower()
  }
  
  normalize_for_match <- function(x) {
    x[is.na(x)] <- ""
    x <- as.character(x)
    x <- tolower(x)
    x <- str_replace_all(x, "[\\u00A0\\u200B\\t\\r\\n]", " ")
    x <- str_squish(x)
    x <- str_replace_all(x, "^[[:punct:]]+|[[:punct:]]+$", "")
    x
  }
  
  is_single_word <- function(w) {
    !str_detect(w, ",|/|\\s+vs\\.?|\\s+and\\s+|&|\\(|\\)")
  }
  
  # ---- Core processing function ----
  #define a function to process html files
  process_html_file <- function(file_path) {
    vocab_data(NULL)
    debug_log("")
    unmatched_highlights(character(0))
    
    tryCatch({
      #progress bar indicator
      withProgress(message = "⚙️ Processing file...", value = 0, {
        html_doc <- read_html(file_path)
        
        # Progress Stage 1: Scanning file
        incProgress(0.05, detail = "📖 Reading file...")
        Sys.sleep(0.1)
        
        word_details <- xml_find_all(html_doc, "//details//div[@class='indented']//ul[@class='toggle']/li/details")
        n_words <- length(word_details)
        if (n_words == 0) stop("No words found in file.")
        
        # Progress Stage 2: Extracting words
        incProgress(0.1, detail = paste0("✏️ Found ", n_words, " words. Extracting details..."))
        Sys.sleep(0.1)
        
        #extracting and storing data (words) in variables
        word_names_orig <- character(n_words)
        definitions <- vector("list", n_words)
        examples <- vector("list", n_words)
        related_words_orig <- vector("list", n_words)
        categories <- character(n_words)
        
        # Progress Stage 3: Loop through words (looping through each word to extract additional information)
        for (i in seq_along(word_details)) {
          if (i %% 20 == 0 || i == n_words) {
            incProgress(i / n_words, detail = paste("🔧 Processing record", i, "of", n_words))
          }
          
          categories[i] <- tryCatch({ xml_text(xml_find_first(word_details[i], ".//preceding::h2[1]")) }, error = function(e) "") %||% ""
          word_names_orig[i] <- tryCatch({ xml_text(xml_find_first(word_details[i], ".//summary")) }, error = function(e) "") %||% ""
          
          bullets <- tryCatch({ xml_text(xml_find_all(word_details[i], ".//ul/li")) }, error = function(e) character(0))
          
          defs <- exs <- rels <- c()
          for (b in bullets) {
            if (str_starts(b, "Example")) exs <- c(exs, str_remove(b, "^Example:?\\s*"))
            else if (str_starts(b, "Variants & Related Words")) rels <- c(rels, str_remove(b, "^Variants & Related Words:?\\s*"))
            else defs <- c(defs, b)
          }
          
          definitions[[i]] <- paste(defs, collapse = "\n")
          examples[[i]] <- paste(exs, collapse = "\n")
          related_words_orig[[i]] <- if(length(rels) == 0) character(0) else str_split(paste(rels, collapse = ", "), ",\\s*")[[1]]
        }
        
        # Progress Stage 4: Finished
        incProgress(1, detail = "✅ Processing complete")
        Sys.sleep(0.1)  # optional, so user sees it
        
        #storing all of the above into a complete tibble
        df <- tibble(
          Category = categories,
          Word_orig = word_names_orig,
          Definition = definitions,
          Example = examples,
          Related_Words_orig = map(related_words_orig, ~ .x)
        ) %>%
          mutate(
            Word_norm = normalize_for_match(Word_orig),
            Related_List_norm = map(Related_Words_orig, ~ normalize_for_match(.x))
          )
        
        #extract categories and subcategories for words and add to the tibble
        cat_split <- str_split(df$Category, "\\|")
        df <- df %>%
          mutate(
            Category_High = map_chr(cat_split, ~ str_trim(.x[1])),
            Category_Low = map_chr(cat_split, ~ ifelse(length(.x)>1, str_trim(.x[2]), ""))
          )
        
        #extract comments for words, where applicable
        inline_comments_node <- html_doc %>%
          xml_find_first("//details[summary[contains(text(), 'Inline comments')]]")
        
        #initialize a new column in the tibble
        df$My_Commentary <- vector("list", nrow(df))
        
        #text in the tibble now being normalized 
        word_norm <- normalize_text(df$Word_orig)
        def_norm  <- sapply(df$Definition, function(x) normalize_text(paste(unlist(x), collapse=" ")))
        ex_norm   <- sapply(df$Example,    function(x) normalize_text(paste(unlist(x), collapse=" ")))
        rel_norm  <- sapply(df$Related_Words_orig, function(x) normalize_text(paste(unlist(x), collapse=" ")))
        
        block_nodes <- inline_comments_node %>%
          xml_find_all(".//p[b[contains(., 'Block text')]]")
        unmatched <- character(0)
        
        #matching algorithm for words against comments
        for (block in block_nodes) {
          highlight_word <- block %>% xml_find_first(".//mark") %>% xml_text(trim=TRUE)
          if (is.na(highlight_word) || highlight_word=="") next
          
          li_node <- block %>% xml_parent() %>% xml_parent()
          comment_divs <- li_node %>% xml_find_all(".//div[not(.//span[@class='user'])]")
          
          comment_lines <- c()
          for (div in comment_divs) {
            inner_html <- as.character(div)
            inner_html <- gsub("^<div[^>]*>|</div>$", "", inner_html)
            lines <- unlist(strsplit(inner_html, "<br\\s*/?>", perl=TRUE))
            lines <- stri_replace_all_regex(lines, "<[^>]+>", "")
            lines <- str_squish(lines)
            lines <- lines[lines != ""]
            comment_lines <- c(comment_lines, lines)
          }
          
          comment_html <- if(length(comment_lines)>0) {
            paste0(
              "<div style='margin-bottom:6px;'>",
              "<div class='comment-header'>💭 ", highlight_word, "</div>",
              "<ul style='margin-left:15px;'>",
              paste0("<li class='comment-bullet'>", comment_lines, "</li>", collapse=""),
              "</ul></div>"
            )
          } else NULL
          
          highlight_lower <- normalize_text(highlight_word)
          matches <- which(
            word_norm == highlight_lower |
              stri_detect_regex(rel_norm, paste0("\\b", highlight_lower, "\\b"))
          )
          if(length(matches)==0) {
            matches <- which(
              stri_detect_regex(def_norm, paste0("\\b", highlight_lower, "\\b")) |
                stri_detect_regex(ex_norm, paste0("\\b", highlight_lower, "\\b"))
            )
          }
          
          if(length(matches)>0) {
            for(row in matches) df$My_Commentary[[row]] <- c(df$My_Commentary[[row]], comment_html)
          } else {
            unmatched <- c(unmatched, highlight_word)
            unmatched_highlights(unmatched)
          }
        }
        
        vocab_data(df)
        
        main_words <- df$Word_norm[df$Word_norm != ""]
        related_words <- unlist(df$Related_List_norm)
        related_words <- related_words[related_words != ""]
        all_words <- unique(c(main_words, related_words))
        
        stats_html <- paste0(
          "<b>", length(unique(main_words)), "</b> unique main words.<br>",
          "<b>", length(unique(related_words)), "</b> unique related words.<br>",
          "<b>", length(all_words), "</b> total unique words<br><br>"
        )
        
        ## build collapsible file-details box (green tick) and set as status_msg
        # determine the date label based on source
        if (is_uploaded_flag()) {
          file_date_line <- "<b>File Download Date:</b> Today"
        } else {
          file_name <- basename(file_path)
          file_date <- stringr::str_extract(file_name, "\\d{2}-\\d{2}-\\d{4}")
          if (!is.na(file_date)) {
            file_date_line <- paste0("<b>File Download Date:</b> ", file_date)
          } else {
            file_date_line <- "<b>File Download Date:</b> (unknown)"
          }
        }
        
        file_box_html <- paste0(
          "<div style='margin-top:10px; border:1px solid #c8e6c9; border-radius:6px; background-color:#e8f5e9; font-size:0.95em;'>",
          "<div style='padding:8px; cursor:pointer; font-weight:600; color:#2e7d32;' ",
          "onclick=\"var el=document.getElementById('file_info'); el.style.display=(el.style.display==='none')?'block':'none';\">",
          "✅ Click to View File Details</div>",
          "<div id='file_info' style='display:none; padding:8px; border-top:1px solid #c8e6c9;'>",
          file_date_line, "<br><br>",   # 👈 adds your “File Download Date” line and space
          stats_html,
          "</div>",
          "</div>"
        )
        
        status_msg(file_box_html)
        
      })
      
    }, 
    error = function(e) {
      status_msg(
        paste0(
          "<div style='background-color:#ff7961; color:white; font-weight:600; font-size:0.9em;",
          " padding:6px 10px; border-radius:4px; text-align:left;'>",
          "<span style='font-size:1.1em;'>❌</span> Processing failed: ", 
          e$message,
          "</div>"
        )
      )
      #debug_log(e$message)
    }
    )
  }
  
  #Observer for Auto-loading local HTML if it exists
  observe({
    # Only run auto-load if user hasn't uploaded and it's not done yet
    if (!is_uploaded_flag() && !auto_load_done()) {
      
      # Clear previous status
      status_msg("")
      
      withProgress(message = "🔎 Checking for file...", value = 0, {
        Sys.sleep(0.1) # tiny pause for UI to render
        
        # Check if local_html_path is NULL or file doesn't exist
        if (is.null(local_html_path) || !file.exists(local_html_path)) {
          incProgress(1, detail = "❌ No local HTML file found. Please upload one!")
          Sys.sleep(1)
          
          # persistent status message
          status_msg(
            "<div style='background-color:#ff7961; color:white; font-weight:600; font-size:0.9em; 
           padding:6px 10px; border-radius:4px; text-align:left;'>
           <span style='font-size:1.1em;'>❌</span> No local HTML file found. Please upload one!
         </div>"
          )
          
        } else {
          auto_load_done(TRUE)
          
          # Step 1: show "Found..." briefly
          incProgress(0.5, detail = "✅ File found")
          Sys.sleep(0.1)
          
          # Step 2: show filename
          incProgress(0.5, detail = paste0("📄 ", tools::file_path_sans_ext(basename(local_html_path))))
          Sys.sleep(0.1)
          
          # Start detailed processing
          process_html_file(local_html_path)
        }
      })
    }
  })
  
  
  
  #Observer for user-uploaded files
  observeEvent(input$html_file, {
    is_uploaded_flag(TRUE)
    auto_load_done(TRUE)
    status_msg("")
    
    tryCatch({
      # Quick progress for upload
      withProgress(message = "📤 New file uploaded", value = 0, {
        Sys.sleep(0.1)
      })
      
      process_html_file(input$html_file$datapath)
      
    }, error = function(e) {
      # consistent error message
      status_msg(
        paste0(
          "<div style='background-color:#ff7961; color:white; font-weight:600; font-size:0.9em;",
          " padding:6px 10px; border-radius:4px; text-align:left;'>",
          "<span style='font-size:1.1em;'>❌</span> ", e$message,
          "</div>"
        )
      )
      debug_log(e$message)
    })
  })
  
  
  
  # Category + Subcategory dropdowns
  output$category_selector_ui <- renderUI({
    req(vocab_data())
    df <- vocab_data()
    tagList(
      selectizeInput("selected_highcat", "📂 Category",
                     choices = c("All", sort(unique(df$Category_High))), selected="All", multiple=FALSE),
      selectizeInput("selected_lowcat", "🗃️ Subcategory",
                     choices = c("All", sort(unique(df$Category_Low))), selected="All", multiple=FALSE)
    )
  })
  
  observe({
    df <- vocab_data()
    req(df)
    highcat <- input$selected_highcat
    lowcat_choices <- if(is.null(highcat) || highcat=="All") {
      c("All", sort(unique(df$Category_Low)))
    } else {
      c("All", sort(unique(df$Category_Low[df$Category_High==highcat])))
    }
    updateSelectizeInput(session, "selected_lowcat", choices=lowcat_choices, selected="All", server=TRUE)
  })
  
  # Word dropdown with Next/Prev buttons
  output$word_selector_ui <- renderUI({
    req(vocab_data())
    
    fluidRow(
      column(2, style="padding-right:0;",
             actionButton("prev_word", "", icon = icon("arrow-left"), 
                          style="width:100%; padding:6px 0; background-color:#4da6ff; color:white; border:none; border-radius:6px;")),
      column(8, style="padding:0 5px;",
             selectizeInput("selected_word", NULL,
                            choices = NULL, multiple=FALSE,
                            options = list(placeholder="Search for a word...", 
                                           maxOptions=200,create = TRUE) # allows entering words not in the list
             )
      ),
      column(2, style="padding-left:0;",
             actionButton("next_word", "", icon = icon("arrow-right"),
                          style="width:100%; padding:6px 0; background-color:#4da6ff; color:white; border:none; border-radius:6px;"))
    )
  })
  
  # Update word dropdown based on filters
  observe({
    df <- vocab_data()
    req(df)
    filtered <- df
    if(!is.null(input$selected_highcat) && input$selected_highcat!="All") filtered <- filtered %>% filter(Category_High==input$selected_highcat)
    if(!is.null(input$selected_lowcat) && input$selected_lowcat!="All") filtered <- filtered %>% filter(Category_Low==input$selected_lowcat)
    
    main_norm <- filtered$Word_norm[filtered$Word_norm != ""]
    main_orig <- filtered$Word_orig[filtered$Word_norm != ""]
    related_norm <- unlist(filtered$Related_List_norm)
    related_orig <- unlist(filtered$Related_Words_orig)
    
    all_norm <- c(main_norm, related_norm)
    all_orig <- c(main_orig, related_orig)
    mapping <- setNames(all_norm, all_orig)
    
    updateSelectizeInput(session, "selected_word", choices=mapping,
                         selected= NULL, server=TRUE)
  })
  
  # Next/Prev button logic
  observeEvent(input$next_word, {
    req(input$selected_word)
    df <- vocab_data()
    filtered <- df
    if(!is.null(input$selected_highcat) && input$selected_highcat!="All") filtered <- filtered %>% filter(Category_High==input$selected_highcat)
    if(!is.null(input$selected_lowcat) && input$selected_lowcat!="All") filtered <- filtered %>% filter(Category_Low==input$selected_lowcat)
    
    main_norm <- filtered$Word_norm[filtered$Word_norm != ""]
    related_norm <- unlist(filtered$Related_List_norm)
    all_words <- c(main_norm, related_norm)
    all_words <- unique(all_words)
    
    idx <- match(input$selected_word, all_words)
    new_idx <- ifelse(is.na(idx) || idx == length(all_words), 1, idx+1)
    updateSelectizeInput(session, "selected_word", selected = all_words[new_idx])
  })
  
  observeEvent(input$prev_word, {
    req(input$selected_word)
    df <- vocab_data()
    filtered <- df
    if(!is.null(input$selected_highcat) && input$selected_highcat!="All") filtered <- filtered %>% filter(Category_High==input$selected_highcat)
    if(!is.null(input$selected_lowcat) && input$selected_lowcat!="All") filtered <- filtered %>% filter(Category_Low==input$selected_lowcat)
    
    main_norm <- filtered$Word_norm[filtered$Word_norm != ""]
    related_norm <- unlist(filtered$Related_List_norm)
    all_words <- c(main_norm, related_norm)
    all_words <- unique(all_words)
    
    idx <- match(input$selected_word, all_words)
    new_idx <- ifelse(is.na(idx) || idx == 1, length(all_words), idx-1)
    updateSelectizeInput(session, "selected_word", selected = all_words[new_idx])
  })
  
  # Word position display below dropdown
  output$word_count_ui <- renderUI({
    req(vocab_data(), input$selected_word)
    
    df <- vocab_data()
    filtered <- df
    if(!is.null(input$selected_highcat) && input$selected_highcat!="All") filtered <- filtered %>% filter(Category_High==input$selected_highcat)
    if(!is.null(input$selected_lowcat) && input$selected_lowcat!="All") filtered <- filtered %>% filter(Category_Low==input$selected_lowcat)
    
    main_norm <- filtered$Word_norm[filtered$Word_norm != ""]
    related_norm <- unlist(filtered$Related_List_norm)
    all_words <- unique(c(main_norm, related_norm))
    
    idx <- match(input$selected_word, all_words)
    idx <- ifelse(is.na(idx), 1, idx)
    
    progress_pct <- round((idx / length(all_words)) * 100)
    
    tags$div(
      style = "position: relative; width: 100%; height: 20px; margin-top:5px; margin-bottom:5px; background-color: #eee; border-radius: 10px;",
      tags$div(
        style = paste0("position:absolute; left:0; top:0; height:100%; width:", progress_pct, "%; background-color: #7ec0ff; border-radius:10px; transition: width 0.3s;")
      ),
      tags$div(
        style = "position: relative; text-align: center; font-weight: bold; color: #333; line-height:20px;",
        paste0("Word ", idx, " of ", length(all_words))
      )
    )
  })
  
  output$emoji_legend_ui <- renderUI({
    req(input$selected_word)
    div(class="emoji-legend",
        div(class="emoji-box", "🟢 Main"),
        div(class="emoji-box", "🟠 Selected Related")
    )
  })
  
  output$unmatched_ui <- renderUI({
    highlights <- unmatched_highlights()
    if (length(highlights) == 0) return(NULL)
    
    div(
      style = "margin-top:10px; border:1px solid #ef9a9a; border-radius:6px; background-color:#ffebee; font-size:0.95em;",
      tags$div(
        style = "padding:8px; cursor:pointer; font-weight:600; color:#c62828; display:flex; align-items:center;",
        onclick = "var el=document.getElementById('unmatched_content'); el.style.display=(el.style.display==='none')?'block':'none';",
        HTML("<span style='font-size:1.2em; margin-right:6px;'>⚠️</span> Click to View Unmatched Comments")
      ),
      div(
        id = "unmatched_content",
        style = "display:none; padding:8px; border-top:1px solid #ef9a9a; line-height:1.3em;",
        HTML(paste(highlights, collapse = ', '))
      )
    )
  })
  
  output$word_info <- renderUI({
    req(input$selected_word)
    df <- vocab_data()
    req(df)
    selected_norm <- input$selected_word
    
    matches <- df %>% filter(Word_norm==selected_norm | map_lgl(Related_List_norm, ~ selected_norm %in% .x)) %>% mutate(is_main=Word_norm==selected_norm) %>% arrange(desc(is_main))
    
    #handle words that do not exist in the Vocabular Builder repository (redirect the user to external link)
    if(nrow(matches) == 0) {
      
      # Prepare external link
      word <- URLencode(tolower(selected_norm), reserved = TRUE)
      dict_link <- paste0("https://www.merriam-webster.com/dictionary/", word)
      
      # Local copy of all words for approximate matching (safe, doesn't overwrite other variables)
      local_all_words <- c(df$Word_norm, unlist(df$Related_List_norm))
      
      # Find close matches (10% max difference)
      close_matches <- agrep(selected_norm, local_all_words, max.distance = 0.2, value = TRUE, ignore.case = TRUE)
      
      # Build clickable suggestion buttons if there are any close matches
      if(length(close_matches) > 0) {
        suggestion_html <- paste0(
          '<button type="button" class="btn btn-sm" style="margin:2px; background-color:#f0f8ff; border:1px solid #7ec0ff; border-radius:4px; color:#00796b;" ',
          'onclick="Shiny.setInputValue(\'selected_word\', \'', close_matches, '\', {priority:\'event\'});">',
          close_matches, '</button>'
        )
        suggestion_html <- paste(suggestion_html, collapse=" ")
        suggestion_line <- paste0("Potential matches: ", suggestion_html, "<br><br>")
      } else {
        suggestion_line <- ""
      }
      
      # Determine whether to prepend "Or" to the Merriam-Webster link
      dict_intro <- if(suggestion_line=="") "Look it up on " else "Or look it up on "
      
      # Return HTML for unmatched word section
      return(HTML(paste0(
        "<div style='padding:12px; border:1px solid #f5c2c7; border-radius:6px; background-color:#fff0f0;'>",
        "<strong style='color:#c62828;'>⚠️ No matches found for <strong><u>", selected_norm, "</u></strong> in the Vocabulary Builder.</strong><br><br>",
        suggestion_line,
        dict_intro,
        "<a href='", dict_link, "' target='_blank' style='color:#2e7d32; font-weight:bold; text-decoration:none;'>📖 Merriam-Webster</a>",
        "</div>"
      )))
    }
    
    #tabset panel
    tabs <- lapply(seq_len(nrow(matches)), function(i) {
      row <- matches[i,]
      is_main_here <- (row$Word_norm==selected_norm)
      title_label <- if(is_main_here) paste0("🟢 ", row$Word_orig) else paste0("🟠 ", row$Word_orig)
      
      all_words <- c(row$Word_orig, row$Related_Words_orig[[1]])
      all_words <- all_words[all_words!=""]
      all_words <- all_words[sapply(all_words, is_single_word)]
      
      related_grid <- div(style="display: grid; grid-template-columns: repeat(auto-fit, minmax(80px, 1fr)); gap: 4px;",
                          lapply(all_words, function(w) {
                            normalized_w <- normalize_for_match(w)
                            bg_color <- ifelse(normalized_w==row$Word_norm,"#d0f0c0",
                                               ifelse(normalized_w==selected_norm,"#fcd580","#fefefe"))
                            span(
                              style=paste0("display:inline-flex; align-items:center; background-color:", bg_color,"; border:1px solid #ddd; border-radius:4px; padding:2px 4px;"),
                              tags$a(href=paste0("https://www.merriam-webster.com/dictionary/", URLencode(tolower(w), reserved=TRUE)), target="_blank", style="text-decoration:none; color:black; margin-right:2px;", w),
                              tags$button(class="copy-btn", onclick=HTML(paste0("copyWord('", gsub("'", "\\'", w), "', this)")), "📋")
                            )
                          }))
      
      comment_section <- if(length(row$My_Commentary[[1]])>0) {
        div(
          style="margin-top:15px;",
          tags$div(
            class="comment-header",
            onclick=HTML(paste0("toggleComments('comment_", i, "')")),
            "📝 My Commentary"
          ),
          div(
            id=paste0("comment_", i),
            style="display:none; margin-top:5px;",
            class = "comment-section",
            HTML(paste0(row$My_Commentary[[1]], collapse=""))
          )
        )
      } else NULL
      
      tabPanel(
        title_label,
        div(
          style="border:1px solid #ccc; padding:15px; border-radius:8px; background-color:#f9f9f9;",
          h3(strong("Category")), p(ifelse(row$Category=="","-",row$Category)),
          h3(strong("Word")), 
          div(
            style = "display: inline-flex; align-items: center; gap: 2px;",  # tiny gap
            span(row$Word_orig),
            tags$button(class="copy-btn", 
                        style="padding:0; margin:0; border:none; background:none;", 
                        onclick=HTML(paste0("copyWord('", gsub("'", "\\'", row$Word_orig), "', this)")), "📋"),
            tags$button(class="copy-btn", 
                        style="padding:0; margin:0; border:none; background:none;", 
                        onclick=HTML(paste0("pronounceWord('", gsub("'", "\\'", row$Word_orig), "')")), "🔊")
          ),
          h3(strong("Definition")), HTML(ifelse(row$Definition=="","-", paste0("<ul class='bullet-list'><li>", paste(str_split(row$Definition,"\n")[[1]], collapse="</li><li>"), "</li></ul>"))),
          h3(strong("Example(s)")), HTML(ifelse(row$Example=="","-", paste0("<ul class='bullet-list'><li>", paste(str_split(row$Example,"\n")[[1]], collapse="</li><li>"), "</li></ul>"))),
          h3(strong("See Also")), related_grid,
          comment_section
        )
      )
    })
    
    do.call(tabsetPanel, c(type="tabs", tabs))
  })
  
  output$debug_log <- renderText({ debug_log() })
  
}

shinyApp(ui, server)
