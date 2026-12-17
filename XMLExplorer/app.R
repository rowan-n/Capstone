options(shiny.maxRequestSize = 100 * 1024^2)

library(shiny)
library(xml2)
library(ggplot2)
library(bslib)

# read an XML file and return word entries with their source and phrase information 
read_file <- function(path, display_name, file_id) {
  doc <- xml2::read_xml(path)
  
  # extract the first child item that matches the requested type and language 
  extract_item <- function(items, type, lang) {
    if (length(items) == 0L) {
      return(NA_character_)
    }
    
    types <- xml2::xml_attr(items, "type")
    langs <- xml2::xml_attr(items, "lang")
    
    matches <- which(
      !is.na(types) &
        !is.na(langs) &
        types == type &
        langs == lang
    )
    
    if (length(matches) == 0L) {
      return(NA_character_)
    }
    
    trimws(xml2::xml_text(items[[matches[1L]]]))
  }
  
  # Find each phrase in the XML document 
  phrases <- xml2::xml_find_all(doc, ".//phrases/word")
  
  # parse each phrase and keep only entries with a Tiriki form (that's what we really care about)
  phrase_data <- lapply(seq_along(phrases), function(i) {
    words <- xml2::xml_find_all(phrases[[i]], "./words/word")
    
    if (length(words) == 0L) {
      return(NULL)
    }
    
    # collect the child items for each word to check their language and type 
    word_items <- lapply(words, function(word) {
      xml2::xml_find_all(word, "./item")
    })
    
    # retrieve one requested value from each word in the phrase 
    get_values <- function(type, lang) {
      vapply(
        word_items,
        extract_item,
        character(1),
        type = type,
        lang = lang,
        USE.NAMES = FALSE
      )
    }
    
    # Read the Tiriki, gloss, and POS
    ida <- get_values("txt", "ida")
    keep <- !is.na(ida) & nzchar(ida)
    
    if (!any(keep)) {
      return(NULL)
    }
    
    en <- get_values("gls", "en")[keep]
    pos <- get_values("pos", "en")[keep]
    
    # use empty strings when gloss or POS values are missing 
    en[is.na(en)] <- ""
    pos[is.na(pos)] <- ""
    
    # make searches case-insensitive 
    ida <- tolower(ida[keep])
    en <- tolower(en)
    pos <- tolower(pos)
    
    # return one row per word, preserve file and phrase order 
    data.frame(
      ida = ida,
      en = en,
      pos = pos,
      source_file = display_name,
      file_id = file_id,
      phrase_id = paste(file_id, i, sep = "::"),
      token_index = seq_len(sum(keep)),
      stringsAsFactors = FALSE
    )
  })
  
  # Remove phrases that had no usable word entries 
  phrase_data <- Filter(Negate(is.null), phrase_data)
  
  if (length(phrase_data) == 0L) {
    return(NULL)
  }
  
  # Combine the rows from all usable phrases in this file 
  do.call(rbind, phrase_data)
}

# Add the preceding and following word within each phrase 
add_context_columns <- function(corpus) {
  # Create columns for the neighboring word's form, gloss, and POS 
  context_columns <- c(
    "before_ida", "before_en", "before_pos",
    "after_ida", "after_en", "after_pos"
  )
  
  for (column in context_columns) {
    corpus[[column]] <- NA_character_
  }
  
  # A corpus with fewer than two rows cannot contain adjacent words. aka skip the next few bits. 
  # I don't know why you would upload one word but...  just in case 
  if (nrow(corpus) < 2L) {
    return(corpus)
  }
  
  # put each phrase's words next to each other in token order 
  ordered_indices <- order(corpus$phrase_id, corpus$token_index)
  left <- ordered_indices[-length(ordered_indices)]
  right <- ordered_indices[-1L]
  
  # Only use adjacent rows that belong to the same phrase 
  same_phrase <- corpus$phrase_id[left] == corpus$phrase_id[right]
  left <- left[same_phrase]
  right <- right[same_phrase]
  
  # Store each word as the precursor of its neighbor 
  corpus$before_ida[right] <- corpus$ida[left]
  corpus$before_en[right] <- corpus$en[left]
  corpus$before_pos[right] <- corpus$pos[left]
  
  # store each each word as the follower of its neighbor 
  corpus$after_ida[left] <- corpus$ida[right]
  corpus$after_en[left] <- corpus$en[right]
  corpus$after_pos[left] <- corpus$pos[right]
  
  corpus
}

# count rows sharing the selected column values 
count_rows <- function(data, columns) {
  # give each row a value of one so aggregation returns the number of matching rows 
  data$frequency <- 1L
  
  # build a formula that groups by the requested columns and sums those row values 
  formula <- stats::as.formula(
    paste("frequency ~", paste(columns, collapse = " + "))
  )
  
  stats::aggregate(formula, data = data, FUN = sum)
}

# Load built-in Tiriki XML files (aka pray that my directory works)
load_tiriki_texts <- function(directory = "texts") {
  paths <- list.files(
    directory,
    pattern = "\\.xml$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  # Use this empty registry when no files are found or no files can be parsed 
  empty_registry <- data.frame(
    id = character(),
    label = character(),
    stringsAsFactors = FALSE
  )
  
  if (length(paths) == 0L) {
    return(list(corpus = NULL, registry = empty_registry))
  }
  
  registry <- empty_registry
  parsed_files <- list()
  
  # Parse each built-in file 
  for (path in paths) {
    label <- basename(path)
    file_id <- unname(as.character(tools::md5sum(path)))
    
    parsed <- tryCatch(
      read_file(
        path = path,
        display_name = label,
        file_id = file_id
      ),
      error = function(e) {
        warning(
          "Could not load built-in text ",
          label,
          ": ",
          conditionMessage(e)
        )
        NULL
      }
    )
    
    if (is.null(parsed)) {
      next
    }
    
    # Add neighboring-word columns  
    parsed <- add_context_columns(parsed)
    parsed_files[[length(parsed_files) + 1L]] <- parsed
    
    # store the file's ID and display name for the text browser 
    registry <- rbind(
      registry,
      data.frame(
        id = file_id,
        label = label,
        stringsAsFactors = FALSE
      )
    )
  }
  
  # Combine all successfully parsed built-in files into one corpus 
  corpus <- if (length(parsed_files) == 0L) {
    NULL
  } else {
    result <- do.call(rbind, parsed_files)
    rownames(result) <- NULL
    result
  }
  
  list(corpus = corpus, registry = registry)
}

# load built-in Tiriki texts once when the app starts 
tiriki_data <- load_tiriki_texts()





ui <- fluidPage(
  # Set the app's colors and base font! nobody could ever guess that goldenrod is my favorite color  
  theme = bs_theme(
    bg = "white",
    fg = "black",
    primary = "goldenrod",
    base_font = "Source Sans Pro"
  ),
  
  titlePanel("XML Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      # Allow users to upload one or more XML files 
      fileInput(
        "files",
        "Upload one or more XML files (recommended to export from FLEx)",
        buttonLabel = "Upload...",
        multiple = TRUE,
        accept = ".xml"
      ),
      
      # Let users choose which uploaded files to include in analyses 
      checkboxGroupInput(
        "selected_files",
        "Include files",
        choices = character(0)
      ),
      
      # Search for a complete Tiriki word or gloss 
      textInput(
        "query",
        "Word or gloss",
        placeholder = "Enter a full word or gloss"
      ),
      
      # Choose which neighboring-word directions to display 
      checkboxGroupInput(
        "context_direction",
        "Show context directions",
        choices = c("Before", "After"),
        selected = c("Before", "After")
      ),
      
      helpText(
        "Words are counted within each phrase and context does not cross phrase boundaries."
      )
    ),
    
    mainPanel(
      # Show how many uploaded words and files are currently loaded 
      textOutput("status"),
      
      # Separate overall frequency, search, and built-in text views into tabs 
      tabsetPanel(
        tabPanel(
          "Top 10 Words",
          h3("Top 10 words"),
          plotOutput("top_words_plot", height = "450px")
        ),
        
        tabPanel(
          "Query",
          h3("Query frequency by file"),
          tableOutput("query_table"),
          
          h3("Words before the query"),
          plotOutput("before_plot", height = "450px"),
          
          h3("Words after the query"),
          plotOutput("after_plot", height = "450px"),
          
          h3("Common words before and after the query"),
          tableOutput("context_table")
        ),
        
        tabPanel(
          "Tiriki Texts",
          # Choose one built-in text to display 
          selectInput(
            "tiriki_text",
            "Browse a text",
            choices = stats::setNames(
              tiriki_data$registry$id,
              tiriki_data$registry$label
            )
          ),
          
          # Search all built-in texts separately from uploaded files 
          h3("Search all Tiriki texts"),
          textInput(
            "tiriki_query",
            "Tiriki word or gloss",
            placeholder = "Enter a full word or gloss"
          ),
          tableOutput("tiriki_search_results"),
          
          h3("Text by phrase"),
          tableOutput("tiriki_text_view")
        )
      )
    )
  )
)



# define how uploaded files, searches, tables, and plots respond to user input 
# aka, makes the app more than just a fancy text document 
server <- function(input, output, session) {
  # store the corpus and uploaded-file list for this user's session 
  corpus_data <- reactiveVal(NULL)
  
  file_registry <- reactiveVal(data.frame(
    id = character(),
    label = character(),
    stringsAsFactors = FALSE
  ))
  
  # Return the rows belonging to the built-in Tiriki text currently selected 
  tiriki_selected_text <- reactive({
    corpus <- tiriki_data$corpus
    req(!is.null(corpus), nzchar(input$tiriki_text))
    
    corpus[corpus$file_id == input$tiriki_text, , drop = FALSE]
  })
  
  # Find exact, case-insensitive matches in the built-in Tiriki corpus 
  tiriki_matches <- reactive({
    corpus <- tiriki_data$corpus
    
    if (is.null(corpus)) {
      return(NULL)
    }
    
    query <- trimws(input$tiriki_query)
    
    # Return an empty result when the search box has no query 
    if (!nzchar(query)) {
      return(corpus[0, , drop = FALSE])
    }
    
    matches <- tolower(corpus$ida) == tolower(query) |
      tolower(corpus$en) == tolower(query)
    
    # Treat missing comparisons as non-matches 
    matches[is.na(matches)] <- FALSE
    corpus[matches, , drop = FALSE]
  })
  
  # Display each phrase in the selected built-in Tiriki text as a row
  output$tiriki_text_view <- renderTable({
    corpus <- tiriki_data$corpus
    
    if (is.null(corpus)) {
      return(data.frame(Note = "No usable XML texts were found."))
    }
    
    selected <- input$tiriki_text
    
    if (is.null(selected) || !nzchar(selected)) {
      return(data.frame(Note = "Select a Tiriki text to browse."))
    }
    
    text_rows <- tiriki_selected_text()
    
    # Group rows by phrase while keeping the phrase order from the parsed file
    phrase_groups <- split(
      seq_len(nrow(text_rows)),
      factor(text_rows$phrase_id, levels = unique(text_rows$phrase_id))
    )
    
    # join each phrase's words into Tiriki and English text strings 
    data.frame(
      Phrase = seq_along(phrase_groups),
      Ida = vapply(
        phrase_groups,
        function(rows) paste(text_rows$ida[rows], collapse = " "),
        character(1)
      ),
      `English gloss` = vapply(
        phrase_groups,
        function(rows) paste(text_rows$en[rows], collapse = " "),
        character(1)
      ),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE)
  
  # show matches from the built-in text Tiriki search 
  output$tiriki_search_results <- renderTable({
    query <- trimws(input$tiriki_query)
    
    if (!nzchar(query)) {
      return(data.frame(
        Note = "Enter a Tiriki word or gloss to search."
      ))
    }
    
    if (is.null(tiriki_data$corpus)) {
      return(data.frame(Note = "No usable built-in XML texts were found."))
    }
    
    matches <- tiriki_matches()
    
    if (nrow(matches) == 0L) {
      return(data.frame(Note = "No exact matches found."))
    }
    
    # search results as a table 
    results <- data.frame(
      Text = matches$source_file,
      Phrase = sub(".*::", "", matches$phrase_id),
      Ida = matches$ida,
      `English gloss` = matches$en,
      POS = matches$pos,
      Before = matches$before_ida,
      After = matches$after_ida,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    # Display empty cells rather than NA for phrase-boundary context 
    results$Before[is.na(results$Before)] <- ""
    results$After[is.na(results$After)] <- ""
    
    results
  }, striped = TRUE, bordered = TRUE)
  
  # add newly uploaded files without discarding previously parsed files 
  observeEvent(input$files, {
    req(input$files)
    
    files <- input$files
    corpus <- corpus_data()
    registry <- file_registry()
    newly_added_ids <- character()
    
    # parse each upload unless its contents have already been added 
    for (i in seq_len(nrow(files))) {
      file_id <- unname(as.character(tools::md5sum(files$datapath[i])))
      
      if (file_id %in% registry$id) {
        next
      }
      
      # Keep checkbox labels unique when files share a filename (partly so the user knows they uploaded two) 
      label <- make.unique(c(registry$label, files$name[i]))[
        nrow(registry) + 1L
      ]
      
      # report parsing errors without stopping the rest of the uploads 
      parsed <- tryCatch(
        read_file(
          path = files$datapath[i],
          display_name = label,
          file_id = file_id
        ),
        error = function(e) {
          showNotification(
            paste("Could not read", files$name[i], ":", conditionMessage(e)),
            type = "error",
            duration = NULL
          )
          NULL
        }
      )
      
      # skip unreadable files and files without usable word entries 
      if (is.null(parsed)) {
        next
      }
      
      # add phrase-local neighboring words for file 
      parsed <- add_context_columns(parsed)
      
      # append new entries to the existing session corpus 
      corpus <- if (is.null(corpus)) {
        parsed
      } else {
        rbind(corpus, parsed)
      }
      
      # record the new file 
      registry <- rbind(
        registry,
        data.frame(
          id = file_id,
          label = label,
          stringsAsFactors = FALSE
        )
      )
      
      newly_added_ids <- c(newly_added_ids, file_id)
    }
    
    # ppdate stored data and select newly added files 
    if (length(newly_added_ids) > 0L) {
      rownames(corpus) <- NULL
      corpus_data(corpus)
      file_registry(registry)
      
      # keep checked files and check each newly added file! 
      selected <- unique(c(input$selected_files, newly_added_ids))
      
      updateCheckboxGroupInput(
        session,
        "selected_files",
        choices = stats::setNames(registry$id, registry$label),
        selected = selected
      )
    }
  })
  
  # return entries from the files 
  filtered_corpus <- reactive({
    corpus <- corpus_data()
    req(corpus)
    
    selected <- input$selected_files
    
    # an empty selection produces an empty corpus 
    if (is.null(selected) || length(selected) == 0L) {
      return(corpus[0, , drop = FALSE])
    }
    
    corpus[corpus$file_id %in% selected, , drop = FALSE]
  })
  
  # Match the query against Tiriki words and glosses 
  query_matches <- reactive({
    corpus <- filtered_corpus()
    query <- trimws(input$query)
    
    # Return no rows when there is no search term 
    if (!nzchar(query)) {
      return(corpus[0, , drop = FALSE])
    }
    
    matches <- tolower(corpus$ida) == tolower(query) |
      tolower(corpus$en) == tolower(query)
    
    # treat missing comparisons as non-matches 
    matches[is.na(matches)] <- FALSE
    corpus[matches, , drop = FALSE]
  })
  
  # Report the total number of word tokens and source files currently loaded 
  output$status <- renderText({
    corpus <- corpus_data()
    
    if (is.null(corpus)) {
      return("Upload XML files to begin.")
    }
    
    paste(
      nrow(corpus), "word tokens loaded from",
      length(unique(corpus$source_file)), "XML file(s)."
    )
  })
  
  # count exact query matches by file, word, gloss, and POS 
  output$query_table <- renderTable({
    query <- trimws(input$query)
    matched <- query_matches()
    
    if (!nzchar(query)) {
      return(data.frame(
        Note = "Enter a Tiriki word or gloss to see matching frequencies."
      ))
    }
    
    if (nrow(matched) == 0L) {
      return(data.frame(Note = "No exact matches found."))
    }
    
    # Group matching rows and count the occurrences in each group 
    results <- count_rows(
      matched,
      c("source_file", "ida", "en", "pos")
    )
    
    # Sort by file, then frequency, then word
    results <- results[
      order(results$source_file, -results$frequency, results$ida),
      ,
      drop = FALSE
    ]
    
    rownames(results) <- NULL
    results
  }, striped = TRUE, bordered = TRUE)
  
  # build a frequency plot for words immediately before or after query matches 
  make_context_plot <- function(direction) {
    query <- trimws(input$query)
    
    # require a search term and direction 
    validate(
      need(nzchar(query), "Enter a word or gloss.")
    )
    
    validate(
      need(
        direction %in% input$context_direction,
        paste("Select", direction, "to show this plot.")
      )
    )
    
    matched <- query_matches()
    
    validate(
      need(nrow(matched) > 0L, "No exact matches found. Check your spelling?")
    )
    
    # Get the neighboring column of the searched word and discard phrase-boundary entries 
    column <- paste0(tolower(direction), "_ida")
    neighbors <- matched[[column]]
    neighbors <- neighbors[!is.na(neighbors) & nzchar(neighbors)]
    
    validate(
      need(
        length(neighbors) > 0L,
        paste("No neighboring words found", tolower(direction), "the query.")
      )
    )
    
    # not case sensitive please! 
    neighbors <- tolower(neighbors)
    
    # Count each neighboring word and sort from most to least frequent 
    counts <- as.data.frame(table(neighbors), stringsAsFactors = FALSE)
    names(counts) <- c("ida", "frequency")
    counts$frequency <- as.integer(counts$frequency)
    
    counts <- counts[counts$frequency > 0L, , drop = FALSE]
    counts <- counts[
      order(-counts$frequency, counts$ida),
      ,
      drop = FALSE
    ]
    
    counts <- head(counts, 20)
    
    # histogram of neighboring-word counts 
    ggplot(counts, aes(x = reorder(ida, frequency), y = frequency)) +
      geom_col(fill = "goldenrod") +
      coord_flip() +
      labs(
        x = NULL,
        y = "Count",
        title = paste("Most common words", tolower(direction), "the query")
      ) +
      theme_minimal()
  }
  
  # Render the plot of words before the query 
  output$before_plot <- renderPlot({
    make_context_plot("Before")
  })
  
  # Render the plot of words after the qyery 
  output$after_plot <- renderPlot({
    make_context_plot("After")
  })
  
  # Count neighboring words by direction, Tiriki form, gloss, and POS 
  output$context_table <- renderTable({
    query <- trimws(input$query)
    matched <- query_matches()
    directions <- input$context_direction
    
    if (!nzchar(query) || nrow(matched) == 0L) {
      return(NULL)
    }
    
    if (length(directions) == 0L) {
      return(data.frame(Note = "Select Before and/or After to show context."))
    }
    
    # put the context into one nice table 
    context_data <- list()
    
    if ("Before" %in% directions) {
      context_data[["Before"]] <- data.frame(
        direction = "Before",
        ida = matched$before_ida,
        en = matched$before_en,
        pos = matched$before_pos
      )
    }
    
    if ("After" %in% directions) {
      context_data[["After"]] <- data.frame(
        direction = "After",
        ida = matched$after_ida,
        en = matched$after_en,
        pos = matched$after_pos
      )
    }
    
    context_data <- do.call(rbind, context_data)
    
    # Ignore matches at phrase boundaries 
    context_data <- context_data[
      !is.na(context_data$ida) & nzchar(context_data$ida),
      ,
      drop = FALSE
    ]
    
    if (nrow(context_data) == 0L) {
      return(data.frame(Note = "No neighboring words found for these matches."))
    }
    
    # empty strings for missing gloss and POS values
    context_data$en[is.na(context_data$en)] <- ""
    context_data$pos[is.na(context_data$pos)] <- ""
    
    # Count each unique neighboring-word combo 
    results <- count_rows(
      context_data,
      c("direction", "ida", "en", "pos")
    )
    
    # Show up to 20 neighbors per selected direction, ordered by frequency 
    results <- do.call(
      rbind,
      lapply(split(results, results$direction), function(group) {
        group <- group[
          order(-group$frequency, group$ida),
          ,
          drop = FALSE
        ]
        head(group, 20)
      })
    )
    
    rownames(results) <- NULL
    results
  }, striped = TRUE, bordered = TRUE)
  
  # plot the ten most frequent word, gloss, and POS combos 
  output$top_words_plot <- renderPlot({
    corpus <- filtered_corpus()
    
    validate(
      need(nrow(corpus) > 0L, "Select at least one file to show results.")
    )
    
    # count each word combo and sort from most to least frequent 
    totals <- count_rows(corpus, c("ida", "en", "pos"))
    totals <- totals[
      order(-totals$frequency, totals$ida, totals$en),
      ,
      drop = FALSE
    ]
    
    # keep the ten most frequent combos and make labels for the plot 
    top_words <- head(totals, 10)
    top_words$label <- paste(top_words$ida, "\u2014", top_words$en)
    
    # histogram for the top 10 words 
    ggplot(top_words, aes(reorder(label, frequency), frequency)) +
      geom_col(fill = "goldenrod") +
      coord_flip() +
      labs(
        x = NULL,
        y = "Frequency",
        title = "Top 10 words in the selected files"
      ) +
      theme_minimal()
  })
}


shinyApp(ui = ui, server = server)
