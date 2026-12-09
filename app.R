library(shiny)
library(jsonlite)
library(bslib)
library(bsicons)
library(stringr)
library(dplyr)
library(shinyvalidate)
library(shinyFiles)
library(shinyjs)
library(processx)
library(digest)
library(hover)
library(reactable)
library(prettyunits)
library(shinymanager)
library(fs)

source("global.R")

git_commit <- tryCatch({
  sha <- system("git -C . rev-parse --short HEAD", intern = TRUE, ignore.stderr = TRUE)
  if (length(sha) > 0 && nzchar(sha[1])) sha[1] else "unknown"
}, error = function(e) "unknown")

sidebar <- sidebar(
  # title = '',
  tagList(
    tags$div(
      # style = "background-color:powderblue;",
      # This create the dropdown list with available pipelines, the config.json is maintained manually
      create_conditional_ui(jsonlite::fromJSON("config.json", simplifyDataFrame = FALSE)),
      uiOutput("pipeline_url")
    ),

    # these are the inputs loaded from the corresponding pipelines/json file
    uiOutput("pipeline_inputs"),
  )
)

card1 <- card(
  card_header(
    id = "header1",
    class = "bg-secondary",
    tags$a("Sessions", tooltip(bsicons::bs_icon("question-circle"), "Currently active tmux sessions"))
  ),
  card_body(
    tags$div(
      class = "resizable",
      # explicit height so the table (height 100%) follows the box when it is resized;
      # overflow hidden: the table scrolls itself and keeps its header sticky
      style = "resize: vertical; overflow: hidden; height: 180px; min-height: 100px; max-height: 80vh;",
      reactableOutput("table", height = "100%")
    )
  )
)

card2 <- card(
  card_header(
    id = "header2",
    class = "bg-secondary",
    tags$a("Session output", tooltip(bsicons::bs_icon("question-circle"), "Output from the selected tmux session"))
  ),
  card_body(
    tags$div(
      class = "resizable",
      style = "resize: vertical; overflow: auto; min-height: 200px; max-height: 70vh;",
      verbatimTextOutput("stdout")
    )
  )
)

ui <- page_navbar(
  use_hover(),
  useShinyjs(),

  # Inject custom CSS here to fix stdout opacity issue and apply flat theme
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
  ),
  fillable = F,
  title = tags$span(
    tags$span(
      "NXF - Shiny",
      style = "font-size: 1.2rem; font-weight: bold; margin-left: 0em; color: #0047AB;"
    ),
    tags$span(
      paste0("commit ", git_commit),
      style = "font-size: 0.7rem; font-weight: 600; margin-left: 0.3rem; color: #0047AB; vertical-align: middle;"
    ),
    tags$span(
      # icon('align-center'),
      "Run any Nextflow pipeline using a JSON params spec file",
      tags$a(
        href = "https://github.com/angelovangel/nxf-shiny",
        target = "_blank",
        # rel="noopener noreferrer",
        bs_icon("github")
      ),
      style = "font-size: 0.85rem; font-weight: normal; margin-left: 3em; color: #4B5563;"
    )
  ),
  sidebar = sidebar,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0047AB",
    secondary = "#4169E1",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter"),
    "font-size-base" = "0.9rem"
  ),
  ########## controls
  tags$div(
    class = "sticky-controls",
    hover_action_button("start", "Start", icon = icon("play"), button_animation = "overline-reveal"),
    shinyDirButton("copy_output_dir", "Copy output to", title = "Select a directory to receive copied pipeline output"),
    hover_action_button("show_session", "Show session", icon = icon("expand"), button_animation = "overline-reveal"),
    hover_reload_button("reset", "Reset", icon = icon("rotate"), button_animation = "overline-reveal"),
    hover_action_button("kill", "Kill session", icon = icon("xmark"), style = "color:#0047AB;", button_animation = "overline-reveal"),
  ),
  ########## controls
  card1, card2
)

### secure app -----------------------------###
ui <- secure_app(ui,theme = "simplex", fab_position = "none")
credentials <- readRDS("credentials.rds")

server <- function(input, output, session) {
  
  ### secure app -----------------------------###
  res_auth <- secure_server(
    check_credentials = check_credentials(credentials)
  )

  # tmux session template df
  empty_df <- data.frame(
    session_id = NA,
    pipeline = NA,
    started = NA,
    tmux_time = NA,
    pipeline_time = NA,
    status = NA,
    results = NA,
    size = NA
  )

  # check nextflow, a supported container engine, and tmux are on path
  # Docker is required for docker-based pipelines; Singularity/Apptainer is used for singularity-based ones.
  container_ok <- bin_on_path("docker") || bin_on_path("singularity") || bin_on_path("apptainer")
  if (!bin_on_path("nextflow") || !container_ok || !bin_on_path("tmux")) {
    showNotification("nextflow, tmux, and a supported container engine (docker/singularity/apptainer) are required!", type = "error")
  } else {
    showNotification("The server is ready!", type = "message")
  }


  # currently selected pipeline
  json <- reactive({
    req(input$pipelines)
    read_json(path = fs::path("pipelines", input$pipelines), simplifyDataFrame = FALSE)
  })

  output$pipeline_url <- renderUI({
    HTML(
      paste0("<a href='", json()$url, "'target='_blank'>Pipeline repository</a>")
    )
  })

  # render pipeline inputs based on pipeline selected
  output$pipeline_inputs <- renderUI({
    create_conditional_ui(json()$shiny_inputs)
  })


  # special case shinyFiles - shinyDirChoose bindings in server
  shinyDirChoose(input, "copy_output_dir", roots = valid_shiny_roots(), allowDirCreate = FALSE)

  observeEvent(input$copy_output_dir, {
    selected_copy_dir <- parseDirPath(
      roots = valid_shiny_roots(),
      selection = input$copy_output_dir
    )

    if (length(selected_copy_dir) > 0 && nzchar(selected_copy_dir[1])) {
      showNotification(ui = paste0("Copy output to: ", selected_copy_dir[1]), type = "message", duration = 5)
      shinyjs::runjs("$('#copy_output_dir').addClass('selected-file-button');")
    } else {
      shinyjs::runjs("$('#copy_output_dir').removeClass('selected-file-button');")
    }
  }, ignoreNULL = FALSE)

  observeEvent(input$pipelines, {
    bind_shinyfiles(input = input, config = json()$shiny_inputs)
  })

  # Reactive Input Display on stdout ---
  ##################################
  #
  current_inputs <- reactive({
    # 1. Get the IDs of the inputs for the currently selected pipeline
    input_ids <- sapply(json()$shiny_inputs, function(p) p$inputId)

    # 2. Use a dummy dependency on all input values to trigger reactivity
    # When any input value changes, this reactive will re-execute.
    lapply(input_ids, function(id) input[[id]])

    # 3. Return the list of IDs (the actual values will be retrieved in the observer)
    return(input_ids)
  })

  # Observer to update the stdout panel with the current input values
  # This will trigger whenever 'current_inputs' changes.
  observeEvent(current_inputs(), {
    input_ids <- current_inputs() # Get the list of input IDs
    input_config <- json()$shiny_inputs # Get the full config to check types

    # Create a string of the current input values
    input_summary <- paste0("Selected pipeline: ", input$pipelines, "\n--- Current Input Values ---\n")

    for (id in input_ids) {
      current_value <- input[[id]]

      # Find the configuration item for the current input ID
      config_item <- input_config[sapply(input_config, function(x) x$inputId == id)][[1]]
      input_type <- config_item$type

      # Initialize display_value with the raw input value
      display_value <- paste(current_value, collapse = ", ")

      # **MODIFIED LOGIC**
      if (input_type == "shinyDirButton") {
        # Only parse if a selection has been made (path element exists)
        parsed_dir <- parseDirPath(roots = valid_shiny_roots(), selection = current_value)

        # add/remove css class for better ui
        if (is.list(current_value)) {
          shinyjs::runjs(paste0(
            "$('#", id, "').addClass('selected-file-button');"
          ))
        } else {
          shinyjs::runjs(paste0(
            "$('#", id, "').removeClass('selected-file-button');"
          ))
        }
        display_value <- if (length(parsed_dir) > 0) parsed_dir[1] else "" # Display only the path string
      } else if (input_type == "shinyFilesButton") {
        # Only parse if a selection has been made (files element exists)
        parsed_file <- parseFilePaths(roots = valid_shiny_roots(), selection = current_value)

        # add/remove css class for better ui
        if (is.list(current_value)) {
          shinyjs::runjs(paste0(
            "$('#", id, "').addClass('selected-file-button');"
          ))
        } else {
          shinyjs::runjs(paste0(
            "$('#", id, "').removeClass('selected-file-button');"
          ))
        }
        # Display only the datapath string (first selected file)
        display_value <- if (!is.null(parsed_file$datapath) && length(parsed_file$datapath) > 0) parsed_file$datapath[1] else ""
      } else if (input_type == "fileInput" && !is.null(current_value$datapath)) {
        # Handle regular fileInput
        display_value <- current_value$datapath
      }

      # Skip if the path is empty/not yet selected (e.g., character(0))
      if (length(display_value) == 0 || all(is.na(display_value))) {
        display_value <- ""
      }

      input_summary <- paste0(
        input_summary,
        sprintf("%-20s: %s\n", id, display_value)
      )
    }
    input_summary <- paste0(input_summary, "--------------------------\n")

    # Update the stdout VerbatimTextOutput.
    runjs("document.getElementById('stdout').textContent = '';") # Clear content
    shinyjs::html(id = "stdout", html = input_summary, add = T)
    runjs("document.getElementById('stdout').parentElement.scrollTo({ top: 1e9, behavior: 'smooth' });")
  })

  ##################################

  # # Validations
  # iv <- InputValidator$new()
  #
  # observeEvent(input$pipelines, {
  #   #iv$disable
  #   lapply(json()$shiny_inputs, function(p){
  #     if (p$required) {
  #       iv$add_rule(p$inputId, sv_required(message = 'Parameter is required!'))
  #     }
  #   })
  #   iv$enable
  # })
  #
  # Monitor tmux sessions ##################################
  # The reactiveVal tmuxinfo_rv and nxflog_rv are used here
  tmux_sessions <- reactive({
    invalidateLater(1000, session) # this is 1 sec, the updateReactable is 2 sec
    oldw <- getOption("warn")
    options(warn = -1)
    tmuxinfo <- system2("bin/tmux-info.sh", stdout = TRUE, stderr = TRUE)
    options(warn = oldw)

    if (any(str_detect(tmuxinfo, "no server|error"))) {
      empty_df
    } else {
      df <- data.frame(
        session_id = str_split_i(tmuxinfo, " ", 2),
        pipeline = NA,
        started = str_split_i(tmuxinfo, " ", 1) %>% as.numeric() %>% as.POSIXct(),
        tmux_time = NA,
        pipeline_time = NA,
        pid = str_split_i(tmuxinfo, " ", 7),
        status = NA,
        results = NA,
        size = NA
      )

      # filter out tmux sessions that don't belong to this app
      df <-
        df %>%
        filter(str_detect(session_id, "^[A-Za-z0-9]{8}$"))


      # add status etc from nxflog
      # Because every run is isolated in instances/session_id, nextflow log has to be run there to get nxf log data
      # 1. Run nxf_log for all sessions in the df, collect results in a list of dataframes
      nxflogs <- setNames(
        lapply(df$session_id, function(x) {
          path <- fs::path("instances", x)
          if (fs::dir_exists(path)) {
            nxf_log(path)
          } else {
            # Return a descriptive object for non-existent paths
            data.frame(STATUS = "not found")
          }
        }),
        df$session_id
      )

      df$status <- sapply(df$session_id, function(x) {
        # nxflog <- nxf_log(fs::path('instances', x))
        status_info <- tail(nxflogs[[x]]$STATUS, 1) # take last, sometimes same session id has more entries

        # just formatting status
        if (is.na(status_info)) {
          status_info <- "NA"
        }
        if (length(status_info) == 0) {
          "<span style='color:orange !important; font-weight: bold;'> STARTING </span>"
        } else if (str_trim(status_info) == "-") {
          # RUNNING: read Nextflow's own progress lines from the tmux pane
          prog    <- nxf_tmux_progress(x)
          n_done  <- prog$done
          n_total <- prog$total
          pct <- if (n_total > 0) round(100 * n_done / n_total) else 0
          paste0(
            "<div style='min-width:120px;'>",
            "<span style='color:orange;font-weight:bold;font-size:0.85em;'> RUNNING</span>",
            "<span style='color:#6b7280;font-size:0.8em;margin-left:4px;'>", n_done, "/", n_total, " tasks</span>",
            "<div style='background:#e5e7eb;border-radius:4px;height:5px;margin-top:3px;'>",
            "<div style='background:#f59e0b;border-radius:4px;height:5px;width:", pct, "%;",
            "transition:width 0.5s ease;'></div>",
            "</div></div>"
          )
        } else if (str_trim(status_info) == "OK") {
          "<span style='color:green !important; font-weight: bold;'> OK </span>"
        } else if (str_trim(status_info) == "ERR") {
          "<span style='color:red !important; font-weight: bold;'> ERR </span>"
        } else {
          status_info
        }
      })
      df$status <- as.character(df$status) # avoid a warning if status is not atomic
      df$pipeline_time <- sapply(df$session_id, function(x) {
        tail(nxflogs[[x]]$DURATION, 1)
      })

      df$pipeline <- sapply(df$session_id, function(x) {
        command <- tail(nxflogs[[x]]$COMMAND, 1)
        str_extract(command, "(?<=nextflow run\\s)\\S+")
      })

      df <- df %>%
        mutate(
          # status = ifelse(str_detect(status, "-"), "RUNNING", status),
          tmux_time = prettyunits::pretty_dt(difftime(Sys.time(), started), compact = T)
        ) %>%
        arrange(started)

      # Add direct download link if tarball exists AND no processes are running in the tmux session
      df$results <- vapply(seq_len(nrow(df)), function(i) {
        id <- df$session_id[i]
        pid <- df$pid[i]

        tar_name <- paste0(id, ".tar.gz")
        tar_path <- file.path("www", tar_name)

        # Path to a marker file for completed Nextflow processes
        done_marker_path <- file.path("instances", id, ".done")
        is_idle <- file.exists(done_marker_path)

        # # Check if shell is idle (no child processes)
        # is_idle <- FALSE
        # if (!is.na(pid)) {
        #   children <- suppressWarnings(system2("pgrep", args = c("-P", pid), stdout = TRUE))
        #   if (length(children) == 0) is_idle <- TRUE
        # }

        if (!is.na(id) && file.exists(tar_path) && is_idle) {
          paste0('<a href="', tar_name, '" download>', id, "</a>")
        } else {
          "-"
        }
      }, character(1))
      df$size <- vapply(df$session_id, function(id) {
        tar_path <- file.path("www", paste0(id, ".tar.gz"))
        if (!is.na(id) && file.exists(tar_path)) {
          pretty_bytes(file.size(tar_path), style = "6")
        } else {
          "-"
        }
      }, character(1))
      df
    }
  })
  # Monitor tmux sessions ##################################

  # row and session selected
  row_sel <- reactive({
    getReactableState("table", "selected", session = session)
  })
  row_selected <- row_sel %>% throttle(1000)

  # -profile and -r reactives
  profile_rv <- reactiveVal("") # if profile is available as a Shiny text input and if something is entered in the UI, it will be passed to nextflow run ... -profile input
  revision_rv <- reactiveVal("") # if revision is available as a Shiny text input and something is entered in the UI  it will be passed as nextflow run ... -r input
  ##################################

  # Render and update tmux sessions table
  ##################################
  output$table <- renderReactable({
    # Render once with the current sessions (isolate: no re-render on every refresh);
    # later changes are pushed with updateReactable() below.
    reactable(
      isolate(tmux_sessions()),
      pagination = FALSE, highlight = TRUE, height = "100%", compact = T, fullWidth = T,
      selection = "single", onClick = "select", # defaultSelected = 1,
      theme = reactableTheme(
        rowSelectedStyle = list(backgroundColor = "#F3F4F6", boxShadow = "inset 2px 0 0 0 #0047AB;")
      ),
      style = list(fontSize = "90%"),
      columns = list(
        started = colDef(format = colFormat(datetime = T, locales = "en-GB"), minWidth = 150),
        pipeline = colDef(minWidth = 200),
        results = colDef(html = TRUE),
        status = colDef(html = TRUE, minWidth = 200)
      )
    )
  })

  # Push new data only when it actually changed. The current selection is read with isolate()
  # (unthrottled), so clicking a row doesn't trigger a re-render and a stale throttled value
  # never overwrites the selection the user just made (which caused the flicker).
  last_table_data <- NULL
  observe({
    df <- tmux_sessions()
    if (identical(df, last_table_data)) return()
    last_table_data <<- df

    sel <- isolate(row_sel())
    sel <- sel[!is.na(sel) & sel <= nrow(df)]
    updateReactable(
      "table",
      data = df,
      selected = if (length(sel)) sel else NA,
      session = session
    )
  })
  ##################################

  # --- Save the input state and start ---
  observeEvent(input$start, {
    session_id <- digest(runif(1), algo = "crc32")

    # # iv$enable()
    # # Check if all inputs are valid before proceeding
    # if (!iv$is_valid()) {
    #   showNotification("Please correct the required fields!", type = "warning")
    #   # Stop the rest of the execution
    #   return()
    # }

    # Collect inputs to build -params-file json
    ############################################
    # 1. Initialize an empty list to store the final state
    final_state_list <- list()

    # 2. Iterate through the original configuration items
    for (config_item in json()$shiny_inputs) {
      id <- config_item$inputId

      # 3. Retrieve the current value from the 'input' object
      # Use isolate() to ensure this code only runs when the button is clicked,
      # not when the input values change.
      current_value <- isolate(input[[id]])

      # take only datapath for fileInputs
      if (config_item$type == "fileInput") {
        current_value <- isolate(input[[id]]$datapath)

        # shinyFiles cases
      } else if (config_item$type == "shinyDirButton") {
        current_value <- parseDirPath(roots = c(home = Sys.getenv("HOME"), mnt = "/mnt"), selection = input[[id]])
      } else if (config_item$type == "shinyFilesButton") {
        parsed_file <- parseFilePaths(roots = c(home = Sys.getenv("HOME"), mnt = "/mnt"), selection = input[[id]])
        current_value <- parsed_file$datapath
      }

      # 4. Construct the output object for this input, note setNames
      output_item <- setNames(list(id = current_value), id)

      # 5. Append to the final list
      # don't include 'advanced' and 'profile'/'revision', also leave profile empty if nothing there

      if (config_item$inputId == "profile" && current_value != "") {
        profile_rv(paste("-profile", current_value, sep = " "))
        next
      } else if (config_item$inputId == "profile" && current_value == "") {
        next
      } else if (config_item$inputId == "revision" && current_value != "") {
        revision_rv(paste("-r", current_value, sep = " "))
        next
      } else if (config_item$inputId == "revision" && current_value == "") {
        next
        # prepend 'advanced_' to inputIds that are to be excluded from the json params file
      } else if (str_detect(config_item$inputId, "advanced")) {
        next
      } else {
        final_state_list <- append(final_state_list, output_item)
      }
    }

    # 6. Convert the list to a formatted JSON string
    json_output <- jsonlite::toJSON(
      final_state_list,
      pretty = TRUE,
      auto_unbox = TRUE, na = "string", null = "null"
    )

    # 7. Fix the json to be read by nextflow
    json_to_write <- str_remove_all(json_output, "^\\[|\\]$")

    # saved_params_file <- tempfile(fileext = ".json")
    # write(json_to_write, saved_params_file)

    # Execute pipeline
    # 0. Make a folder for this run
    instance_path <- fs::path("instances", session_id)
    fs::dir_create(instance_path, recurse = T)
    # write the json_params also to instances/session_id
    write(json_to_write, file = fs::path(instance_path, "params-file.json"))

    # 1. Launch new clean! tmux session
    args1 <- c("new", "-d", "-s", session_id, "-c", instance_path, "-x", "120", "-y", "30", "'bash --login'")
    system2("tmux", args = args1)

    copy_target <- NULL
    selected_copy_dir <- parseDirPath(
      roots = c(home = Sys.getenv("HOME"), mnt = "/mnt"),
      selection = input$copy_output_dir
    )

    if (length(selected_copy_dir) > 0 && nzchar(selected_copy_dir[1])) {
      copy_target <- selected_copy_dir[1]
    }

    copy_cmd <- ""
    if (!is.null(copy_target)) {
      fs::dir_create(copy_target, recurse = TRUE)
      copy_cmd <- paste(
        "&& mkdir -p", shQuote(copy_target),
        "&& cp -R", shQuote(file.path(fs::path_abs(instance_path), "output")), shQuote(file.path(copy_target, "output"))
      )
    }

    # 2. Start pipeline in new session and tar results on success
    tmux_command <- paste(
      "cd", shQuote(fs::path_abs(instance_path)), "&&",
      "nextflow", "run", json()$fullname,
      "-params-file", shQuote(file.path(fs::path_abs(instance_path), "params-file.json")),
      profile_rv(),
      revision_rv(),
      "-o", shQuote(file.path(fs::path_abs(instance_path), "output")),
      "-w", shQuote(file.path(fs::path_abs(instance_path), "work")),
      copy_cmd,
      "&&",
      "tar", "-czf", shQuote(file.path("../../www", paste0(session_id, ".tar.gz"))), "--exclude='work'", "-C", "..", session_id,
      "&& touch .done",
      sep = " "
    )

    tmux_command <- paste0('"', tmux_command, '"')
    args2 <- c("send-keys", "-t", session_id, tmux_command, "C-m")
    system2("tmux", args = args2)

    showNotification(ui = paste0("Started session: ", session_id), type = "message")
  })

  # Show session
  observeEvent(input$show_session, {
    req(row_selected())
    withCallingHandlers(
      {
        shinyjs::html(id = "stdout", "")
        # args <- paste0(' a', ' -t ', session_selected)
        args <- c("capture-pane", "-S", "-", "-E", "-", "-pt", tmux_sessions()[row_selected(), ]$session_id)

        p <- processx::run(
          "tmux",
          args = args,
          stdout_callback = function(line, proc) {
            message(line)
          },
          # stdout_line_callback = function(line, proc) {message(line)},
          stderr_to_stdout = TRUE,
          error_on_status = FALSE
        )
      },
      message = function(m) {
        # shinyjs::html(id = 'stdout', html = paste0('Session: ', tmux_sessions()[row_selected(), ]$session_id, '\n'), add = T);
        shinyjs::html(id = "stdout", html = m$message, add = T)
        # runjs("document.getElementById('stdout').parentElement.scrollTo(0,1e9);")
        runjs("document.getElementById('stdout').parentElement.scrollTo({ top: 1e9, behavior: 'smooth' });")
      }
    )
  })

  # kill session (and delete data)
  ############################################
  observeEvent(input$kill, {
    req(row_selected())
    session_selected <- tmux_sessions()[row_selected(), ]$session_id

    args <- paste0("kill-session -t ", session_selected)
    if (!is.null(row_selected())) {
      # kill session
      showNotification(ui = paste0("Removing session ", session_selected, " ..."), type = "default", duration = 3)
      system2("tmux", args = args)


      # Remove tarball from www
      tar_path <- fs::path("www", paste0(session_selected, ".tar.gz"))
      if (file.exists(tar_path)) {
        file.remove(tar_path)
      }

      # Remove instance directory
      instance <- fs::path("instances", session_selected)
      if (dir.exists(instance)) {
        unlink(instance, recursive = TRUE)
      }
      showNotification(ui = paste0("Session ", session_selected, " removed!"), type = "message", duration = 3)
    } else {
      showNotification("Select session first!", type = "error")
    }
  })
}

shinyApp(ui, server)
