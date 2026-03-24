# classifier.cds — Shiny App
# Launched via classifier.cds::run_classifier()

library(shiny)
library(shinyjs)
library(DT)
library(dplyr)
library(readxl)
library(readr)
library(writexl)
library(tools)
library(lubridate)
library(classifier.cds)

`%||%` <- function(x, y) if (is.null(x)) y else x

APP_CSS <- "
@import url('https://fonts.googleapis.com/css2?family=Lora:wght@400;600&family=Source+Sans+3:wght@300;400;500;600&display=swap');
:root{--bg:#f8f7f4;--bg2:#ffffff;--sidebar:#ffffff;--border:#e5e2db;--border2:#d0ccc4;--text:#1a1917;--text2:#5c5750;--text3:#9c9690;--accent:#2563eb;--accent2:#1d4ed8;--green:#16a34a;--red:#dc2626;--purple:#7c3aed;--shadow:0 1px 3px rgba(0,0,0,0.07),0 1px 2px rgba(0,0,0,0.05);--shadow-md:0 4px 6px rgba(0,0,0,0.07),0 2px 4px rgba(0,0,0,0.05)}
*{box-sizing:border-box}
body{font-family:'Source Sans 3',sans-serif;background:var(--bg);color:var(--text);margin:0;font-size:14px;line-height:1.5}
.app-header{background:var(--bg2);border-bottom:1px solid var(--border);padding:0 28px;height:56px;display:flex;align-items:center;gap:10px;box-shadow:var(--shadow)}
.app-logo{width:32px;height:32px;border-radius:8px;background:var(--accent);display:flex;align-items:center;justify-content:center;color:white;font-family:'Lora',serif;font-size:16px;font-weight:600}
.app-title{font-family:'Lora',serif;font-size:17px;font-weight:600;color:var(--text);letter-spacing:-0.3px}
.app-version{background:#eff6ff;color:var(--accent);font-size:11px;font-weight:600;padding:2px 8px;border-radius:20px;border:1px solid #bfdbfe}
.main-grid{display:grid;grid-template-columns:360px 1fr;min-height:calc(100vh - 56px)}
.sidebar{background:var(--sidebar);border-right:1px solid var(--border);overflow-y:auto}
.content-area{background:var(--bg);padding:24px;overflow-y:auto}
.panel{border-bottom:1px solid var(--border);padding:18px 20px}
.panel:last-child{border-bottom:none}
.panel-title{font-size:10px;font-weight:600;color:var(--text3);letter-spacing:1.2px;text-transform:uppercase;margin:0 0 14px 0;display:flex;align-items:center;gap:8px}
.panel-title::after{content:'';flex:1;height:1px;background:var(--border)}
.step-num{display:inline-flex;align-items:center;justify-content:center;width:20px;height:20px;border-radius:50%;background:var(--accent);color:white;font-size:10px;font-weight:700;flex-shrink:0}
label{font-size:12px!important;font-weight:500!important;color:var(--text2)!important;margin-bottom:5px!important;display:block!important}
.form-control,.selectize-input,textarea.form-control{background:var(--bg2)!important;border:1px solid var(--border2)!important;color:var(--text)!important;border-radius:6px!important;font-size:13px!important;font-family:'Source Sans 3',sans-serif!important;box-shadow:0 1px 2px rgba(0,0,0,0.04)!important;transition:border-color 0.15s!important}
.form-control:focus,.selectize-input.focus{border-color:var(--accent)!important;box-shadow:0 0 0 3px rgba(37,99,235,0.1)!important;outline:none!important}
.selectize-dropdown{background:var(--bg2)!important;border:1px solid var(--border2)!important;box-shadow:var(--shadow-md)!important;border-radius:6px!important}
.selectize-dropdown-content .option{color:var(--text)!important;font-size:13px!important}
.selectize-dropdown-content .option:hover,.selectize-dropdown-content .option.active{background:#eff6ff!important;color:var(--accent)!important}
.selectize-input .item{background:#eff6ff!important;color:var(--accent)!important;border:1px solid #bfdbfe!important;border-radius:4px!important}
#drop_zone_label{border:2px dashed var(--border2);border-radius:8px;padding:20px;text-align:center;cursor:pointer;transition:border-color 0.2s,background 0.2s;background:var(--bg);margin-bottom:10px;display:block}
#drop_zone_label:hover{border-color:var(--accent);background:#eff6ff}
#upload_file_wrap .form-group,#upload_file_wrap label,#upload_file_wrap .input-group,#upload_file_wrap .progress{display:none}
.btn-primary{background:var(--accent)!important;border:none!important;border-radius:6px!important;font-size:13px!important;font-weight:600!important;padding:9px 16px!important;color:white!important;width:100%;box-shadow:0 1px 2px rgba(37,99,235,0.25)!important;transition:background 0.15s!important}
.btn-primary:hover{background:var(--accent2)!important}
.btn-danger{background:var(--red)!important;border:none!important;border-radius:6px!important;font-size:13px!important;font-weight:600!important;padding:9px 16px!important;color:white!important;width:100%;margin-top:6px;transition:background 0.15s!important}
.btn-danger:hover{background:#b91c1c!important}
.btn-success{background:var(--green)!important;border:none!important;border-radius:6px!important;font-size:13px!important;font-weight:600!important;padding:9px 16px!important;color:white!important;width:100%;margin-top:6px}
.btn-success:hover{background:#15803d!important}
.btn-sm-outline{background:transparent!important;border:1px solid var(--border2)!important;border-radius:5px!important;font-size:12px!important;color:var(--text2)!important;padding:5px 10px!important;cursor:pointer;transition:all 0.15s!important}
.btn-sm-outline:hover{border-color:var(--accent)!important;color:var(--accent)!important;background:#eff6ff!important}
.status-bar{font-size:12px;color:var(--text3);background:var(--bg);border:1px solid var(--border);border-radius:6px;padding:9px 12px;margin-top:8px;min-height:36px;white-space:pre-wrap}
.status-ok{color:var(--green)!important}.status-err{color:var(--red)!important}.status-info{color:var(--accent)!important}
.mirror-tag{display:inline-flex;align-items:center;gap:5px;background:#faf5ff;border:1px solid #e9d5ff;border-radius:20px;padding:3px 10px 3px 8px;font-size:11px;color:var(--purple);margin:2px;font-weight:500}
.mirror-tag .rm{cursor:pointer;color:var(--text3);margin-left:2px}
.mirror-tag .rm:hover{color:var(--red)}
#mirror_tags{min-height:28px;display:flex;flex-wrap:wrap;align-items:center}
.data-card{background:var(--bg2);border:1px solid var(--border);border-radius:8px;padding:16px;margin-bottom:14px;box-shadow:var(--shadow)}
.section-header{font-size:11px;font-weight:600;color:var(--text3);letter-spacing:1px;text-transform:uppercase;margin:0 0 12px 0;padding-bottom:8px;border-bottom:1px solid var(--border)}
table.dataTable{background:var(--bg2)!important;color:var(--text)!important;border-collapse:collapse!important;font-size:13px!important;width:100%!important}
table.dataTable thead th{background:var(--bg)!important;color:var(--text2)!important;border-bottom:2px solid var(--border)!important;font-weight:600!important;font-size:11px!important;padding:10px 12px!important;text-transform:uppercase!important}
table.dataTable tbody td{border-bottom:1px solid var(--border)!important;padding:9px 12px!important;color:var(--text)!important}
table.dataTable tbody tr:hover td{background:#f8faff!important}
.dataTables_wrapper{color:var(--text2)!important;font-size:12px!important}
.dataTables_wrapper .dataTables_length select,.dataTables_wrapper .dataTables_filter input{background:var(--bg2)!important;color:var(--text)!important;border:1px solid var(--border2)!important;border-radius:5px!important;font-size:12px!important}
.dataTables_wrapper .dataTables_paginate .paginate_button{color:var(--text2)!important}
.dataTables_wrapper .dataTables_paginate .paginate_button.current{background:var(--accent)!important;border:none!important;color:white!important;border-radius:5px!important}
.def-row{display:grid;grid-template-columns:70px 150px 1fr 34px;gap:6px;align-items:center;margin-bottom:6px}
.def-row input{background:var(--bg2);border:1px solid var(--border2);color:var(--text);border-radius:5px;padding:6px 9px;font-size:12px;width:100%}
.def-row input:focus{border-color:var(--accent);outline:none;box-shadow:0 0 0 2px rgba(37,99,235,0.1)}
.def-remove{background:transparent;border:1px solid var(--border2);color:var(--text3);border-radius:5px;cursor:pointer;padding:5px 8px;font-size:14px}
.def-remove:hover{border-color:var(--red);color:var(--red);background:#fff5f5}
.def-header{font-size:10px;color:var(--text3);font-weight:600;display:grid;grid-template-columns:70px 150px 1fr 34px;gap:6px;margin-bottom:5px;text-transform:uppercase;letter-spacing:0.5px}
.progress-track{background:var(--border);border-radius:4px;height:5px;margin:8px 0;overflow:hidden}
.progress-fill{height:100%;background:linear-gradient(90deg,var(--accent),var(--purple));border-radius:4px;transition:width 0.3s ease}
.token-cell{background:var(--bg);border:1px solid var(--border);border-radius:6px;padding:8px;text-align:center}
.token-cell .t-val{font-size:15px;font-weight:700;color:var(--accent);display:block;line-height:1.2}
.token-cell .t-lbl{font-size:9px;color:var(--text3);text-transform:uppercase;letter-spacing:0.8px;margin-top:2px;display:block}
.col-type-row{display:grid;grid-template-columns:1fr 170px;gap:8px;align-items:end;margin-bottom:6px;padding:10px;background:var(--bg);border:1px solid var(--border);border-radius:6px}
.col-stat{font-size:11px;color:var(--text3);grid-column:1/-1;padding-top:2px}
.numeric-row{display:flex;gap:8px}
.numeric-row>div{flex:1}
.shiny-input-radiogroup .radio label{font-size:13px!important;color:var(--text)!important}
.checkbox label{font-size:13px!important;color:var(--text)!important}
input[type=number]{-moz-appearance:textfield}
input[type=number]::-webkit-inner-spin-button,input[type=number]::-webkit-outer-spin-button{-webkit-appearance:none;margin:0}
hr{border:none;border-top:1px solid var(--border);margin:12px 0}
pre{background:var(--bg)!important;border:1px solid var(--border)!important;border-radius:6px!important;padding:10px!important;font-size:12px!important;color:var(--text2)!important}
.verify-pass{background:#f0fdf4;border:1px solid #86efac;border-radius:6px;padding:10px 12px;font-size:12px;color:var(--green);margin-top:6px}
.verify-fail{background:#fff5f5;border:1px solid #fca5a5;border-radius:6px;padding:10px 12px;font-size:12px;color:var(--red);margin-top:6px}
.verify-row{display:flex;align-items:center;gap:8px;margin-bottom:4px;font-size:12px}
"

ui <- fluidPage(
  useShinyjs(),
  tags$head(tags$style(HTML(APP_CSS))),

  div(class="app-header",
      div(class="app-logo","C"),
      span(class="app-title","Claude Auto-Classifier"),
      span(class="app-version","v2.0")),

  div(class="main-grid",
    div(class="sidebar",

      # STEP 1: FILE
      div(class="panel",
          p(class="panel-title", span(class="step-num","1"), "Source File"),
          tags$label("Select file"),
          tags$label(`for`="shiny_file_upload", id="drop_zone_label",
            tags$div(style="font-size:26px;margin-bottom:6px;","📂"),
            tags$div(id="dz_text",style="font-size:12px;color:var(--text2);",
              tags$strong("Click to browse")," — Excel or CSV")),
          tags$div(id="upload_file_wrap",
            fileInput("shiny_file_upload",NULL,accept=c(".xlsx",".xls",".csv"))),
          tags$script("$(document).on('change','#shiny_file_upload',function(){
            var n=this.files[0]?this.files[0].name:'';
            if(n){var l=document.getElementById('drop_zone_label');
              l.style.borderColor='var(--green)';l.style.background='#f0fdf4';
              document.getElementById('dz_text').innerHTML=
                '<strong style=\"color:var(--green)\">&#10003; '+n+'</strong>';}});"),
          tags$details(style="margin-top:4px;",
            tags$summary(style="font-size:11px;color:var(--text3);cursor:pointer;margin-bottom:6px;",
                         "Or browse by folder path \u25b8"),
            div(style="display:flex;gap:6px;margin-top:6px;",
                textInput("input_folder",NULL,value="",placeholder="Paste folder path here..."),
                tags$button("\u21bb",class="btn-sm-outline",
                            onclick="Shiny.setInputValue('browse_btn',Math.random())",
                            style="white-space:nowrap;padding:6px 10px;height:36px;align-self:flex-end;")),
            selectInput("selected_file",NULL,choices=NULL)),
          checkboxInput("test_mode","Test mode — load first 200 rows only",value=TRUE),
          actionButton("load_file_btn","Load Dataset",class="btn-primary"),
          div(class="status-bar",id="load_status_bar","Waiting for file..."),
          hr(),
          tags$label("Output folder (leave blank = same as input):"),
          textInput("output_folder",NULL,value="",placeholder="Paste output folder path...")),

      uiOutput("sidebar_cols"),
      uiOutput("sidebar_mirror"),
      uiOutput("sidebar_defs"),
      uiOutput("sidebar_classify")),

    div(class="content-area", uiOutput("content_main")))
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    data_raw=NULL, data_work=NULL, data_mirrored=NULL,
    mirror_maps=list(), mirror_cols=c(), mirror_verified=NULL,
    definitions=NULL, final_df=NULL, tokens=NULL,
    log="System ready.", progress=0, classifying=FALSE,
    loaded_file_name=NULL
  )

  add_log <- function(msg)
    rv$log <- paste0(rv$log,"\n",format(Sys.time(),"[%H:%M:%S] "),msg)

  # ── FILE BROWSE ────────────────────────────────────────────────
  observeEvent(input$browse_btn, {
    f <- trimws(input$input_folder)
    if (!dir.exists(f)) { updateSelectInput(session,"selected_file",choices="Folder not found"); return() }
    files <- list.files(f,pattern="(?i)\\.(csv|xlsx|xls)$",full.names=FALSE)
    updateSelectInput(session,"selected_file",
                      choices=if(length(files)==0) "No files found" else files)
  })

  # ── LOAD FILE ──────────────────────────────────────────────────
  observeEvent(input$load_file_btn, {
    use_up <- !is.null(input$shiny_file_upload)
    if (use_up) { path <- input$shiny_file_upload$datapath; fn <- input$shiny_file_upload$name
    } else { req(input$selected_file)
      path <- file.path(trimws(input$input_folder),input$selected_file); fn <- input$selected_file }
    if (!file.exists(path)) {
      runjs("document.getElementById('load_status_bar').className='status-bar status-err';document.getElementById('load_status_bar').innerText='File not found.'"); return() }
    runjs("document.getElementById('load_status_bar').className='status-bar status-info';document.getElementById('load_status_bar').innerText='Loading...'")
    tryCatch({
      ext <- tolower(file_ext(fn))
      df  <- if (ext %in% c("xlsx","xls")) read_excel(path) else read_csv(path,show_col_types=FALSE)
      if (input$test_mode) df <- head(df,200)
      rv$data_raw <- df; rv$data_work <- df; rv$data_mirrored <- df
      rv$mirror_cols <- c(); rv$mirror_maps <- list(); rv$mirror_verified <- NULL
      rv$definitions <- NULL; rv$final_df <- NULL; rv$loaded_file_name <- fn
      add_log(sprintf("Loaded: %s (%d rows, %d cols)",fn,nrow(df),ncol(df)))
      runjs(sprintf("document.getElementById('load_status_bar').className='status-bar status-ok';document.getElementById('load_status_bar').innerText='\\u2713 Loaded %d rows from %s'",nrow(df),fn))
    }, error=function(e) runjs(sprintf("document.getElementById('load_status_bar').className='status-bar status-err';document.getElementById('load_status_bar').innerText='Error: %s'",e$message)))
  })

  # ── STEP 2: COLUMNS ────────────────────────────────────────────
  output$sidebar_cols <- renderUI({
    req(rv$data_raw)
    div(class="panel",
        p(class="panel-title",span(class="step-num","2"),"Columns to Classify"),
        selectInput("classify_cols","Select columns:",choices=names(rv$data_raw),
                    multiple=TRUE,selected=names(rv$data_raw)[1:min(3,ncol(rv$data_raw))]),
        uiOutput("col_type_config"))
  })

  output$col_type_config <- renderUI({
    req(input$classify_cols)
    lapply(input$classify_cols, function(col) {
      div(class="col-type-row",
          div(strong(col,style="font-size:12px;color:var(--text);")),
          selectInput(paste0("ctype_",col),NULL,
                      choices=c("Text","Number","Date MM/DD/YYYY","Date DD/MM/YYYY",
                                "Date YYYY-MM-DD","Date (Excel Serial)"),
                      selected="Text",width="100%"),
          div(class="col-stat",textOutput(paste0("cstat_",col))))
    })
  })

  observe({
    req(rv$data_raw,input$classify_cols)
    df <- rv$data_raw
    for (col in input$classify_cols) {
      ti <- input[[paste0("ctype_",col)]]; if (is.null(ti)) next
      raw <- df[[col]]; cv <- raw; sm <- ""
      tryCatch({
        if (ti=="Number") {
          cv <- suppressWarnings(as.numeric(if(is.character(raw)) gsub("[^0-9.-]","",raw) else raw))
          sm <- sprintf("Range: %s \u2013 %s | NAs: %d",round(min(cv,na.rm=T),2),round(max(cv,na.rm=T),2),sum(is.na(cv)))
        } else if (grepl("Date",ti)) {
          cv <- switch(ti,"Date MM/DD/YYYY"=mdy(raw),"Date DD/MM/YYYY"=dmy(raw),
                          "Date YYYY-MM-DD"=ymd(raw),"Date (Excel Serial)"=as.Date(suppressWarnings(as.numeric(raw)),origin="1899-12-30"))
          sm <- sprintf("Range: %s \u2013 %s",min(cv,na.rm=T),max(cv,na.rm=T))
        } else {
          cv <- as.character(raw)
          sm <- sprintf("Unique: %d | Ex: %s",length(unique(cv[!is.na(cv)])),
                        paste(head(unique(cv[!is.na(cv)]),3),collapse=", "))
        }
      }, error=function(e) sm <<- paste("Parse error:",e$message))
      df[[col]] <- cv
      local({c2<-col;m2<-sm; output[[paste0("cstat_",c2)]] <- renderText(m2)})
    }
    rv$data_work <- df
  })

  # ── STEP 3: MIRROR IDs ─────────────────────────────────────────
  output$sidebar_mirror <- renderUI({
    req(rv$data_raw)
    div(class="panel",
        p(class="panel-title",span(class="step-num","3"),"Mirror ID (Privacy)"),
        tags$small(style="color:var(--text3);font-size:11px;display:block;margin-bottom:8px;",
                   "Shield sensitive columns — AI sees anonymous IDs only."),
        selectInput("mirror_col_select","Add column:",
                    choices=c("\u2014 select \u2014",names(rv$data_raw)),
                    selected="\u2014 select \u2014"),
        actionButton("add_mirror_btn","+ Add Mirror",class="btn-sm-outline",
                     style="width:100%;margin-bottom:8px;"),
        div(id="mirror_tags",uiOutput("mirror_tags_ui")),
        uiOutput("mirror_stats_ui"),
        uiOutput("mirror_verify_ui"))
  })

  observeEvent(input$add_mirror_btn, {
    col <- input$mirror_col_select
    if (col=="\u2014 select \u2014" || col %in% rv$mirror_cols) return()
    rv$mirror_cols <- c(rv$mirror_cols,col)
    rv$mirror_maps[[col]] <- build_mirror_map(rv$data_work[[col]])
    rv$mirror_verified <- NULL
    add_log(sprintf("Mirror: '%s' -> %d IDs",col,length(rv$mirror_maps[[col]])))
  })

  observeEvent(input$remove_mirror, {
    col <- input$remove_mirror
    rv$mirror_cols <- rv$mirror_cols[rv$mirror_cols!=col]
    rv$mirror_maps[[col]] <- NULL; rv$mirror_verified <- NULL
  })

  output$mirror_tags_ui <- renderUI({
    if (length(rv$mirror_cols)==0)
      return(tags$span(style="font-size:11px;color:var(--text3);","No columns mirrored"))
    lapply(rv$mirror_cols, function(col)
      div(class="mirror-tag", tags$span("\u2b21"), tags$span(col),
          tags$span(class="rm",
                    onclick=sprintf("Shiny.setInputValue('remove_mirror','%s',{priority:'event'})",col),"\u00d7")))
  })

  output$mirror_stats_ui <- renderUI({
    if (length(rv$mirror_cols)==0) return(NULL)
    div(style="margin-top:6px;",
        lapply(rv$mirror_cols, function(col)
          tags$div(style="font-size:11px;color:var(--text3);margin-top:2px;",
                   sprintf("'%s': %d values \u2192 %d IDs",col,
                           length(unique(rv$data_work[[col]])),
                           length(rv$mirror_maps[[col]])))))
  })

  observe({
    req(rv$data_work)
    df <- rv$data_work
    for (col in rv$mirror_cols) {
      m <- rv$mirror_maps[[col]]
      if (!is.null(m)) df[[col]] <- apply_mirror(df[[col]],m)
    }
    rv$data_mirrored <- df; rv$mirror_verified <- NULL
  })

  output$mirror_verify_ui <- renderUI({
    if (length(rv$mirror_cols)==0) return(NULL)
    tagList(
      actionButton("verify_mirrors_btn","Verify Mirrors",
                   class="btn-sm-outline",style="width:100%;margin-top:8px;"),
      uiOutput("mirror_verify_results"))
  })

  observeEvent(input$verify_mirrors_btn, {
    req(rv$data_work, rv$data_mirrored, length(rv$mirror_cols)>0)
    restored <- rv$data_mirrored
    for (col in rv$mirror_cols) {
      m <- rv$mirror_maps[[col]]
      if (!is.null(m)) restored[[col]] <- reverse_mirror(restored[[col]],m)
    }
    rv$mirror_verified <- verify_all_mirrors(
      original_df=rv$data_work, mirrored_df=rv$data_mirrored,
      restored_df=restored,    mirror_cols=rv$mirror_cols)
    add_log(if(rv$mirror_verified$all_passed) "Mirror verification: ALL PASSED"
            else "Mirror verification: FAILED")
  })

  output$mirror_verify_results <- renderUI({
    v <- rv$mirror_verified; if (is.null(v)) return(NULL)
    col_res <- v[names(v)!="all_passed"]
    do.call(tagList, lapply(names(col_res), function(col) {
      r <- col_res[[col]]
      div(class=if(r$passed)"verify-pass" else "verify-fail",
          div(class="verify-row",
              span(style="font-size:14px;",if(r$passed)"\u2705" else "\u274c"),
              strong(col)),
          div(style="font-size:11px;margin-left:22px;",
              div(sprintf("Originals hidden: %s",
                          if(r$originals_hidden)"\u2713 Yes"
                          else paste("\u2717 No \u2014",length(r$exposed_values),"exposed"))),
              div(sprintf("MID codes cleared: %s",
                          if(r$mids_cleared)"\u2713 Yes"
                          else paste("\u2717 No \u2014",length(r$remaining_mids),"remain"))),
              div(sprintf("Roundtrip match: %s",
                          if(r$roundtrip_match)"\u2713 Yes"
                          else paste("\u2717 No \u2014",r$mismatch_count,"rows differ")))))
    }))
  })

  # ── STEP 4: DEFINITIONS ────────────────────────────────────────
  manual_defs <- reactiveVal(
    data.frame(id=1:3,name=c("Category A","Category B","Category C"),
               definition=c("First category","Second category","Third category"),
               stringsAsFactors=FALSE))

  observeEvent(input$add_def_row, {
    df <- manual_defs()
    manual_defs(rbind(df,data.frame(id=max(df$id)+1,name="New Category",
                                    definition="Description here",stringsAsFactors=FALSE)))
  })
  observe({
    df <- manual_defs()
    for (i in seq_len(nrow(df))) local({
      rid <- df$id[i]; nk <- paste0("mdef_name_",rid); dk <- paste0("mdef_def_",rid)
      if (!is.null(input[[nk]])) {
        u <- manual_defs(); idx <- which(u$id==rid)
        if (length(idx)) { u$name[idx] <- input[[nk]]; u$definition[idx] <- input[[dk]] %||% u$definition[idx]; manual_defs(u) }
      }
    })
  })
  observeEvent(input$remove_def_row, {
    rid <- as.integer(input$remove_def_row); df <- manual_defs()
    if (nrow(df)>1) manual_defs(df[df$id!=rid,])
  })

  output$sidebar_defs <- renderUI({
    req(rv$data_work)
    div(class="panel",
        p(class="panel-title",span(class="step-num","4"),"Define Classes"),
        radioButtons("def_mode",NULL,
                     choices=c("AI Auto-Generate"="auto","I'll Build Them"="manual"),inline=TRUE),
        conditionalPanel("input.def_mode=='auto'",
          div(class="numeric-row",
              numericInput("min_cls","Min",3,min=1,max=20),
              numericInput("max_cls","Max",7,min=2,max=30)),
          textAreaInput("model_context","Context:",value="",rows=2,
                        placeholder="Describe the data and purpose..."),
          textAreaInput("guidance_text","Guidance / Variable Definitions:",value="",rows=4,
                        placeholder="Define column names, provide strategy hints..."),
          numericInput("sample_n","Sample rows for AI:",value=8,min=0,max=50)),
        conditionalPanel("input.def_mode=='manual'",
          div(class="def-header",span("ID"),span("Name"),span("Definition"),span("")),
          uiOutput("manual_def_builder"),
          actionButton("add_def_row","+ Add Row",class="btn-sm-outline",
                       style="width:100%;margin-top:6px;")),
        actionButton("run_definitions","Set Definitions \u2192",class="btn-primary"))
  })

  output$manual_def_builder <- renderUI({
    df <- manual_defs()
    lapply(seq_len(nrow(df)), function(i) {
      rid <- df$id[i]
      div(class="def-row",
          tags$input(type="text",value=as.character(rid),disabled=NA,
                     style="background:var(--bg);color:var(--text3);border:1px solid var(--border);border-radius:5px;padding:6px 9px;font-size:12px;"),
          tags$input(id=paste0("mdef_name_",rid),type="text",value=df$name[i],
                     style="background:var(--bg2);color:var(--text);border:1px solid var(--border2);border-radius:5px;padding:6px 9px;font-size:12px;",
                     oninput=sprintf("Shiny.setInputValue('mdef_name_%d',this.value)",rid)),
          tags$input(id=paste0("mdef_def_",rid),type="text",value=df$definition[i],
                     style="background:var(--bg2);color:var(--text);border:1px solid var(--border2);border-radius:5px;padding:6px 9px;font-size:12px;",
                     oninput=sprintf("Shiny.setInputValue('mdef_def_%d',this.value)",rid)),
          tags$button(class="def-remove",
                      onclick=sprintf("Shiny.setInputValue('remove_def_row','%d',{priority:'event'})",rid),"\u00d7"))
    })
  })

  observeEvent(input$run_definitions, {
    req(rv$data_mirrored,input$classify_cols); rv$definitions <- NULL
    if (input$def_mode=="auto") {
      add_log("Requesting definitions from Claude...")
      tryCatch({
        res <- generate_definitions(df=rv$data_mirrored,cols=input$classify_cols,
                                    min_cls=input$min_cls,max_cls=input$max_cls,
                                    context=input$model_context,guidance=input$guidance_text,
                                    sample_n=input$sample_n)
        if (!is.null(res$definitions)) {
          rv$definitions <- res$definitions
          rv$tokens <- aggregate_usage(rv$tokens,res$usage)
          add_log(sprintf("\u2713 %d definitions generated",nrow(res$definitions)-1))
        } else add_log(paste("Parse failed. Raw:",substr(res$raw_response,1,200)))
      }, error=function(e) add_log(paste("\u2717",e$message)))
    } else {
      df2 <- manual_defs()
      defs_df <- data.frame(id=df2$id,classification_name=df2$name,
                             definition=df2$definition,stringsAsFactors=FALSE)
      if (!99L %in% defs_df$id)
        defs_df <- rbind(defs_df,data.frame(id=99L,classification_name="Unclassified",
                                             definition="Fallback",stringsAsFactors=FALSE))
      rv$definitions <- defs_df
      add_log(paste("\u2713 Manual definitions loaded:",nrow(defs_df)-1,"categories"))
    }
  })

  # ── STEP 5: CLASSIFY ───────────────────────────────────────────
  output$sidebar_classify <- renderUI({
    req(rv$definitions)
    div(class="panel",
        p(class="panel-title",span(class="step-num","5"),"Run Classification"),
        numericInput("batch_size","Rows per batch:",value=40,min=10,max=150),
        tags$small(style="color:var(--text3);font-size:11px;display:block;margin-bottom:8px;",
                   "Recommended: 40. Smaller = more reliable."),
        actionButton("run_classify","\u25b6 Run Classification",class="btn-danger"),
        uiOutput("classify_progress_ui"),
        downloadButton("download_results","\u2193 Download Excel",class="btn-success"),
        uiOutput("token_ui"))
  })

  output$classify_progress_ui <- renderUI({
    if (!rv$classifying && rv$progress==0) return(NULL)
    pct <- round(rv$progress*100)
    div(div(class="progress-track",div(class="progress-fill",style=sprintf("width:%d%%",pct))),
        tags$span(style="font-size:11px;color:var(--text3);",sprintf("%d%%",pct)))
  })

  output$token_ui <- renderUI({
    u <- rv$tokens; if (is.null(u)) return(NULL)
    inp <- u$input_tokens %||% 0L; out <- u$output_tokens %||% 0L; tot <- inp+out
    tagList(
      tags$hr(style="border-color:var(--border);margin:10px 0;"),
      tags$div(style="font-size:10px;font-weight:600;color:var(--text3);letter-spacing:1px;text-transform:uppercase;margin-bottom:6px;","Token Usage"),
      tags$div(style="display:grid;grid-template-columns:1fr 1fr 1fr;gap:6px;",
        tags$div(class="token-cell",
                 tags$span(class="t-val",formatC(inp,format="d",big.mark=",")),
                 tags$span(class="t-lbl","Input")),
        tags$div(class="token-cell",
                 tags$span(class="t-val",style="color:var(--purple);",formatC(out,format="d",big.mark=",")),
                 tags$span(class="t-lbl","Output")),
        tags$div(class="token-cell",
                 tags$span(class="t-val",style="color:var(--text2);",formatC(tot,format="d",big.mark=",")),
                 tags$span(class="t-lbl","Total"))))
  })

  observeEvent(input$run_classify, {
    req(rv$definitions,rv$data_mirrored)
    df_ai <- rv$data_mirrored; df_orig <- rv$data_work
    defs <- rv$definitions; cols <- input$classify_cols; bsz <- input$batch_size
    def_str <- paste(sprintf("%d: %s \u2014 %s",defs$id,defs$classification_name,defs$definition),collapse="\n")
    rv$classifying <- TRUE; rv$progress <- 0
    all_ids <- integer(nrow(df_ai))
    n_bat <- ceiling(nrow(df_ai)/bsz)
    add_log(sprintf("Starting: %d rows, %d batches",nrow(df_ai),n_bat))
    withProgress(message="Classifying with Claude...",value=0, {
      for (i in seq_len(n_bat)) {
        s <- (i-1)*bsz+1; e <- min(i*bsz,nrow(df_ai))
        br <- classifier.cds:::classify_batch(df_ai[s:e,,drop=FALSE],s:e,cols,def_str,
                                                 model="claude-sonnet-4-5")
        all_ids[s:e] <- br$ids
        rv$tokens <- aggregate_usage(rv$tokens,br$usage)
        rv$progress <- i/n_bat
        incProgress(1/n_bat,detail=sprintf("Batch %d/%d",i,n_bat))
      }
    })
    res_df <- df_orig
    res_df$classification_id <- all_ids
    res_df <- dplyr::left_join(res_df,defs,by=c("classification_id"="id")) %>%
              dplyr::select(-classification_id)
    rv$final_df <- res_df; rv$classifying <- FALSE; rv$progress <- 1
    add_log(sprintf("\u2713 Done. %s",format_usage(rv$tokens)))
  })

  output$download_results <- downloadHandler(
    filename=function() {
      base <- tools::file_path_sans_ext(rv$loaded_file_name %||% "results")
      paste0(base,"_classified_",format(Sys.Date(),"%Y%m%d"),".xlsx")
    },
    content=function(file) {
      req(rv$final_df,rv$definitions)
      out_folder <- trimws(input$output_folder)
      save_path  <- if (nzchar(out_folder) && dir.exists(out_folder))
                      file.path(out_folder,basename(file)) else file
      mirror_sheet <- if (length(rv$mirror_cols)>0)
        do.call(rbind,lapply(rv$mirror_cols,function(col){
          m <- rv$mirror_maps[[col]]
          data.frame(column=col,original=names(m),mirror_id=m,stringsAsFactors=FALSE)}))
        else data.frame(message="No mirrors used",stringsAsFactors=FALSE)
      writexl::write_xlsx(
        list(Classified=rv$final_df,Definitions=rv$definitions,MirrorMaps=mirror_sheet),
        path=save_path)
      if (save_path!=file) file.copy(save_path,file,overwrite=TRUE)
    })

  # ── CONTENT AREA ───────────────────────────────────────────────
  dt_o <- list(pageLength=8,scrollX=TRUE,autoWidth=FALSE,dom="frtip",
               initComplete=JS("function(s,j){$(this.api().table().header()).css({'background':'var(--bg)','color':'var(--text2)'});}"))

  output$content_main <- renderUI({
    tagList(
      if (!is.null(rv$data_work))
        div(class="data-card",p(class="section-header","Data Preview"),DTOutput("prev_data")),
      if (!is.null(rv$definitions))
        div(class="data-card",style="margin-top:12px;",
            p(class="section-header","Classification Definitions"),DTOutput("prev_defs")),
      if (!is.null(rv$final_df))
        div(class="data-card",style="margin-top:12px;",
            p(class="section-header","Results Summary"),DTOutput("prev_summ"),
            hr(),p(class="section-header","Results (first 200 rows)"),DTOutput("prev_res")),
      div(class="data-card",style="margin-top:12px;",
          p(class="section-header","Log"),verbatimTextOutput("log_out",placeholder=TRUE)))
  })

  output$prev_data <- renderDT({ req(rv$data_work)
    datatable(head(rv$data_work,50),options=dt_o,rownames=FALSE) })
  output$prev_defs <- renderDT({ req(rv$definitions)
    datatable(rv$definitions,options=dt_o,rownames=FALSE) })
  output$prev_res  <- renderDT({ req(rv$final_df)
    datatable(head(rv$final_df,200),options=dt_o,rownames=FALSE) })
  output$prev_summ <- renderDT({ req(rv$final_df)
    summ <- rv$final_df %>% dplyr::count(classification_name,name="n") %>% dplyr::arrange(dplyr::desc(n))
    datatable(summ,options=list(pageLength=15,dom="t",scrollX=TRUE,
              initComplete=JS("function(s,j){$(this.api().table().header()).css({'background':'var(--bg)','color':'var(--text2)'});}")),
              rownames=FALSE) })
  output$log_out <- renderText({ rv$log })
}

shinyApp(ui, server)
