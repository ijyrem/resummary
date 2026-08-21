library(shiny)
library(shinyjs)
library(openxlsx)
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(tibble)
library(rlang)
library(pheatmap)


# Workaround for Chromium Issue 468227 - no file to download
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}


ui <- fluidPage(
  
  useShinyjs(),
  
  titlePanel("ReSummary"),
  
  fileInput("file", "Upload Summary File", accept = ".xlsx"),
  
  br(),
  
  textOutput("status"),
  
  br(),
  
  downloadButton("download", "Download Processed File"),
  
  br(),
  br(),
  
  tabsetPanel(
    tabPanel(
      "Table",
      br(),
      tableOutput("preview")
    ),
    tabPanel(
      "Heatmap",
      br(),
      div(
        style = "border: 1px solid #ddd; padding: 10px; height: 500px; width: 700px; resize: both; overflow: auto;",
        plotOutput("image", width = "100%", height = "100%")
      ),
      br(),
      br(),
    )
  )
)

server <- function(input, output, session){
  
  disable("download")
  
  output$status <- renderText("Upload an Excel file to begin.")
  
  result <- reactiveVal(NULL)
  output_filename <- reactiveVal(NULL)
  
  observeEvent(input$file,{
    
    disable("download")
    
    output$status <- renderText("Processing file...")
    
    tryCatch({
      withProgress(message = "Processing...", value = 0, {
        
        incProgress(0.1, detail = "Loading workbook")
        
        infile <- input$file$datapath
        
        
        ##############################################
        ## resummary.R
        ##############################################
        
        sheets <- excel_sheets(infile)
        sheets <- sheets[grepl("^[0-9]", sheets)]
        
        wb <- loadWorkbook(infile)
        
        incProgress(0.25, detail = "Reading sheets")
        
        tables <- lapply(sheets, function(s) {
          readWorkbook(wb, sheet = s, startRow = 4)
        })
        
        names(tables) <- str_extract(sheets, "[A-H][0-9]+")
        
        if("failed_samples" %in% excel_sheets(infile)) {
          failed <- readWorkbook(wb, sheet = "failed_samples") %>%
            pull(Filename) %>%
            str_extract("[A-H][0-9]+")
        } else {
          failed <- character(0)
        }
        
        
        incProgress(0.5, detail = "Processing data")
        
        processed <- imap(tables, function(tbl, sheet){
          
          sample <- as.character(tbl[[3]])
          vals <- tbl[[1]]
          
          na_count <- sum(is.na(sample) | sample == "")
          
          if(na_count > 1)
            return(NULL)
          
          sample[is.na(sample) | sample == ""] <- 0
          
          tibble(sample = sample) %>%
            mutate(!!sym(sheet) := vals)
        })
        
        processed <- compact(processed)
        
        merged_table <-
          reduce(processed, full_join, by = "sample") %>%
          mutate(across(-sample, ~replace_na(.x,0)))
        
        cols <- merged_table$sample
        
        well <- str_extract(c(colnames(merged_table)[-1], failed), "[A-H][0-9]+")
        row <- str_extract(well,"[A-H]")
        col <- as.integer(str_extract(well,"[0-9]+"))
        
        merged_table[failed] <- lapply(failed, function(x) NA_real_)
        
        merged_table <- merged_table[,c(1,order(col,row)+1)]
        
        merged_table <- merged_table %>% mutate(sample = as.numeric(sample)) %>%
          arrange(desc(sample)) %>%
          pivot_longer(-sample, names_to = "Sample", values_to = "value") %>%
          pivot_wider(names_from = sample, values_from = value)
        
        FS_cols <- as.character(as.numeric(cols)[as.numeric(cols) %% 3 != 0])
        final_table <- merged_table %>% mutate(EE = 100 - `0`, FS = rowSums(across(all_of(FS_cols)))) %>%
          relocate(c(EE, FS), .after = "Sample")
        
        
        ##############################################
        ## End
        ##############################################
        
        incProgress(0.9, detail = "Preparing output")
        
        result(final_table)
        
        output_filename(paste0("resummary_", tools::file_path_sans_ext(input$file$name), ".xlsx"))
        
        incProgress(1)
      })
      
      
      output$image <- renderPlot({
        # Draw heatmap
        mat <- as.matrix(merged_table[, -1])
        mat <- as.matrix(sapply(merged_table[, -1], as.numeric))
        mat_log <- log2(mat + 1)
        rownames(mat_log) <- merged_table[[1]]
        
        legend_breaks <- seq(min(mat_log, na.rm = TRUE), max(mat_log, na.rm = TRUE), length.out = 6)
        legend_labels <- paste0(round(2^legend_breaks - 1), "%")
        pheatmap(mat_log, cluster_rows = FALSE, cluster_cols = FALSE, fontsize = 12, angle_col = 0,
                 color = colorRampPalette(c("royalblue", "grey", "red"))(100),
                 legend_breaks = legend_breaks, legend_labels = legend_labels)
        
      })
      
      
      output$preview <- renderTable({
        result()
      })
      
      output$status <- renderText("✓ Processing complete! Click 'Download Processed File'.")
      
      enable("download")
      
    }, error = function(e) {
      
      # Clear old results
      result(NULL)
      
      disable("download")
      
      output$status <- renderText(
        "Processing failed."
      )
      
      showNotification(
        "⚠️ Unable to process this workbook. Please check the uploaded file and try again.",
        type = "error",
        duration = 10
      )
    })
  })
  
  output$download <- downloadHandler(
    
    filename = function(){
      output_filename()
    },
    
    content = function(file){
      write.xlsx(result(), file)
    }
    
  )
  
}

shinyApp(ui, server)

