####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,            ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section C: Shiny App for Video Coding # # # # # # # # # # # #

###
# This script contains:
# 1. Shiny App for Video Coding


                    ## Part C-1: Video Coding using Abbreviated PORTAAL ----

# We use consensus coding to record various active learning practices   
# See Table S13 for coding items using abbreviated PORTAAL

# The shiny app below facilitates the consensus coding process
ui <- fluidPage(  #Define UI
  titlePanel("MTG Video Consensus Coding"),
  sidebarLayout(
    sidebarPanel(
      numericInput("id_number", "Enter Coding ID **for This Week**:", value = NULL, min = 1), 
      textInput("export_tab", "Export Tab Name (format: Instructor name_recording number):", ""),
      actionButton("run_and_export", "Run!")
    ),
    
    mainPanel(
      textOutput("status")  
    )
  )
)

server <- function(input, output, session) {
  
  gs4_auth(email = TRUE, cache = ".secrets")
  
  sheet_data <- reactiveVal(NULL)  # create a tab to store the loaded sheet data
  analysis_result <- reactiveVal(NULL)  # create a tab to store the analysis result
  
  # Define Google Sheets links 
  sheet_link <- "path 1"  
  export_link <- "path 2" 
  working_link <- "path 3"  #real paths removed.
  
  observeEvent(input$run_and_export, {  #start when "Run!" is clicked
    req(input$export_tab, input$id_number)  # checking information
    output$status <- renderText("Loading data and running analysis...")
    
    data <- googlesheets4::read_sheet(sheet_link) #load the Google Sheets data
    data <- data %>% filter(`Coding ID This Week` == input$id_number)
    working <- data
    
    data$`Timestamp (start) (h:mm:ss)` <- ifelse(grepl("^\\d{1,2}:\\d{2}$", data$`Timestamp (start) (h:mm:ss)`), 
                                                 paste0("00:", data$`Timestamp (start) (h:mm:ss)`), 
                                                 data$`Timestamp (start) (h:mm:ss)`)
    data$`Timestamp (end) (h:mm:ss)` <- ifelse(grepl("^\\d{1,2}:\\d{2}$", data$`Timestamp (end) (h:mm:ss)`), 
                                               paste0("00:", data$`Timestamp (end) (h:mm:ss)`), 
                                               data$`Timestamp (end) (h:mm:ss)`) # Troubleshoot missing hours in timestamp
    
    data$TimeStart <- as_hms(data$`Timestamp (start) (h:mm:ss)`)   #Convert to h/m/s format
    data$TimeEnd <- as_hms(data$`Timestamp (end) (h:mm:ss)`)
    
    data$duration <- as.numeric(data$TimeEnd - data$TimeStart, units = "secs") #in seconds
    data$duration <- round(data$duration, 1)
    
    analysis_result(  #aggregating consensus coders' coding results, see Supporting Information for definitions 
      data %>%
        group_by(Coder) %>%
        summarise(
          TimeClass = sum(duration[`Measure of:` == "Class Time"], na.rm = TRUE),
          TimeStuWorking = sum(duration[`Measure of:` == "Student Working"], na.rm = TRUE),
          TimeStuAlone = sum(duration[`Students are working` == "alone"], na.rm = TRUE),
          TimeStuTogether = sum(duration[`Students are working` == "together"], na.rm = TRUE),
          TimeStuUnknown = sum(duration[`Students are working` == "unknown"], na.rm = TRUE),
          TimeTechIssue = sum(duration[`Measure of:` == "Tech Issues"], na.rm = TRUE),
          TotalQuestion = sum(`Instance of:` == "Question Asked/Answered", na.rm = TRUE),
          CountMC = sum(`About the Question Asked` == "Multiple Choice", na.rm = TRUE),
          CountOpen = sum(`About the Question Asked` == "Open ended question", na.rm = TRUE),
          StuAnswer = sum(grepl(".*\\bStudent verbally\\b.*", `About how the question is answered` , ignore.case = TRUE), na.rm = TRUE),
          StuExplain = sum(grepl(".*\\bStudent explained\\b.*", `About how the question is answered` , ignore.case = TRUE), na.rm = TRUE),
          StuDiscuss = sum(grepl(".*\\bStudents discuss\\b.*", `Other elements present:` , ignore.case = TRUE), na.rm = TRUE),
          AltAnswer = sum(grepl(".*\\bAlternative Answers\\b.*", `Other elements present:` , ignore.case = TRUE), na.rm = TRUE),
          RandomCall = sum(grepl(".*\\bRandom Call\\b.*", `Other elements present:` , ignore.case = TRUE), na.rm = TRUE),
          WorkSheet = sum(`Instance of:` == "Worksheet / in-class assignment", na.rm = TRUE),
          StuQuestion = sum(`Instance of:` == "Student(s) ask content question (break in flow of lecture/class)", na.rm = TRUE),
          AffirmingLanguage = sum(`Instance of:` == "Affirming Language", na.rm = TRUE),
          AffirmingGeneral = sum(grepl(".*\\bGeneric Affirmation\\b.*", `About the "Affirming Language"` , ignore.case = TRUE), na.rm = TRUE),
          AffirmingGrowth = sum(grepl(".*\\bGrowth Mindset Affirmation\\b.*", `About the "Affirming Language"` , ignore.case = TRUE), na.rm = TRUE),
          CourseLogistics = sum(`Focus of the Instructor Messaging` == "Course logistics", na.rm = TRUE),
          Groupwork_Collab = sum(`Focus of the Instructor Messaging` == "Groupwork/collaboration", na.rm = TRUE),
          SmallTalk = sum(`Focus of the Instructor Messaging` == "Small talk", na.rm = TRUE),
          InclusiveClimate = sum(`Focus of the Instructor Messaging` == "Inclusive classroom climate", na.rm = TRUE),
          AcademicExp = sum(`Focus of the Instructor Messaging` == "Instructor shares personal academic experience", na.rm = TRUE),
          PersonalExp = sum(`Focus of the Instructor Messaging` == "Instructor shares personal experience", na.rm = TRUE),
          NonConstr = sum(`Focus of the Instructor Messaging` == "Non-constructive messaging", na.rm = TRUE),
          ScienceSociety = sum(`Instance of:` == "Science & Society", na.rm = TRUE),
          Scientist = sum(`Instance of:` == "Scientist Featured", na.rm = TRUE),
          .groups = 'drop'
        )
    )
    output$status <- renderText("Analysis complete")
    
    sheets <- googlesheets4::sheet_names(export_link)  #creating new tabs
    if (!(input$export_tab %in% sheets)) {
      googlesheets4::sheet_add(export_link, input$export_tab)
    }
    sheets_working <- googlesheets4::sheet_names(working_link)
    if (!(as.character(input$id_number) %in% sheets_working)) {
      # Create the tab if it doesn't exist
      googlesheets4::sheet_add(working_link, as.character(input$id_number))
    }
    
    df <- as.data.frame(analysis_result())
    googlesheets4::range_write(
      ss = export_link,
      data = df,
      sheet = input$export_tab,
      range = "A1",
      reformat = FALSE
    )
    
    df_2 <- as.data.frame(working)
    googlesheets4::range_write(
      ss = working_link,
      data = df_2,
      sheet = as.character(input$id_number),
      range = "A1",
      reformat = FALSE
    )
    output$status <- renderText("Data exported successfully!")
  })
}

shinyApp(ui = ui, server = server)
# any discrepancies are then flagged using Google Sheet conditional formatting function. See SI Section 2 for how we deal with discrepancies. 

# generating active learning related measures and adding them to the final dataset
MasterMerge <- read.csv("C:\\~path~\\MASTER_MERGE.csv")    # the student-level Master data with survey, gradebook, and video data
MasterMerge <- MasterMerge %>%
  mutate(
    Active = TimeStuWorking / (TimeClass - TimeTechIssue), # intensity of active learning
    TotalMessaging = (CourseLogistics + Groupwork_Collab + SmallTalk + InclusiveClimate + SharingAcdExp + SharingExp), # total messaging
    MessagingPH = TotalMessaging*3600 / (TimeClass - TimeTechIssue), # messaging per h
    QuestionPH = TotalQuestion*3600 / (TimeClass - TimeTechIssue), # total questions per h
    AffirmingPH = AffirmingLanguage*3600 / (TimeClass - TimeTechIssue), # total instances of affirming per h
    DiscussionPH = StuDiscuss*3600 / (TimeClass - TimeTechIssue), # discussion section per h
    ActiveLevel = case_when(
      Active < 0.33 ~ "Low",
      Active >= 0.33 ~"High"
    )
  )

