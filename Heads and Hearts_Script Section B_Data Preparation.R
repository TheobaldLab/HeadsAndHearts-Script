####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,            ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Oct. 20th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section B: Data Preparation # # # # # # # # # # # #

###
# This script contains:
# 1. Data Cleaning
# 2. Measurement Models
# 3. Data Description


# # IMPORTANT: Filter out students who are under 18 and don't consent before this step # #

                ## Part B-1: Getting survey and grade book files ----
### data processing ####
DataStorage_folder <- "C:\\~path\\Data\01.ReadyToProcess\\RawData"  
file_paths <- dir_ls(path = DataStorage_folder, 
                     regexp = "*\\survey.csv$",   # searching for survey data
                     recurse = TRUE)  #save all files paths
print(file_paths) #checking if we saved all survey files

# A function that loops through all survey files and does the initial clean
process_file <- function(file_path) {
  data <- read_excel(file_path, sheet = 1, col_types = "text")
  data <- data[, -c(1:17)]  #removing some leading columns (location, data, time, etc.)
  consent <- data[, c(1:5)]  #saving consent information for extra confirmation
  data <- data[,-c(1:5)]
  
  data <- data %>%
    mutate(across(1:7, ~ recode(.,   # these are levels for epistemic emotions
                                "1 - Not at all" = 1,
                                "Very Little" = 2,
                                "Moderate" = 3,
                                "Strong" = 4,
                                "5 - Very Strong" = 5,
                                .default = NA_real_
    )))  #recode text-based value to numerical value
  
  data <- data %>%
    mutate(across(9:79, ~ recode(.,     # these are levels for motivational and climate constructs
                                 "Strongly disagree" = 1,
                                 "Disagree" = 2,
                                 "Somewhat disagree"= 3,
                                 "Somewhat agree" = 4,
                                 "Agree" = 5,
                                 "Strongly agree" = 6,
                                 .default = NA_real_
    )))  #re-code text-based value to numerical value
  instructor_name <- basename(file_path)
  instructor_LastName <- str_split(instructor_name, "_")[[1]][1] #save instructor name
  # instructor names are later de-identified using the Letter ID. See SI Table S1 for the ID
  data <- data %>%
    mutate(
      Instructor = instructor_LastName,
    ) #add instructor name
  data <- cbind(data, consent)
  return(data)
}

SurveyData <- map_df(file_paths, process_file)  #call the function to create combined survey file

# Getting mean value after the whole-group CFA (see CFA evidence from Choi et al., 2025 https://doi.org/10.1186/s40594-025-00526-6)
SurveyData[, c(9, 10, 12, 14)] <- lapply(SurveyData[, c(9, 10, 12, 14)], as.numeric) #Value
SurveyData[, c(15, 18, 19, 20, 21, 22)] <- lapply(SurveyData[, c(15, 18, 19, 20, 21, 22)], as.numeric) #Competition
SurveyData[, c(24, 25, 27, 28)] <- lapply(SurveyData[, c(24, 25, 27, 28)], as.numeric) #Mastery
SurveyData[, c(29, 30, 32, 33, 34)] <- lapply(SurveyData[, c(29, 30, 32, 33, 34)], as.numeric) #Relevance
SurveyData[, c(35, 37, 38, 39, 42, 43, 45, 46)] <- lapply(SurveyData[, c(35, 37, 38, 39, 42, 43, 45, 46)], as.numeric) #Trust
SurveyData[, c(55, 56, 57, 58)] <- lapply(SurveyData[, c(55, 56, 57, 58)], as.numeric) #Belonging
SurveyData[, c(59, 60, 62, 63, 64)] <- lapply(SurveyData[, c(59, 60, 62, 63, 64)], as.numeric) #Social comparison concern
SurveyData[, c(65, 66, 67)] <- lapply(SurveyData[, c(65, 66, 67)], as.numeric) #identity safety
SurveyData[, c(68, 69, 72, 73, 74, 75)] <- lapply(SurveyData[, c(68, 69, 72, 73, 74, 75)], as.numeric) #engagement 
SurveyData[, c(76, 77, 78, 79)] <- lapply(SurveyData[, c(76, 77, 78, 79)], as.numeric)  #self efficacy

SurveyData$Value_Avg_Adj <- rowMeans(SurveyData[,c(9,10,12,14)],na.rm = TRUE) #value
SurveyData$Comp_Avg_Adj <- rowMeans(SurveyData[, c(15, 18, 19, 20, 21, 22)], na.rm = TRUE) #competition
SurveyData$Mastery_Avg_Adj <- rowMeans(SurveyData[, c(24, 25, 27, 28)], na.rm = TRUE) #mastery
SurveyData$Relev_Avg_Adj <- rowMeans(SurveyData[, c(29, 30, 32, 33, 34)], na.rm = TRUE) #relevance
SurveyData$Trust_Avg_Adj <- rowMeans(SurveyData[, c(35, 37, 38, 39, 42, 43, 45, 46)], na.rm = TRUE) #trust
SurveyData$Belong_Avg_Adj <- rowMeans(SurveyData[, c(55, 56, 57, 58)], na.rm = TRUE) #belonging
SurveyData$SCC_Avg_Adj <- rowMeans(SurveyData[, c(59, 60, 62, 63, 64)], na.rm = TRUE) #social comparison concern
SurveyData$IDSafe_Avg_Adj <- rowMeans(SurveyData[, c(65, 66, 67)], na.rm = TRUE) #identity safe
SurveyData$SelfE_Avg_Adj <- rowMeans(SurveyData[, c(76, 77, 78, 79)], na.rm = TRUE)  #self efficacy

SurveyData[, 47:54] <- lapply(SurveyData[, 47:54], as.numeric)
SurveyData[, 49] <- 7 - SurveyData[, 49] # reverse coded: control_3
SurveyData[, 51] <- 7 - SurveyData[, 51] # reverse coded: control_5
SurveyData[, 52] <- 7 - SurveyData[, 52] # reverse coded: control_6
SurveyData[, 54] <- 7 - SurveyData[, 54] # reverse coded: control_8
SurveyData$Control_Avg_Adj <- rowMeans(SurveyData[, 47:54], na.rm = TRUE)  #control
SurveyData[, 72] <- 7 - SurveyData[, 72] # reverse coded: engagement_5
SurveyData[, 73] <- 7 - SurveyData[, 73] # reverse coded: engagement_6
SurveyData[, 74] <- 7 - SurveyData[, 74] # reverse coded: engagement_7
SurveyData$Engage_Avg_Adj <- rowMeans(SurveyData[, c(68, 69, 72, 73, 74, 75)], na.rm = TRUE)  #engagement

# importing Gradebook files      
grade_paths <- dir_ls(path = DataStorage_folder, 
                     regexp = "Simplified Gradebook.*\\.csv$",   #searching for gradebook data
                     recurse = TRUE)
# Define a function to process each data file
process_grade <- function(file_path) {
  header <- read.csv(file_path, nrows = 1, header = FALSE, stringsAsFactors = FALSE)
  data <- read.csv(file_path, skip = 1, stringsAsFactors = FALSE)
  data <- data %>% mutate(across(everything(), as.character))
  colnames(data) <- as.character(header[1, ])
  return(data)
}
GradeData <- map_df(grade_paths, process_grade)
# The gradebook data then is cleaned (including transforming letter grade, GPA, and percentage, see SI Section 2 and Table S3)

### Merging Gradebook and Survey data using three identifiable info: name, ID, and email ####
# first merge by ID
merge_ID <- merge_plus(data1 = GradeData,
                       data2 = SurveyData,
                       by = "StudentID",    #matched by students' campus ID, this is their ID assigned by institutions
                       match_type = "exact",
                       unique_key_1 = "ID_Grade",   #this is the ID we assigned for gradebook
                       unique_key_2 = "STU_ID")     #this is the ID we assigned for survey data
print(merge_ID$match_evaluation)  #checking the matching results
matched_ID <- merge_ID$matches  #save merged data
nomatch_ID_grade <- merge_ID$data1_nomatch  #save un-merged from gradebook for the next merging
nomatch_ID_survey <- merge_ID$data2_nomatch  #save un-merged from survey data for the next merging

# second merge by name
merge_name <- merge_plus(data1 = nomatch_ID_grade,   #this is un-merged from first merge
                         data2 = nomatch_ID_survey,  #this is un-merged from first merge
                         by = "Name",  #merged by full name
                         match_type = "exact",
                         unique_key_1 = "ID_Grade",
                         unique_key_2 = "STU_ID")
print(merge_name$match_evaluation)
matched_name <- merge_name$matches  #save merged
nomatch_name_grade <- merge_name$data1_nomatch  #save un-merged
nomatch_name_survey <- merge_name$data2_nomatch  #save un-merged

# third merge by email
merge_email <- merge_plus(data1 = nomatch_name_grade,
                          data2 = nomatch_name_survey,
                          by = "StudentEmail",  #merge by email
                          match_type = "exact",
                          unique_key_1 = "ID_Grade",
                          unique_key_2 = "STU_ID")
print(merge_email$match_evaluation)
matched_email <- merge_email$matches
nomatch_grade <- merge_email$data1_nomatch
nomatch_survey <- merge_email$data2_nomatch   

# Export merged data
write.csv(matched_ID, file = "matched_ID.csv", row.names = FALSE)
write.csv(matched_name, file = "matched_name.csv", row.names = FALSE)
write.csv(matched_email, file = "matched_email.csv", row.names = FALSE)  #checking duplicates after this step

# Export final un-merged data
write.csv(nomatch_grade, file = "unmatched_Grade.csv", row.names = FALSE)
write.csv(nomatch_survey, file = "unmatched_Survey.csv", row.names = FALSE) 
# complete manual merge after this step, see SI Section 2 for detailed process. 
# stacking exact merged data and manual merged data together for the analysis.   
# We refer to the main dataset as MasterMerge 

# Generating z-score
MasterMerge <- MasterMerge %>%
  group_by(Class)%>%  # Class is the unique ID we assigned to our 52 classrooms, see SI Table S1
  mutate(z_aveExam = (AvgExam - mean(AvgExam, na.rm = TRUE)) / sd(AvgExam, na.rm = TRUE)) %>%
  
  ungroup()

# See SI Table S1 for basic sample information


                      ## Part B-2: Generating Identity groups ----
# See SI Table S2 for demographic items used in survey
### First Generation Students ####
MasterMerge <- MasterMerge %>%
  mutate(
    FirstGen = case_when(
      Parent_Education == "Associate degree" ~ "First Generation",
      Parent_Education == "Bachelor's degree" ~ "Continuing Generation",
      Parent_Education == "Doctorate degree (PhD)" ~ "Continuing Generation",
      Parent_Education == "Elementary or middle school" ~ "First Generation",
      Parent_Education == "Master's degree" ~ "Continuing Generation",
      Parent_Education == "Professional degree (for example: MD, JD, DJ, DVM)" ~ "Continuing Generation",
      Parent_Education == "Some college" ~ "First Generation",
      Parent_Education == "Some high school" ~ "First Generation",
      Parent_Education == "Trade or Technical School degree" ~ "First Generation",
      TRUE ~ NA_character_
    )
  )  #After this step, manually deal with missing in case some students wrote any notes for this question. 

### Racial Groups ####    
MasterMerge$ID <- 1:nrow(MasterMerge)  #generate a temp ID for students

race_groups <- c("American Indian or Alaska Native", "Asian", "Black or African American", "Hispanic, Latino, or Spanish","Middle Eastern or North African", "Native Hawaiian or other Pacific Islander", "White" )  #list all race groups
race_data <- MasterMerge %>%
  dplyr::select(STU_ID, Race) %>%
  separate_rows(Race, sep = ",") %>%
  mutate(Race = str_trim(Race)) %>%
  distinct()  # slice the data, save a subset. In this step, look at self-report. 
race_data <- race_data %>%  #Create binary variables for each race group by detecting strings
  mutate(
    is_White = str_detect(Race, regex("White", ignore_case = TRUE)),
    is_Asian = str_detect(Race, regex("Asian", ignore_case = TRUE)),
    is_Black = str_detect(Race, regex("Black or African American", ignore_case = TRUE)),
    is_Hisp = str_detect(Race, regex("Hispanic|Latino|Spanish", ignore_case = TRUE)),
    is_Other = str_detect(Race, regex("Indian|Middle|Native", ignore_case = TRUE))
  ) 

race_binary <- race_data %>%  #collapse data by original ID
  group_by(STU_ID) %>%
  summarise(
    is_Asian = max(is_Asian),
    is_White = max(is_White),
    is_Black = max(is_Black),
    is_Hisp = max(is_Hisp),
    is_Other = max(is_Other)
  )  

race_category <- race_binary %>%  #create one categorical variable
  group_by(STU_ID) %>%
  summarise(
    just_White = as.integer(sum(is_White) == 1 & sum(c(is_Black, is_Asian, is_Hisp, is_Other)) == 0),
    just_Black = as.integer(sum(is_Black) == 1 & sum(c(is_White, is_Asian, is_Hisp, is_Other)) == 0),
    white_asian = as.integer(sum(c(is_White, is_Asian)) > 1 & sum(c(is_Black, is_Hisp, is_Other)) == 0),
    just_Asian = as.integer(sum(is_Asian) == 1 & sum(c(is_White, is_Black, is_Hisp, is_Other)) == 0),
    just_Hisp = as.integer(sum(is_Hisp) == 1 & sum(c(is_White, is_Black, is_Asian, is_Other)) == 0),
  )

race_category <- race_category %>%   #create four groups 
  mutate(
    race_cat = case_when(
      just_White == 1 ~ "Non URM",  # Note: non URM is mentioned as Non-Peer in the manuscript
      just_Black == 1 ~ "Black",
      just_Asian == 1 ~ "Non URM",  
      just_Hisp == 1 ~ "Hispanic",
      white_asian == 1 ~ "Non URM",
      TRUE ~ "Other URM"  # other URM is mentioned as other peer in the main manuscript
    )
  )  
MasterMerge <- left_join(MasterMerge, race_category, by = "STU_ID")  #merging results back to mastermerge

### Gender identity #### 
gender_data <- MasterMerge %>%
  dplyr::select(STU_ID, Gender) %>%
  separate_rows(Gender, sep = ",") %>%
  mutate(Gender = str_trim(Gender)) %>%
  distinct()

gender_data <- gender_data %>%
  mutate(
    is_Male = str_detect(Gender, regex("Masculine",ignore_case = TRUE)),
    is_Female = str_detect(Gender, regex("Female",ignore_case = TRUE)),
    is_Nonconforming = str_detect(Gender, regex("Agender|Genderfluid|Intersex|Questioning|Transgender|", ignore_case = TRUE))
  )

gender_binary <- gender_data %>%
  group_by(STU_ID) %>%
  summarise(
    is_Male = max(is_Male),
    is_Female = max(is_Female),
    is_Nonconforming = max(is_Nonconforming)
  )

gender_category <- gender_binary %>%
  group_by(STU_ID) %>%
  summarise(
    just_Male = as.integer(sum(is_Male) == 1 & sum(c(is_Female, is_Nonconforming)) == 0),
    just_Female = as.integer(sum(is_Female) == 1 & sum(c(is_Male, is_Nonconforming)) == 0),
    just_Nonconforming = as.integer(sum(is_Nonconforming) == 1 & sum(c(is_Male, is_Female)) == 0),
  )

gender_category <- gender_category %>%
  mutate(
    gender_cat = case_when(
      just_Male == 1 ~ "Male",
      just_Female == 1 ~ "Female",
      just_Nonconforming == 1 ~ "Nonconforming",
      TRUE ~ "Nonconforming"
    )
  )

MasterMerge <- left_join(MasterMerge, gender_category, by = "STU_ID")

                    ## Part B-3: Generating Measurement Invariance Evidence ----

### Step 1: getting multi-group CFA evidence, starting from the full item list
# Getting the full item list to begin with
constructs <- list(
  Competition = paste0("Competition_", 1:8),
  RelevanceHelp = paste0("RelevanceHelp_", 1:6),
  Trust = paste0("Trust_", 1:12),
  Mastery = paste0("Mastery_", 1:6),
  Belongingness = paste0("Belongingness_", 1:4),
  SelfEfficacy = paste0("SelfEfficacy_", 1:4),
  Control = paste0("Control_", 1:8),
  Value = paste0("Value_", 1:6)
)

# Generating the model specification (the measurement model) for running CFA
build_model_cfa <- function(name, items) {
  paste0(name, " =~ ", paste(items, collapse = " + "))
}

# Use the measurement model to run CFA
fit_cfa <- function(items, name, data) {
  cfa(build_model_cfa(name, items), data = data,
      estimator = "MLR")
}

# Call the function and run the initial multi-group CFA with the full list (using competition by first-generation status as an example)
MasterMerge_FGN <- MasterMerge[which(MasterMerge$FirstGen == "First Generation"),]      #Disaggregate the data by first-generation status, this is equivalent to using "group = " function in CFA
MasterMerge_CGN <- MasterMerge[which(MasterMerge$FirstGen == "Continuing Generation"),]    
# FGN 
comp_v1_FGN <- fit_cfa(constructs$Competition, "Competition", data = MasterMerge_FGN)   #Run the CFA function for FGN
fitMeasures(comp_v1_FGN, c("cfi", "tli", "rmsea", "srmr"))   #Displaying fitting indices
std <- standardizedSolution(comp_v1_FGN)   #Getting standardized factor loading 
mi_v1_FGN <- modindices(comp_v1_FGN, sort. = TRUE)  #Getting modification indices and find the highest MI
# CGN
comp_v1_CGN <- fit_cfa(constructs$Competition, "Competition", data = MasterMerge_CGN) #Run the CFA function for CGN
fitMeasures(comp_v1_CGN, c("cfi", "tli", "rmsea", "srmr"))   #Displaying fitting indices
std <- standardizedSolution(comp_v1_CGN)   #Getting standardized factor loading 
mi_v1_FGN <- modindices(comp_v1_CGN, sort. = TRUE)  #Getting modification indices and find the highest MI

# Examining factor loading, indices, and modification indices for residual covar and decide which items to remove. 
# For example, the next item to remove is Competition_4
comp_items_v2 <- setdiff(constructs$Competition, "Competition_4")  # Getting the measurement model without Competition_4
# Then, repeat the process again for measurement model without Competition_4
# The final measurement model after Stage 1 is Competition_2,3,5,6,7,8

### Stage 2: Getting measurement Invariance evidence from both chi^2 and changes in indices approaches

# Option 1: Generating a function that run measurement invariance tests based on chi^2 tests through all identity groups (just for reference)
MI_test_chi <- function(construct) {
  groups <- list(   #this step defines all identity groups
    FirstGen = list(data = SurveyData, var = "FirstGen"),
    Gender = list(data = SurveyData, var = "gender_cat"),
    Race = list(data = SurveyData, var = "race_cat")
  )
  results <- list()   # a blank list as staring point
  
  for (group_name in names(groups)) {  #loop through all groups
    group_data <- groups[[group_name]]$data
    group_var <- groups[[group_name]]$var
    
    BaselineFit <- cfa(construct, data = group_data, group = group_var)  #fit baseline models
    MetricIM <- cfa(construct, data = group_data, group = group_var, group.equal = "loadings")  #fit metric invariance models
    ScalarIM <- cfa(construct, data = group_data, group = group_var, group.equal = c("loadings", "intercepts"))  #fit scalar invarinace models
    
    results[[group_name]] <- lavTestLRT(BaselineFit, MetricIM, ScalarIM)  #run model comparison
  }
  return(results)
}

# Option 2 (making final decision from this option): Generating a function that run measurement invariance tests based on changes in fitting indices and dMACS (this function is much slower to run, so one grouping variable at a time)
MI_test_index <- function(items, name, groupings) {
  model <- paste0(name, " =~ ", paste(items, collapse = " + "))
  fit_mg <- function(d, g, equal = "", partial = "")
    cfa(model, data = d, group = g, group.equal = equal, group.partial = partial,
        estimator = "MLR", missing = "fiml", std.lv = TRUE)
  idx <- c("cfi", "rmsea", "srmr")
  
  do.call(rbind, lapply(names(groupings), function(gr) {
    d <- groupings[[gr]]$data; g <- groupings[[gr]]$var
    d <- d[!is.na(d[[g]]), ]; d[[g]] <- as.character(d[[g]])
    
    fc <- fitMeasures(fit_mg(d, g), idx)
    fm <- fitMeasures(fit_mg(d, g, "loadings"), idx)
    fs <- fitMeasures(fit_mg(d, g, c("loadings", "intercepts")), idx)
    
    # dMACS: free one item's loading + intercept, compare each group with the largest
    dmacs <- sapply(items, function(it) {
      f   <- fit_mg(d, g, c("loadings", "intercepts"), c(paste0(name, "=~", it), paste0(it, "~1")))
      est <- lavInspect(f, "est"); labs <- lavInspect(f, "group.label")
      ref <- which.max(unlist(lavInspect(f, "nobs")))
      v <- tapply(d[[it]], d[[g]], var, na.rm = TRUE)[labs]
      n <- tapply(!is.na(d[[it]]), d[[g]], sum)[labs]
      sdp <- sqrt(sum((n - 1) * v) / sum(n - 1))
      max(sapply(setdiff(seq_along(labs), ref), function(k) {
        dl <- est[[ref]]$lambda[it, 1] - est[[k]]$lambda[it, 1]
        dn <- est[[ref]]$nu[it, 1] - est[[k]]$nu[it, 1]
        sqrt((dn + dl * est[[k]]$alpha[1, 1])^2 + dl^2 * est[[k]]$psi[1, 1]) / sdp
      }))
    })
    
    data.frame(grouping = gr,
               config_cfi = fc[["cfi"]], config_rmsea = fc[["rmsea"]], config_srmr = fc[["srmr"]],
               metric_dCFI = fm[["cfi"]] - fc[["cfi"]], metric_dRMSEA = fm[["rmsea"]] - fc[["rmsea"]],
               scalar_dCFI = fs[["cfi"]] - fm[["cfi"]], scalar_dRMSEA = fs[["rmsea"]] - fm[["rmsea"]],
               max_dMACS = max(dmacs), worst_item = names(which.max(dmacs)))
  }))
}
# Run Competition after Stage 1 for first-generation status
mi_summary(c("Competition_2", "Competition_3", "Competition_5", "Competition_6", "Competition_7", "Competition_8"), "Competition", groupings = "FirstGen")
# Examining changes in fitting indices and dMACS from results
# The final measurement model after Stage 2 is Competition_2,6,7,8


# Using the MI evidence to generate weighted average latent measure
MasterMerge <- MasterMerge %>%
  mutate(
    across(starts_with("Competition_"), ~ as.numeric(as.character(.))),
    CompMI = (Competition_2 + Competition_6 * 1.37 + Competition_7 * 1.37 + Competition_8 * 1.20) / 4,
    
    across(starts_with("RelevanceHelp_"), ~ as.numeric(as.character(.))),
    RelevMI = (RelevanceHelp_2 + RelevanceHelp_3*.993 + RelevanceHelp_4*.999 + RelevanceHelp_5*1.007 + RelevanceHelp_6*.986)/5,
    
    across(starts_with("Trust_"), ~ as.numeric(as.character(.))),
    TrustMI = (Trust_1 + Trust_3*1.013 + Trust_4*1.010 + Trust_5*1.256 + Trust_8*1.275 +  Trust_11*1.192 + Trust_12*1.144)/7,
    
    across(starts_with("Mastery_"), ~ as.numeric(as.character(.))),
    MasteryMI = (Mastery_2 +  Mastery_4*1.190 + Mastery_6*1.122)/3,
    
    across(starts_with("Belongingness_"), ~ as.numeric(as.character(.))),
    BelongMI = (Belongingness_2 + Belongingness_3*1.120 + Belongingness_4*1.109)/3,
    
    across(starts_with("SelfEfficacy_"), ~ as.numeric(as.character(.))),
    SelfEfficacyMI = (SelfEfficacy_1 + SelfEfficacy_2*1.023 + SelfEfficacy_3*1.067 + SelfEfficacy_4*0.924)/4,
    
    across(starts_with("Control_"), ~ as.numeric(as.character(.))),
    ControlMI = (Control_3 +  Control_5*1.028 + Control_6*0.977 + Control_8*0.928)/4,
    
    across(starts_with("Value_"), ~ as.numeric(as.character(.))),
    ValueMI = (Value_1 + Value_2*1.095 + Value_6*0.985)/3,
    
  )


                  ## Part B-4: Describing sample ----

### Generating data distribution (Fig 1B) ####
# We use a summarizing table with one instructor per row, with institution address information included
summary <- read.csv("C:\\~path~\\summary.csv")  # the classroom-level summary of basic sample information
summary <- summary %>%
  mutate(full_location = paste(university, city, state, "USA", sep = ", "))  #getting institutions' full address

summary_geo <- summary %>%
  geocode(full_location, method = "osm", lat = lat, long = lon)  #getting geo information

set.seed(123)
summary_geo <- summary_geo %>%
  mutate(
    lon_jitter = lon + rnorm(n(), 0, 0.15),
    lat_jitter = lat + rnorm(n(), 0, 0.1)
  )
us_map <- map_data("state")

ggplot() +
  geom_polygon(  #base US map
    data = us_map,
    aes(x = long, y = lat, group = group),
    fill = "gray95",
    color = "white"
  ) +
  
  geom_point(
    data = summary_geo,
    aes(
      x = lon_jitter,
      y = lat_jitter,
      size = Enrollment,
      color = Discipline
    ),
    alpha = 0.8
  ) +
  
  scale_size_continuous(range = c(2, 10)) +
  coord_fixed(1.3) +
  labs(
    size = "Class Size",
    fill = "Discipline"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.box.just = "center",
    
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    )
  )+
  guides(
    fill = guide_legend(
      title.position = "left",
      title.hjust = 0.5,
      nrow = 1
    ),
    size = guide_legend(
      title.position = "left",
      title.hjust = 0.5,
      nrow = 1
    ),
    color = guide_legend(override.aes = list(size=5))
  )+
  scale_colour_paletteer_d("nationalparkcolors::Acadia")  #change color paletter to fit the overall theme of Fig 1

