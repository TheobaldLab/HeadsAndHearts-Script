####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,           ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section G: Instructor Effects # # # # # # # # # # # #

###
# This script contains:
# 1. Instructor effects on Active Learning Intensity
# 2. Randomization test

                ##  Part G-1: Instructor effects on Active Learning Intensity  ----
instructor_effect <- read.csv("C:\\~path~\\ALInstructorEffects.csv")

### Summary statistics ----

summary_tbl <- do.call(rbind, lapply(c("sum_TotalQuestionPerHr", "sum_PctMC", 
                                       "sum_PctStuDiscuss", "sum_PctStuAnswer",
                                       "sum_PctStuExplain", "sum_PctAltAnswer",
                                       "sum_PctRandomCall", "sum_WorkSheetPerHr",
                                       "sum_StuQuestionPerHr"),
                                     function(x){
                                       tmp <- c(x,
                                                mean(instructor_effect[[x]], na.rm=T),
                                                sd(instructor_effect[[x]], na.rm=T),
                                                range(instructor_effect[[x]], na.rm=T)) |> 
                                         as.data.frame() |> t()
                                       rownames(tmp) <- NULL
                                       colnames(tmp) <- c("practice", "mean", "sd", "min", "max")
                                       return(tmp)
                                     }))

summary_tbl <- as.data.frame(summary_tbl)

table1 <- summary_tbl
table1$mean <- as.numeric(table1$mean)
table1$sd <- as.numeric(table1$sd)
table1$min <- as.numeric(table1$min)
table1$max <- as.numeric(table1$max)

table1$mean_sd <- paste0(round(table1$mean,3), " ± ", round(table1$sd, 3))
table1$range <- paste0(round(table1$min,3), " - ", round(table1$max, 3))

table1 <- table1 |> dplyr::select(practice, mean_sd, range)
#write.csv(x = table1, file = "SuppTableG1_summary_stats.csv", row.names = F)


### Regressions: student work time ~ instructor practices ----

summary(lm(sum_PctStuWorking ~ sum_TotalQuestionPerHr, data = instructor_effect))

stu_work_output <- do.call(rbind, lapply(c("sum_TotalQuestionPerHr", "sum_PctMC", 
                                           "sum_PctStuDiscuss", "sum_PctStuAnswer",
                                           "sum_PctStuExplain", "sum_PctAltAnswer",
                                           "sum_PctRandomCall", "sum_WorkSheetPerHr",
                                           "sum_StuQuestionPerHr"),
                                         function(x){
                                           mod_out <- as.data.frame(summary(
                                             lm(formula = as.formula(
                                               paste0("sum_PctStuWorking ~", x )),
                                               data = instructor_effect))$coefficients)
                                           colnames(mod_out) <- c("est", "se", "tval", "pval")
                                           mod_out$variable <- x
                                           mod_out$predictor <- rownames(mod_out)
                                           rownames(mod_out) <- NULL
                                           mod_out$r.squared <- summary(
                                             lm(formula = as.formula(
                                               paste0("sum_PctStuWorking ~", x )),
                                               data = instructor_effect))$r.squared
                                           mod_out <- mod_out |> dplyr::select(variable, predictor, everything())
                                           return(mod_out)
                                         }))


stu_work_output |> filter(predictor != "(Intercept)" & pval < .05)
#write.csv(x = stu_work_output, file = "TableG1_regression_results.csv", row.names = F)
## Codes above creates Tables S38 and S39

### Figure: forest plot of regression results ----
## Fig S10
stu_work_output|> 
  filter(predictor != "(Intercept)") |>
  mutate(psig = ifelse(pval < .05, "sig", "nonsig")) |>
  mutate(predictor = forcats::fct_relevel(predictor,
                                          "sum_StuQuestionPerHr","sum_WorkSheetPerHr",
                                          "sum_PctRandomCall","sum_PctAltAnswer",
                                          "sum_PctStuExplain","sum_PctStuAnswer",
                                          "sum_PctStuDiscuss","sum_PctMC",
                                          "sum_TotalQuestionPerHr")) |>
  ggplot(aes(x = est, y = predictor, color = predictor)) + #color = predictor
  geom_point(aes(shape = psig), size = 4) +
  geom_vline(aes(xintercept = 0), linetype="dashed", linewidth=.5, color = "grey25") + 
  geom_errorbarh(aes(xmin = est-(1.96*se), xmax = est+(1.96*se), alpha = psig),
                 linewidth = 1.5,
                 height = .5) +
  labs(x = "Beta ± 95% CI", y = "", title = "", color = "") + 
  scale_color_brewer(palette = "Paired") +
  scale_alpha_manual(values = c(0.75, 1)) +
  scale_shape_manual(values = c(1, 19)) +
  scale_y_discrete(labels = c("Student-generated\nquestions per hour",
                              "Worksheets per hour",
                              "Proportion of questions\nthat used random call",
                              "Proportion of questions with\nalternative answers provided",
                              "Proportion of questions\nstudents explained",
                              "Proportion of questions\nstudents answered",
                              "Proportion of questions\nstudents discussed",
                              "Proportion of questions\nthat were multiple choice",
                              "Total questions\nasked per hour")) +
  guides(alpha = "none", shape = "none") +
  theme_classic() +
  theme(legend.position = "none", 
        axis.title.x = element_text(family="Helvetica", color = "black", size = 10, face = "bold"), 
        axis.text = element_text(family="Helvetica", color = "black", size = 10),
        legend.text = element_text(family="Helvetica", color = "black", size = 10),
        legend.title = element_blank(),
        axis.title.y = element_blank(), 
        axis.line.y = element_blank(),
        axis.ticks.y = element_blank())



                                ##  Part G-2: Data preparation and processing  ----

# define characteristics names   
practice_names <- tibble(
  practice = c("Enrollment", "class_median_exam",  "adjusted_grading", "percent_exam", "exam_retake_policy", "number_of_exams", 
               "exam_drop"  , "StuDiscussPerQ",  "Groupwork_CollabPerHr",  "low_structure", "moderate_structure", "high_structure", 
               "TotalQuestionPerHr", "StuExplainPerQ", "CourseLogisticsPerHr", "SharingExp"            
               , "InclusiveClimatePerHr", "AffirmingLanguagePerHr", "biology", "chemistry"),
  practice_names = c("Enrollment", "Class median exam score", "Use adjusted grading", "Percent of grade exams", "Allow exam retake(s)", 
                     "Number of exams", "Allow exam drop(s)"  , "% Questions students discuss",  "Reminders to work together", "Low structure" , 
                     "Moderate structure", "High structure", "Questions posed to students", "% Questions students explain", "Course logistics reminders", "Sharing experiences"  
                     , "Inclusive climate messaging", "Affirming language", "Biology", "Chemistry"))
included_vars_metadata <- metadata %>%
  left_join(practice_names, by = c(variable_name = "practice"))%>%
  relocate(practice_names, .before = group)
  
  
  included_vars_metadata 
included_vars_metadata %>% write_csv(here("data-out", "instructor_variable_definitions_table.csv"))

# Syllabi Data
syllabi_data <- read_csv(here("data-in", "syllabi_data.csv"))
student_data <- MasterMerge %>%    #select related vars
  select(
    Class, STU_ID,
    TrustMI, 
    RelevMI,
    MasteryMI,
    CompMI,
    ControlMI,
    ValueMI,
    BelongMI,
    SelfEfficacyMI, 
    FirstGen
  )

# Combine datasets   
class_data <- MasterMerge %>%
  select(Class, Institution, Discipline, Enrollment, TimeClass:ActiveLevel)%>%
  distinct()%>%
  full_join(class_median_exams, by = "Class")%>% #add class median to class data
  full_join(syllabi_data_01, by = "Class")%>% #add syllabi data
  
  mutate(
    # create a unique class id for each class, shuffle so not just in alphabetical order
    Class_id = sample(n()))

joined_data <- student_data %>% 
  full_join(class_data)%>%
  select(-Class)

# Video data
standardized_data <- joined_data %>%
  mutate(
    AdjTimeClass = TimeClass - TimeTechIssue,
    PctStuWorking = TimeStuWorking/AdjTimeClass,
    PctStuWorkingAlone = TimeStuWorkingAlone/AdjTimeClass,
    PctStuWorkingTogether = TimeStuWorkingTogether/AdjTimeClass,
    WorkSheetPerHr = 3600*WorkSheet/AdjTimeClass,  #class time is recorded in second, multiplied by 3600 to have these measures by hours. 
    TotalQuestionPerHr = 3600*TotalQuestion/AdjTimeClass,
    MCPerHr = 3600*CountMC/AdjTimeClass,
    OpenEndedPerHr = 3600*CountOpenEnded/AdjTimeClass,
    StuDiscussPerQ = StuDiscuss/TotalQuestion,
    StuAnswerPerHr = 3600*StuAnswer/AdjTimeClass,
    StuExplainPerQ = StuExplain/TotalQuestion,
    RandomCallPerHr = 3600*RandomCall/AdjTimeClass,
    AltAnswerPerHr = 3600*AltAnswer/AdjTimeClass,
    AffirmingLanguagePerHr = 3600*AffirmingLanguage/AdjTimeClass,
    AffirmingGrowthPerHr = 3600*AffirmingGrowth/AdjTimeClass,
    CourseLogisticsPerHr = 3600*CourseLogistics/AdjTimeClass,
    Groupwork_CollabPerHr = 3600*Groupwork_Collab/AdjTimeClass,
    SmallTalkPerHr = 3600*SmallTalk/AdjTimeClass,
    InclusiveClimatePerHr = 3600*InclusiveClimate/AdjTimeClass,
    
    #combining personal and academic experience
    SharingExpPerHr = 3600*(SharingAcdExp + SharingExp)/AdjTimeClass,
    NonConstructiveMessagingPerHr = 3600*NonConstructiveMessaging/AdjTimeClass
    
  )

# Further code the syllabi data  
binary_data <- standardized_data %>%
  mutate(
    FirstGen = ifelse(FirstGen == "First Generation", 1, 0),
    high_structure = ifelse(overall_structure == "high", 1, 0),
    moderate_structure = ifelse(overall_structure == "moderate", 1, 0),
    low_structure = ifelse(overall_structure == "low", 1, 0),
    biology = ifelse(Discipline == "Biology", 1, 0),
    chemistry = ifelse(Discipline == "chemistry", 1, 0))

# Define instructor practice vars for later use
instructor_practice_vars <-c("adjusted_grading", "exam_drop", "exam_retake_policy", "percent_exam",
                             "number_of_exams", "CourseLogisticsPerHr", "AffirmingLanguagePerHr",  "InclusiveClimatePerHr", 
                             "SharingExp", "StuDiscussPerQ", "StuExplainPerQ", "Groupwork_CollabPerHr", "high_structure", 
                             "moderate_structure", "low_structure", "TotalQuestionPerHr")
numeric_practices <- c("percent_exam", "number_of_exams", "CourseLogisticsPerHr", "AffirmingLanguagePerHr", "InclusiveClimatePerHr",
                       "StuDiscussPerQ", "StuExplainPerQ", "Groupwork_CollabPerHr", "TotalQuestionPerHr")
binary_practices <- c("adjusted_grading", "exam_drop", "exam_retake_policy", "drop_policy",  "retake_policy", "SharingExp", "Worksheet",
                      "high_structure", "moderate_structure", "low_structure")

#generating instructor-level data

student_level_data <- binary_data
practice_vars <- c(instructor_practice_vars, "Enrollment", "class_median_exam", "biology", "chemistry")
#calculate class level difference in mean inclusive climate constructs between first and continuing generation students
first_gen_constructs <- student_level_data %>%
  pivot_longer(cols = TrustMI:SelfEfficacyMI, values_to = "value", names_to = "construct")%>%
  group_by(Class_id, construct, FirstGen)%>%
  summarize(mean = mean(value, na.rm = TRUE))%>%
  filter(is.na(FirstGen)==FALSE)%>%
  pivot_wider(names_from = FirstGen, values_from = mean)%>%
  mutate(difference = abs(`1`-`0`))%>% #will be negative if inequity, coding this way so top 5 makes sense
  rename(mean_FG = "1",
         mean_CG = "0")%>%
  pivot_longer(cols = mean_CG:difference, names_to = "stat", values_to = "value")
#calculate class mean of inclusive climate constructs for all students 
class_mean_constructs <- student_level_data %>% 
  pivot_longer(cols = TrustMI:SelfEfficacyMI, values_to = "value", names_to = "construct")%>%
  group_by(Class_id, construct)%>%
  summarize(value = mean(value, na.rm = TRUE))%>%
  mutate(stat = "class_mean")%>%
  bind_rows(first_gen_constructs)
#instructor level data
instructor_practices <- student_level_data%>%    # we remove courses without syllabi, exams, and has fewer than 50 students. 
  select(Class_id, all_of(practice_vars))%>% #select relevant class vars
  distinct()%>% #collapse from student level to class level - one entry per class
  left_join(class_mean_constructs, by = "Class_id")%>% #join with class mean constructs
  group_by(stat, construct)%>%
  mutate(rank = rank(desc(value)),#rank each class
         rank = ifelse(stat == "difference", 40-rank, rank))%>% #reverse difference rank so smallest inequity is highest ranked (lowest value)
  ungroup()





# Checking preliminary distributions
instructor_practices %>% 
  distinct(Class_id, .keep_all = TRUE)%>%
  select(all_of(instructor_practice_vars), Class_id)%>%
  pivot_longer(cols = instructor_practice_vars, values_to = "value", names_to = "practice")%>%
  ggplot(aes(x = value))+
  geom_histogram()+
  facet_wrap(~practice, scale = "free_x")+
  theme_classic()


# Checking ICC
trust_null_model <- lmer(TrustMI ~ 1 + (1|Class_id), data = student_level_data)  #trust
icc_trust <- icc(trust_null_model)
print(icc_trust)

comp_null_model <- lmer(CompMI ~ 1 + (1|Class_id), data = student_level_data)  #competition
icc_comp <- icc(comp_null_model)
print(icc_comp)

relev_null_model <- lmer(RelevMI ~ 1 + (1|Class_id), data = student_level_data)  #relevance
icc_relev <- icc(relev_null_model)
print(icc_relev)

mastery_null_model <- lmer(MasteryMI ~ 1 + (1|Class_id), data = student_level_data)  #mastery
icc_mastery <- icc(mastery_null_model)
print(icc_mastery)


                            ## Part G-3: Selecting top-five and bottom-five classes  ----

### Create visual comparison of ranking based on first gen mean, overall mean, continuing gen mean, and difference (inequity between first and continuing generation) See Fig S11 ####
environment_construct <- c("TrustMI", "CompMI", "MasteryMI", "RelevMI")

instructor_practices %>%    
  filter(construct %in% environment_construct )%>%
  ggplot(aes(y = as.factor(Class_id), x = stat, fill = rank))+
  geom_tile()+
  
  facet_wrap(~construct, nrow = 1)+
  scale_fill_viridis_c(direction = -1)+
  geom_text(aes(label = rank), color = "black", size = 4)+
  theme(axis.text.x = element_text(angle = 90))+
  labs(y = "Class ID", x = "Potential ranking metrics")

ggsave(here("plots","choose.png"),  width = 6, height = 10)


### Functions to identify top five and bottom five courses and return their class ids ####
top_5_id_fun <- function(instructor_practices, chosen_construct){
  
  #select top 10 class_ids based on overall class mean
  top_10_class_mean <- instructor_practices %>% 
    filter(construct == chosen_construct)%>%
    filter(stat == "class_mean")%>%
    arrange(rank)%>%
    slice_head(n = 10)%>%
    rename(class_rank = "rank")%>%
    select(Class_id, class_rank)
  
  #select top 10 class_ids based on first generation student class mean
  top_10_fg_mean <- instructor_practices %>% 
    filter(construct == chosen_construct)%>%
    filter(stat == "mean_FG")%>%
    arrange(rank)%>%
    slice_head(n = 10)%>%
    rename(fg_rank = "rank")%>%
    select(Class_id, fg_rank)
  
  
  #select top 5 based on the five classes that are best for first gen students that are also in the top 10 for all students
  top_5 <- top_10_class_mean %>%
    inner_join(top_10_fg_mean, by = "Class_id")%>%
    arrange(fg_rank)%>%
    slice_head(n = 5) %>%
    pull(Class_id)
  
  return(top_5)
  
}

bottom_5_id_fun <- function(instructor_practices, chosen_construct){
  
  #select bottom ten class_ids based on overall class mean
  bottom_10_class_mean <- instructor_practices %>% 
    filter(construct == chosen_construct)%>%
    filter(stat == "class_mean")%>%
    arrange(desc(rank))%>%
    slice_head(n = 10)%>%
    rename(class_rank = "rank")%>%
    select(Class_id, class_rank)
  
  #select bottom 10 class_ids based on first generation student class mean
  bottom_10_fg_mean <- instructor_practices %>% 
    filter(construct == chosen_construct)%>%
    filter(stat == "mean_FG")%>%
    arrange(desc(rank))%>%
    slice_head(n = 10)%>%
    rename(fg_rank = "rank")%>%
    select(Class_id, fg_rank)
  
  
  #select bottom 5 based on the five classes that are worst for first gen students that are also in the bottom 10 for all students
  bottom_5 <- bottom_10_class_mean %>%
    inner_join(bottom_10_fg_mean, by = "Class_id")%>%
    arrange(desc(fg_rank))%>%
    slice_head(n = 5) %>%
    pull(Class_id)
  
  return(bottom_5)
  
}

# Function to return table that indicates top-five and bottom-five selections   
add_cat_fun <- function(instructor_practices, chosen_construct){
  
  top_5 <- top_5_id_fun(instructor_practices, chosen_construct)
  bottom_5 <- bottom_5_id_fun(instructor_practices, chosen_construct)
  
  data_w_cat <- instructor_practices %>%
    filter(construct == chosen_construct)%>%
    filter(stat == "mean_FG")%>%
    mutate(category = ifelse(Class_id %in% top_5, "top five", 
                             ifelse(Class_id %in% bottom_5, "bottom five", "other")))%>%
    select(-value)%>%
    
    #switch bottom five and top five for competition - result top five = five classes w lowest
    #competition
    mutate(category1 = ifelse(construct == "CompMI" & category == "top five", "bottom five",
                              ifelse(construct == "CompMI" & category == "bottom five", "top five", category)),
           category = category1)%>% 
    select(-category1)
  
}

### Generating Top five and bottom five rank table; Table S40 ####
construct_list <- c("TrustMI", "CompMI", "RelevMI", "MasteryMI")

rank_table <- tibble(
  Class_id = numeric(),
  construct = character(),
  first_gen_rank = numeric(),
  class_overall_rank = numeric(),
  category = character()
)

for (i in 1:length(construct_list)){
  
  chosen_construct <- construct_list[i]
  
  overall_rank <- instructor_practices %>%
    filter(stat == "class_mean")%>%
    filter(construct == chosen_construct)%>%
    select(Class_id, rank)%>%
    distinct()%>%
    rename(class_overall_rank = rank)
  
  rank_data <- add_cat_fun(instructor_practices, chosen_construct)%>%
    #filter(category != "other")%>%
    rename(first_gen_rank = rank)%>%
    left_join(overall_rank, by = "Class_id")%>%
    select(Class_id, construct, category, first_gen_rank, class_overall_rank)
  
  
  rank_table <- rank_table %>%
    bind_rows(rank_data)
  
  
}


#add values
rank_table <- instructor_practices %>%
  filter(stat == "mean_FG" | stat == "class_mean")%>%
  filter(construct %in% construct_list)%>%
  select(Class_id, construct, stat, value)%>%
  distinct()%>%
  pivot_wider(names_from = stat, values_from = value)%>%
  left_join(rank_table, by = c("Class_id", "construct"))



rank_table <- rank_table %>%
  arrange(first_gen_rank)%>%
  arrange(desc(category))%>%
  arrange(construct) %>%
  arrange(Class_id)%>%
  select(Class_id, construct, category, first_gen_rank, mean_FG, class_overall_rank, class_mean)

rank_table%>%
  datatable()


rank_table %>% write_csv(here("data-out", "rank_table.csv"))


### Descriptive tables and visualization for top five and bottom five ####
# Table
construct_list <- c("TrustMI", "CompMI", "RelevMI", "MasteryMI")

rank_table <- tibble(
  Class_id = numeric(),
  construct = character(),
  first_gen_rank = numeric(),
  class_overall_rank = numeric(),
  category = character()
)

for (i in 1:length(construct_list)){
  
  chosen_construct <- construct_list[i]
  
  overall_rank <- instructor_practices %>%
    filter(stat == "class_mean")%>%
    filter(construct == chosen_construct)%>%
    select(Class_id, rank)%>%
    distinct()%>%
    rename(class_overall_rank = rank)
  
  rank_data <- add_cat_fun(instructor_practices, chosen_construct)%>%
    
    rename(first_gen_rank = rank)%>%
    left_join(overall_rank, by = "Class_id")%>%
    select(Class_id, construct, category, first_gen_rank, class_overall_rank)
  
  
  rank_table <- rank_table %>%
    bind_rows(rank_data)
  
  
}

#add values   
rank_table <- instructor_practices %>%
  filter(stat == "mean_FG" | stat == "class_mean")%>%
  filter(construct %in% construct_list)%>%
  select(Class_id, construct, stat, value)%>%
  distinct()%>%
  pivot_wider(names_from = stat, values_from = value)%>%
  left_join(rank_table, by = c("Class_id", "construct"))

rank_table <- rank_table %>%
  arrange(first_gen_rank)%>%
  arrange(desc(category))%>%
  arrange(construct) %>%
  arrange(Class_id)%>%
  select(Class_id, construct, category, first_gen_rank, mean_FG, class_overall_rank, class_mean)

rank_table%>%
  datatable()

rank_table %>% write_csv(here("data-out", "rank_table.csv"))

# Heat Map (Fig S11)
construct_list <- c("TrustMI", "CompMI", "MasteryMI", "RelevMI")
construct_names <- c("TrustMI" = "Trust", "CompMI" = "Competition", "MasteryMI" = "Mastery", "RelevMI" = "Relevance")

instructor_practices %>%
  filter(construct %in% construct_list)%>%
  mutate(rank = if_else(construct == "CompMI", 40 - rank, rank))%>% #flip competition order so 1 = least competitive class
  mutate(Class_id = reorder_within(Class_id, -rank, construct)) %>% #order rows by rank for each construct independently
  ggplot(aes(y = Class_id, x = stat, fill = rank))+
  geom_tile(alpha = 0.65)+
  
  facet_wrap(~construct, nrow = 1, scales = "free", labeller = labeller(construct = construct_names))+
  scale_y_reordered() +
  scale_fill_viridis_c(direction = -1)+
  geom_text(aes(label = rank), color = "black", size = 10)+
  theme(axis.text.x = element_text(angle = 90, size = 24),
        axis.text.y = element_text(size = 24),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = "blank",
        strip.text = element_text(size = 24))+
  labs(y = "Class ID", x = "Potential ranking metrics")
ggsave(here("plots","choose_2.png"),  width = 8, height = 6)


# Histogram Figure (Fig S12)
#class ids and category: top five, bottom five, other
categories <- observed %>%
  select(construct, Class_id, category)%>%
  distinct()

constructs <- c("TrustMI", "RelevMI", "CompMI", "MasteryMI")

hist_data <- instructor_practices %>%
  select(Class_id, construct, value, stat)%>%
  filter(construct %in% constructs)%>%
  filter(stat != "difference")%>%
  distinct() %>%
  left_join(categories, by = c("Class_id", "construct"))

hist_data%>%
  filter(construct == "CompMI")%>% # low competition is a good climate 
  ggplot(aes(x = value, fill = category))+
  geom_histogram()+
  facet_wrap(~stat)+
  theme_classic()+
  scale_fill_manual(
    values = c("#F8766D","#D3D3D3", "#00BFC4" ))+
  labs(title = "Perceived competition", x = "Mean competition")


hist_data%>%
  filter(construct == "MasteryMI")%>%
  ggplot(aes(x = value, fill = category))+
  geom_histogram()+
  facet_wrap(~stat)+
  theme_classic()+
  scale_fill_manual(
    values = c("#F8766D","#D3D3D3", "#00BFC4" ))+
  labs(title = "Mastery goal orientation", x = "Mean mastery")


hist_data%>%
  filter(construct == "RelevMI")%>%
  ggplot(aes(x = value, fill = category))+
  geom_histogram()+
  facet_wrap(~stat)+
  theme_classic()+
  scale_fill_manual(
    values = c("#F8766D","#D3D3D3", "#00BFC4" ))+
  labs(title = "Relevance to helping others", x = "Mean relevance")

hist_data%>%
  filter(construct == "TrustMI")%>%
  ggplot(aes(x = value, fill = category))+
  geom_histogram()+
  facet_wrap(~stat)+
  theme_classic()+
  scale_fill_manual(
    values = c("#F8766D","#D3D3D3", "#00BFC4" ))+
  labs(title = "Instructor trust", x = "Mean trust")

rm(hist_data)

                                ##  Part G-4: Randomization test  ----

### Generating randomization ####
# Function: output: boots data tibble, n rows = (set number of permutations)*number of instructor practices, column for instructor practice, column for values corresponding to mean of 5 randomly drawn classes 
bootstrap_samples_fun <- function(instructor_practices){
  set.seed(1234)
  
  # set number of permutations
  n <- 9998
  
  # initialize empty tibble
  boots <- tibble(
    sample = numeric(),
    practice = character(),
    value = numeric()
  )
  
  #create list of class_ids
  class_ids_list <- instructor_practices %>%
    select(Class_id)%>%
    distinct()%>%
    pull()
  
  for (i in 1:n){
    
    ##  pull 5 classes randomly from class ids list without replacement
    
    # randomly sample 5 without replacement
    sample_ids <- sample(class_ids_list, size = 5, replace = FALSE)
    
    
    #calculated mean instructor practice values for those 5
    sample <- instructor_practices %>% 
      select(Class_id, practice_vars)%>%
      distinct()%>%
      filter(Class_id %in% sample_ids)%>%
      mutate(sample = i)%>%
      pivot_longer(cols = all_of(practice_vars), values_to = "value", names_to = "practice")%>%
      select(-Class_id)
    
    
    # add values to tibble
    boots <- boots %>%
      bind_rows(sample)
    
  }
  
  # calculate mean by sample, add column and category
  boots <- boots %>%
    group_by(sample, practice)%>%
    summarize(mean = mean(value, na.rm = TRUE), .groups = "drop")
  
  return(boots)
  
}

# Run the function  
bootstrapped <- bootstrap_samples_fun(instructor_practices)


### Summarizing and displaying randomization results ####

# The process 
prop_more_extreme_fun <- function(x) {
  n <- length(x)
  median <- median(x)
  
  #Calculate prop
  #number of values at or below the value
  n_at_or_below <- rank(x, ties.method = "max") 
  
  #number of values at or above the value
  n_at_or_above <- n - rank(x, ties.method = "min") + 1
  
  #identify which side of the median we are on
  below_is_smaller <- n_at_or_below <= n_at_or_above  
  
  #calculate the proportion
  prop <- ifelse(below_is_smaller, n_at_or_below, n_at_or_above) / n
  
  # special case: value is the same as the median, deals with situation where there is a block of tied values that overlap the median and assigns them all 0.5 instead of the prop representing the edge of the block
  prop[x == median] <- 0.5
  prop
}

rank_more_extreme_fun <- function(x){
  n <- length(x)
  med <- median(x)
  
  rank_val <- ifelse(x <= med,
                     rank(x, ties.method = "max"),
                     rank(x, ties.method = "min"))
  
  rank_val[x == med] <- n / 2
  rank_val
}


# Define groups
grading <- c("adjusted_grading", "exam_drop", "exam_retake_policy", "percent_exam", "number_of_exams")
inclusive_climate <- c("CourseLogisticsPerHr", "AffirmingLanguagePerHr", "InclusiveClimatePerHr", "SharingExp")
ActiveLearning <- c("StuDiscussPerQ", "StuExplainPerQ", "Groupwork_CollabPerHr", "high_structure", "moderate_structure", "low_structure", "TotalQuestionPerHr" )
control_vars <- c("Enrollment", "class_median_exam", "biology", "chemistry", "physics")
practice_order <- c(grading, ActiveLearning, inclusive_climate, control_vars)


# calculate the min and max of the bootstrap for each practice and construct -- this is the whole table
min_max_boots <- bootstrapped %>%
  group_by(practice)%>%
  summarize(min = min(mean),
            max = max(mean))%>%
  distinct()%>%
  mutate(across(where(is.numeric), round, 2))%>%
  mutate(range_of_null_distribution = paste(min," - ", max, sep = ""))%>%
  select(practice, range_of_null_distribution)

rt_results <- bootstrapped %>% 
  expand_grid(bootstrapped, construct = constructs)%>%
  mutate(sample = as.character(sample))%>%
  bind_rows(observed_means %>% rename(sample = category)) %>% #combine boots and obs
  group_by(practice, construct)%>%
  mutate(rank = rank_more_extreme_fun(mean),
         prop_more_extreme = prop_more_extreme_fun(mean) )%>% 
  mutate(significance = ifelse(abs(prop_more_extreme) < 0.025, "more extreme than middle 95% of null distribution", 
                               ifelse(abs(prop_more_extreme) < 0.05, "more extreme than middle 90% of null distribution", "other")))%>%
  filter(sample == "top five" | sample == "bottom five")%>%
  left_join(practice_names, by = "practice")%>%
  left_join(min_max_boots, by = "practice")%>%
  mutate(group = ifelse(practice %in% grading, "grading", 
                        ifelse(practice %in% ActiveLearning, "ActiveLearning", 
                               ifelse(practice %in% inclusive_climate, "inclusive climate",
                                      ifelse(practice %in% control_vars, "course characteristics", NA)))))%>%
  mutate(practice = factor(practice, levels = practice_order ))%>%
  select(construct, group, practice, practice_names, sample, range_of_null_distribution, mean, sd, rank, prop_more_extreme, significance)%>%
  arrange(significance)%>%
  arrange(sample)%>%
  arrange(group)%>%
  arrange(sample)%>%
  arrange(construct)


# Displaying results -- all results
rt_results %>% 
  mutate(across(where(is.numeric), round, 2))%>%
  datatable()   #full results table

rt_comp_results <- rt_results%>% 
  filter(construct == "CompMI")%>%
  mutate(across(where(is.numeric), round, 2))   #Competition

rt_mastery_results <- rt_results%>% 
  filter(construct == "MasteryMI")%>%
  mutate(across(where(is.numeric), round, 2))   #Mastery

rt_relev_results <- rt_results%>% 
  filter(construct == "RelevMI")%>%
  mutate(across(where(is.numeric), round, 2))  #Relevance

rt_trust_results <- rt_results%>% 
  filter(construct == "TrustMI")%>%
  mutate(across(where(is.numeric), round, 2))  #Trust


# Displaying results -- sig results
rt_signif_results <- rt_results %>%
  filter(significance == "more extreme than middle 95% of null distribution" )%>%
  select(-significance)  #all results

rt_comp_signif_results <- rt_results %>%
  filter(construct == "CompMI")%>%
  filter(significance == "more extreme than middle 95% of null distribution" )%>%
  select(-significance)  #competition

rt_mastery_signif_results <- rt_results %>%
  filter(construct == "MasteryMI")%>%
  filter(significance == "more extreme than middle 95% of null distribution" )%>%
  select(-significance)  #Mastery

rt_relev_signif_results <- rt_results %>%
  filter(construct == "RelevMI")%>%
  filter(significance == "more extreme than middle 95% of null distribution" )%>%
  select(-significance)  #Relevance

rt_trust_signif_results <- rt_results %>%
  filter(construct == "TrustMI")%>%
  filter(significance == "more extreme than middle 95% of null distribution" )%>%
  select(-significance)   #Trust


### Effect sizes ####  

#Function
plot_effect_size_fun <- function(rt_results, chosen_construct, name){
  
  #filter results by construct
  construct_results <- rt_results %>%
    filter(construct == chosen_construct)%>%
    filter(practice != "biology")%>%
    filter(practice != "chemistry")%>%
    mutate(dummy_var = "0")
  
  order <- c("Class median exam score", "Enrollment", "Reminders to work together", 
             "Low structure", "Moderate structure", "High structure", 
             "% Questions students explain", "% Questions students discuss", 
             "Questions posed to students", "Course logistics reminders", 
             "Sharing experiences", "Inclusive climate messaging", 
             "Affirming language", "Use adjusted grading", "Allow exam retake(s)", 
             "Allow exam drop(s)", "Percent of grade exams", "Number of exams")
  
  ordered_results <- construct_results %>%
    mutate(practice_names = factor(practice_names, levels = order))
  
  #plot
  ordered_results %>%
    ggplot(aes(y = practice_names, x = rank - 5000, color = group, fill = group, alpha = significance, pattern = significance, pattern_colour = dummy_var ))+
    
    #lines at 5 and 95 percentiles
    geom_vline(xintercept = 0.45, color = "grey", alpha = 0.6, linetype = "dashed", size = 1)+
    geom_vline(xintercept = -0.45, color = "grey", alpha = 0.6, linetype = "dashed", size = 1)+
    
    #line at median
    geom_vline(xintercept = 0, color = "black", alpha = 0.6, size = 1)+
    geom_col_pattern()+
    facet_grid(group~sample, scales = "free_y", space = "free", switch = "y")+
    theme_classic()+
    scale_pattern_manual(values = c("stripe", "none", "none")) +
    scale_pattern_fill_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
    scale_pattern_color_manual(values = c("white"))+
    scale_fill_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
    scale_color_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
    scale_alpha_manual(values = c("more extreme than middle 95% of null distribution" = 1.0, "more extreme than middle 90% of null distribution" =  1.0, "other" = 0))+
    scale_x_continuous(labels = function(x) (x + 5000)/100) +
    labs(
      x = "Percentile relative to null distribution", 
      y = "",
      title = name,
    )+
    guides(color = "none", fill = "none", alpha = "none", pattern = "none", pattern_colour = "none")+
    theme(legend.position = "bottom", legend.title = element_blank(),
          strip.text.y = element_blank())
  
}

# Mastery
plot_effect_size_fun(rt_results, "MasteryMI", "Mastery goal orientation")

# Relevance
plot_effect_size_fun(rt_results, "RelevMI", "Relevance to helping others")

# Trust
plot_effect_size_fun(rt_results, "TrustMI", "Instructor trust")

# Competition
plot_effect_size_fun(rt_results, "CompMI", "Perceived competition")

### Reporting full results as Tables and Figures See Tables S41 to S44; Fig S13 to S17####

# Top Five Table
grading_order_top5 <- rt_comp_results %>%
  filter(sample == "top five")%>%
  filter(group == "grading")%>%
  arrange(abs(rank))%>%
  pull(practice_names)

inclusive_order_top5 <- rt_mastery_results%>%
  filter(sample == "top five")%>%
  filter(group == "inclusive climate")%>%
  arrange(abs(rank))%>%
  pull(practice_names)

ActiveLearning_order_top5 <- rt_mastery_results%>%
  filter(sample == "top five")%>%
  filter(group == "ActiveLearning")%>%
  arrange(abs(rank))%>%
  pull(practice_names)

practice_order <- c("Enrollment", "Class median exam score", "Biology", "Chemistry", "Physics", grading_order_top5, ActiveLearning_order_top5, inclusive_order_top5)

rt_results %>%
  
  #select top five
  filter(sample == "top five")%>%
  
  #order practices by groups
  mutate(practice_names = factor(practice_names, levels = practice_order))%>%
  
  #plot
  ggplot(aes(y = practice_names, x = rank, alpha = significance, color = group, fill = group))+
  
  #line at median
  geom_vline(xintercept = 0, color = "black", alpha = 0.6, size = 1)+
  geom_col()+
  facet_grid(group~construct, scales = "free_y", space = "free", switch = "y")+
  theme_classic()+
  scale_fill_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
  scale_color_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
  scale_alpha_manual(values = c("more extreme than middle 95% of null distribution" = 1.0, "more extreme than middle 90% of null distribution" =  0.3, "other" = 0))+
  scale_x_continuous(labels = function(x) (x + 0.5)*100) +
  labs(
    x = "Percentile relative to null distribution", 
    y = ""
  )+
  guides(color = "none", fill = "none", alpha = guide_legend(nrow = 2))+
  theme(legend.position = "bottom", legend.title = element_blank(),
        strip.text.y = element_blank())


# Bottom Five Table
grading_order_bottom5 <- rt_comp_results%>%
  filter(sample == "bottom five")%>%
  filter(group == "grading")%>%
  arrange(abs(percent_rank - 0.5))%>%
  pull(practice_names)

inclusive_order_bottom5 <- rt_trust_results %>%
  filter(sample == "bottom five")%>%
  filter(group == "inclusive climate")%>%
  arrange(abs(percent_rank - 0.5))%>%
  pull(practice_names)

ActiveLearning_order_bottom5 <-  rt_trust_results %>%
  filter(sample == "bottom five")%>%
  filter(group == "ActiveLearning")%>%
  arrange(abs(percent_rank - 0.5))%>%
  pull(practice_names)

practice_order <- c("Enrollment", "Class median exam score", "Biology", "Chemistry", "Physics", grading_order_bottom5, ActiveLearning_order_bottom5, inclusive_order_bottom5)


rt_results %>%
  
  #select top five
  filter(sample == "bottom five")%>%
  
  #order practices by groups
  mutate(practice_names = factor(practice_names, levels = practice_order))%>%
  
  #plot
  ggplot(aes(y = practice_names, x = percent_rank - 0.5, alpha = significance, color = group, fill = group))+
  
  #line at median
  geom_vline(xintercept = 0, color = "black", alpha = 0.6, size = 1)+
  geom_col()+
  facet_grid(group~construct, scales = "free_y", space = "free", switch = "y")+
  theme_classic()+
  scale_fill_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
  scale_color_manual(values = c("#999999", "#90cce3", "#8f9cd5", "#875c7a"))+
  scale_alpha_manual(values = c("more extreme than middle 95% of null distribution" = 1.0, "more extreme than middle 90% of null distribution" =  0.3, "other" = 0))+
  scale_x_continuous(labels = function(x) (x + 0.5)*100) +
  labs(
    x = "Percentile relative to randomized distribution", 
    y = ""
  )+
  guides(color = "none", fill = "none", alpha = guide_legend(nrow = 2))+
  theme(legend.position = "bottom", legend.title = element_blank(),
        strip.text.y = element_blank())



                
