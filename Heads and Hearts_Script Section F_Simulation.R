####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,            ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section F: Simulation Study # # # # # # # # # # # #

                ##  Part F-1: Selecting constructs with highest standardized gaps  ----

# a function that finds the biggest gap 
identify_biggest_gap <- function(data, class_name) {
  
  class_data <- data %>% 
    filter(Class == class_name,
           FirstGen %in% c("First Generation", "Continuing Generation"))
  
  if (nrow(class_data) == 0) return(NULL)
  
  class_data <- class_data %>%  #we use the weighted average after measurement invariance
    mutate(
      CompMI_Rev = 7 - CompMI   #Reverse competition: in general less competition is good for motivation, whereas more trust, mastery, and relevance is good for motivation
    )
  constructs <- c(Trust = "TrustMI", Mastery = "MasteryMI", 
                  Relevance = "RelevMI", Competition = "CompMI_Rev")   #Use reversed Competition for gap calculation
  
  standardized_gaps <- sapply(constructs, function(mi) {
    fgn <- mean(class_data[[mi]][class_data$FirstGen == "First Generation"], na.rm = TRUE)
    cgn <- mean(class_data[[mi]][class_data$FirstGen == "Continuing Generation"], na.rm = TRUE)
    sd_all <- sd(class_data[[mi]], na.rm = TRUE)
    (fgn - cgn) / sd_all
  })
  
  biggest_gap <- names(standardized_gaps)[which.min(standardized_gaps)]
  gap_value <- min(standardized_gaps)
  
  list(
    Biggest_Gap = biggest_gap,
    Gap_Std = gap_value
  )
}

# Run on all classes
all_classes <- unique(MasterMerge$Class)


results <- data.frame()

for (class_name in all_classes) {
  info <- identify_biggest_gap(MasterMerge, class_name)
  if (is.null(info)) next
  
  results <- rbind(results, data.frame(
    Class = class_name,
    Biggest_Gap = info$Biggest_Gap,
    Gap_Std = round(info$Gap_Std, 3)
  ))
}

# See SI Table S36 and S37


                            ##  Part F-2: Simulation  ----

# In this study, we run several hundreds of simulations. The code below shows how we generate multiple simulations at once using this looping function
# In the real analysis, we change the pct and construct setting to initiate different simulations

# Setting constructs
trust <- c("Trust_1", "Trust_3", "Trust_4", "Trust_5", "Trust_8", "Trust_11", "Trust_12")
mastery <- c( "Mastery_2",  "Mastery_4",  "Mastery_6")
relevance <- c( "RelevanceHelp_2", "RelevanceHelp_3", 
                "RelevanceHelp_4", "RelevanceHelp_5", "RelevanceHelp_6")
competition <- c( "Competition_2", "Competition_6", "Competition_7", "Competition_8")
active <-c("Active")

### Generating nested Functions ####

# first function: getting the whole data set
RunPredict_FGN <- function(data, class, RDS_FGN, RDS_CGN, pct, constructs) { 
  data <- data[which(data$Class == class),]
  data_FGN <- data[which(data$FirstGen == "First Generation"),]
  data_CGN <- data[which(data$FirstGen == "Continuing Generation"),]
  
  # Generate percentage change as fixed percentage
  for (construct in constructs) {
    new_values <- data_FGN[[construct]] * (1 + pct)
    if (construct == "Active") {
      data_FGN[[construct]] <- pmin(new_values, 1)
    } else {
    data_FGN[[construct]] <- pmin(new_values, 6)
    }
  }
  
  # Remove rows with NA values
  data_FGN <- data_FGN[complete.cases(data_FGN[, constructs]), ]
  data_CGN <- data_CGN[complete.cases(data_CGN[, constructs]), ]
  
  # Check if we have data left     1.1% of the observations are missing
  if (nrow(data_FGN) == 0 || nrow(data_CGN) == 0) {
    return(NULL)
  }
  
  # Run predictions
  pred_FGN <- blavPredict(RDS_FGN, newdata = data_FGN, type = "yhat")
  pred_FGN <- tail(pred_FGN, 1000)
  construct_names <- as.character(colnames(pred_FGN[[1]]))
  
  fgn_means <- sapply(1:length(construct_names), function(i) {
    rowMeans(sapply(pred_FGN, function(mat) mat[,i]))
  })
  
  fgn_df <- as.data.frame(fgn_means)  
  colnames(fgn_df) <- construct_names
  fgn_df$FirstGen <- "First Generation" 
  
  pred_CGN <- blavPredict(RDS_CGN, newdata = data_CGN, type = "yhat")
  pred_CGN <- tail(pred_CGN, 1000)
  cgn_means <- sapply(1:length(construct_names), function(i) {
    rowMeans(sapply(pred_CGN, function(mat) mat[,i]))
  })
  cgn_df <- as.data.frame(cgn_means) 
  colnames(cgn_df) <- construct_names
  cgn_df$FirstGen <- "Continuing Generation" 
  
  prediction_means <- rbind(fgn_df, cgn_df)
  
  # Calculate MI composites
  prediction_means <- prediction_means %>%
    mutate(
      CompMI = (Competition_2 + Competition_6*1.37 + Competition_7*1.37 + Competition_8*1.20) / 4.94,
      RelevMI = (RelevanceHelp_2 + RelevanceHelp_3*.993 + RelevanceHelp_4*.999 +
                   RelevanceHelp_5*1.007 + RelevanceHelp_6*.986) / 4.985,
      TrustMI = (Trust_1 + Trust_3*1.013 + Trust_4*1.010 + Trust_5*1.256 +
                   Trust_8*1.275 + Trust_11*1.192 + Trust_12*1.144) / 7.89,
      MasteryMI = (Mastery_2 + Mastery_4*1.190 + Mastery_6*1.122) / 3.312,
      BelongMI = (Belongingness_2 + Belongingness_3*1.120 + Belongingness_4*1.109) / 3.229,
      SelfEfficacyMI = (SelfEfficacy_1 + SelfEfficacy_2*1.023 + SelfEfficacy_3*1.067 +
                          SelfEfficacy_4*0.924) / 4.014,
      ControlMI = (Control_3 + Control_5*1.028 + Control_6*0.977 + Control_8*0.928) / 3.933,
      ValueMI = (Value_1 + Value_2*1.095 + Value_6*0.985) / 3.08
    ) %>%
    select(CompMI, RelevMI, TrustMI, MasteryMI, BelongMI, SelfEfficacyMI, ControlMI, ValueMI,
           z_aveExam, Active, Class, FirstGen)

  return(prediction_means)
}

summary_stats <- function(data) {
  vars <- c("CompMI", "RelevMI", "TrustMI", "MasteryMI",
            "BelongMI", "SelfEfficacyMI", "ControlMI", "ValueMI", "z_aveExam")
  
  summary_table <- data %>%
    pivot_longer(cols = all_of(vars), names_to = "Variable", values_to = "Value") %>%
    group_by(Variable, FirstGen) %>%
    summarise(mean = mean(Value), lower95 = quantile(Value, 0.025),
              upper95 = quantile(Value, 0.975), .groups = "drop") %>%
    pivot_wider(names_from = FirstGen, values_from = c(mean, lower95, upper95),
                names_glue = "{FirstGen}_{.value}") %>%
    mutate(Ineq = `First Generation_mean` - `Continuing Generation_mean`)
  
  return(summary_table)
}


### run interventions function ####   

run_interventions <- function(data, RDS_FGN, RDS_CGN, class_list, construct_list, pct_list) {
  
  #create output folders
  dir.create("outputs") 
  dir.create("summaries") 
  
  #loop by class, construct, percentage
  for (class_name in class_list) { 
    for (construct_name in names(construct_list)) { 
      constructs <- construct_list[[construct_name]] #accesses the actual vectors with all the construct loadings
      
      for (pct in pct_list) { #loop by percent
        prediction_means <- RunPredict_FGN(data, class_name, RDS_FGN, RDS_CGN, pct, constructs) 
        
        if (is.null(prediction_means)) next #stop the loop if prediction contains null results to save time.
        
        summary_result <- summary_stats(prediction_means) 
        
        # create file names, put output in correct folder
        class_clean <- gsub(" ", "_", class_name) 
        pct_label <- paste0(pct*100) #percent 
        filename <- paste(construct_name, pct_label, class_clean, sep = "_") 
        write.csv(prediction_means, file.path("outputs", paste0(filename, ".csv")), row.names = FALSE) 
        write.csv(summary_result, file.path("summaries", paste0(filename, "_summary.csv")), row.names = FALSE) 
      }
    }
  }
}


# Run the function - example scenario
scenario1_classes <- c(
  "AL",
  "AX",
  "T",
  "AD",
  "AB"
)   #setting several instructors into simulation

run_interventions(
  data = MasterMerge,
  RDS_FGN = All_FGN,
  RDS_CGN = All_CGN,
  class_list = scenario1_classes,
  construct_list = list(Trust = trust),  #for example, we want to just simulate shifts in trust
  # adding more list here if more than one heads and/or hearts is being shifted
  pct_list = c(0.1,0.2,0.3)   #for example, we want shifts of 10%, 20%, and 30%
)



                            ##  Part F-3: Visualization  ---

# plotting the selected construct into 45-degree figure 
combined_LOO <- read.csv("C:\\~path~\\combined_LOO.csv")  # the classroom-level prediction output data and simulation output data with the classes that are within our main sample
# Fig 4a
fig4a <- ggplot(combined_LOO, aes(x = Actual, y = Predicted, shape = Selected)) +
  scale_y_continuous(limits = c(-0.2, 1.5), labels = function(x) sprintf("%.2f", x)) +
  xlim(-0.5, 1.5) +
  geom_point(
    aes(fill = Construct_biggest_gap, #this is newly added selected construct with the biggest gap
        size = Enrollment,
        shape = Selected),
    color = "black",
    alpha = 0.8,
    stroke = 1.5
  ) +
  scale_size(range = c(2, 8)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black", linewidth = 1.2) + 
  geom_abline(intercept = 0, slope = 0, linetype = "solid", color = "grey", linewidth = 1) + 
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", linewidth = 1) + 
  scale_fill_brewer(palette = "Set1") +  
  scale_shape_manual(
    values = c("Selected" = 22, "Not Selected" = 21),
    labels = c("Not Selected", "Selected")
  ) +
  labs(
    y = "Predicted Inequity",
    x = "Actual Inequity",
    fill = "Selected Construct",
    size = "Enrollment",
    shape = "Selected for Simulation"
  ) +
  theme_minimal() +
  expand_limits(x = 0.05, y = 0.05) +            
  theme_classic() +
  guides(
    color = "none",
    fill  = guide_legend(override.aes = list(shape = 21, size = 3, alpha = 1)),
    shape = guide_legend(override.aes = list(fill = "grey50", size = 3))
  ) +
  theme(
    legend.position = "right",
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.title   = element_text(size = 18, face = "bold"),
    axis.text    = element_text(size = 16, face = "bold"),
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
  )
fig4a <- fig4a +
  theme(plot.margin = margin(t = 12, r = 0, b = 5.5, l = 5.5))  #change positions


# Fig 4b  --  this figure scanned simulated results from 5% to 30% in increments of 5%
simulation <- read.csv("C:\\~path~\\SimuResults.csv")   #reading saved simulation results
simulation$Construct <- factor(simulation$Construct, levels = c(
  "Competition",
  "Mastery",
  "Relevance",
  "Trust",
  "Active Learning"
))
fig4b <- ggplot(simulation, aes(x = Percentage, y = Ineq_mean, color = Construct, group = Construct)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  labs(x = "Intervention (%)", y = "Inequity in Exam Score", color = "Simulation Construct") +
  theme_classic(base_size = 16) +
  scale_color_brewer(palette = "Set1") +
  theme(
    axis.title   = element_text(size = 18, face = "bold"),
    axis.text    = element_text(size = 16, face = "bold"),
    axis.ticks.y = element_line(),
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
    panel.grid   = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
  )
fig4b <- fig4b +
  theme(plot.margin = margin(t = 5.5, r = 6.5, b = 5.5, l = 5.5))


# Figure 4c --  this figure compares different hypothetical intervention strategies within each selected classroom
avg_row <- simulation %>%
  summarise(
    Ineq_ori = mean(Ineq_ori, na.rm = TRUE),   #original inequity
    Ineq_climate_20 = mean(Ineq_climate_20, na.rm = TRUE),   #shift selected heart construct by 20%
    Ineq_head_33 = mean(Ineq_head_33, na.rm = TRUE),   #shift AL intensity by 1/3
    Hearts_all = mean(Hearts_all, na.rm = TRUE),   #shift all hearts by 20%
    Ineq_both_all = mean(Ineq_both_all, na.rm = TRUE)   #shift both heads and hearts 
  ) %>%
  mutate(
    Class = "Average",
    Biggest_Gap = "Average",
    ID = "Average"
  )

df2 <- bind_rows(simulation, avg_row)
df2 <- df2 %>%
  filter(Class != "Average") %>%
  arrange(Ineq_ori) %>%
  mutate(Class = as.character(Class))
df2 <- bind_rows(avg_row, df2)
df2$Class <- factor(df2$Class, levels = df2$Class)

df_long <- df2 %>%
  pivot_longer(
    cols = c(Ineq_ori, Ineq_climate_20, Ineq_head_33, Hearts_all, Ineq_both_all),
    names_to = "Condition",
    values_to = "Value",
  )
df_long$Condition <- factor(
  df_long$Condition,
  levels = c("Ineq_ori", "Ineq_climate_20", "Ineq_head_33", "Hearts_all"  ,"Ineq_both_all"),
  labels = c("Raw Inequity", "Selected Hearts", "Heads 33%", "All Hearts", "Heads and All Hearts")
)
class_labels <- df2$ID[match(levels(df_long$Class), df2$Class)]

df_long$Biggest_Gap <- factor(df_long$Biggest_Gap, levels = c(    #getting palettes
  "Competition",
  "Mastery",
  "Relevance",
  "Trust",
  "Average"
))
full_palette <- RColorBrewer::brewer.pal(7, "Set1")
skipped_palette <- full_palette[-5]
myPalette <- skipped_palette[-5]

fig4c <- ggplot(df_long, aes(x = Value, y = Class, group = Class)) +
  geom_line(aes(color = Biggest_Gap), linewidth = 1) +
  
  geom_point(
    aes(shape = Condition, fill = Biggest_Gap, color = Biggest_Gap),
    size = 3,
    stroke = 0.6
  ) +
  
  geom_vline(xintercept = 0, linetype = "dashed") +
  
  scale_color_manual(values = myPalette) +
  scale_fill_manual(values = myPalette, guide = "none") +
  
  scale_shape_manual(values = c(21,24,22,25,23), name = "Scenario") +
  
  scale_x_reverse() +
  
  scale_y_discrete(labels = class_labels) +
  geom_hline(yintercept = 1.5, linewidth = 0.8)+
  
  labs(x = "Inequity", y = "Class") +
  
  theme_classic(base_size = 13) +
  theme(
    axis.title   = element_text(size = 18, face = "bold"),
    axis.text    = element_text(size = 16, face = "bold"),
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
    panel.grid = element_blank(),   
    axis.ticks.y = element_line(),  
    panel.border = element_rect(    
      colour = "black",
      fill = NA,
      linewidth = 0.8
    )
  ) +
  labs(color = "Selected Construct")

# Getting combined Fig 4
grid.arrange(fig4a, fig4b, fig4c, layout_matrix = rbind(c(1, 3), c(2, 3)))


