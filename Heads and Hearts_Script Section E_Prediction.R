####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,            ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section E: Prediction # # # # # # # # # # # #

###
# This script contains:
# 1. LOO approach
# 2. Out-sample approach
# 3. Prediction evaluation




                    ##  Part E-1: Leave-one-out approach  ----

# The LOO process removes one class from the full sample and generates the prediction after that.
# Because one class got removed from the original BSEM, we need to re-run the BSEM model every time we remove one class (50 times in total)
# Below we show how we run LOO prediction by just providing an example code from one instructor
# We didn't run the LOO in a loop because we need to free the space and check device every 2-3 times, so we manually run the LOO and save results after each time

MasterMerge <- read.csv("C:\\~path~\\MASTER_MERGE.csv")    # the student-level Master data with survey, gradebook, and video data

# Getting the function to generate the predicted inequity from the posterior distribution and also run the observed inequity
RunPredict <- function(data, RDS_FGN, RDS_CGN) {   #the function require the BSEM model for both FGN and CGN
  data_FGN <- data[which(data$FirstGen == "First Generation"),]
  data_CGN <- data[which(data$FirstGen == "Continuing Generation"),]
  
  #run the prediction for FGN and save the mean
  pred_FGN <- blavPredict(RDS_FGN, newdata = data_FGN, type = "yhat")   #generate the posterior distribution for all parameters 
  pred_FGN <- tail(pred_FGN, 1000)   #keep only the final 1000 posterior draws; note: we also tried predictions using all draws and the results are identical. We keep the code for keeping final 1000 draws 
  z_exam_FGN <- sapply(pred_FGN, function(mat) mat[,34])   #the 34th parameter is the students' outcome, so we extract that
  predictedMean_FGN <- rowMeans(z_exam_FGN)
  ci_FGN <- t(apply(z_exam_FGN, 1, quantile, probs = c(0.025, 0.975)))  #generating the mean and 95% credible interval
  prediction_FGN <- data.frame(
    predicted_mean = predictedMean_FGN,
    lower95 = ci_FGN[, 1],
    upper95 = ci_FGN[, 2]
  )
  prediction_FGN$ID <- 1:nrow(prediction_FGN)
  data_FGN$ID <- 1:nrow(data_FGN)
  PostData_FGN <- merge(data_FGN, prediction_FGN, by = "ID")
  
  #run the prediction for CGN and save the mean
  pred_CGN <- blavPredict(RDS_CGN, newdata = data_CGN, type = "yhat")
  pred_CGN <- tail(pred_CGN, 1000)   #keep only the final 1000 posterior draws
  z_exam_CGN <- sapply(pred_CGN, function(mat) mat[,34])
  predictedMean_CGN <- rowMeans(z_exam_CGN)
  ci_CGN <- t(apply(z_exam_CGN, 1, quantile, probs = c(0.025, 0.975)))
  prediction_CGN <- data.frame(
    predicted_mean = predictedMean_CGN,
    lower95 = ci_CGN[, 1],
    upper95 = ci_CGN[, 2]
  )
  prediction_CGN$ID <- 1:nrow(prediction_CGN)
  data_CGN$ID <- 1:nrow(data_CGN)
  PostData_CGN <- merge(data_CGN, prediction_CGN, by = "ID")
  
  #Getting the observed mean and CIs
  PostData <- rbind(PostData_FGN, PostData_CGN)
  actual_summary <- PostData %>%
    group_by(FirstGen) %>%
    summarise(
      Mean = mean(`z_aveExam`, na.rm = TRUE),
      Lower = Mean - 1.96 * sd(`z_aveExam`, na.rm = TRUE) / sqrt(n()),
      Upper = Mean + 1.96 * sd(`z_aveExam`, na.rm = TRUE) / sqrt(n())
    )
  
  predicted_summary <- PostData %>%
    group_by(FirstGen) %>%
    summarise(
      Mean = mean(predicted_mean, na.rm = TRUE),
      Lower = mean(lower95, na.rm = TRUE),
      Upper = mean(upper95, na.rm = TRUE)
    )
  actual_summary$Type <- "Actual"
  predicted_summary$Type <- "Predicted"
  combined <- rbind(actual_summary, predicted_summary)  #combining predicted and observed mean and CIs
  
  return(combined)
}

#BSEM without "Instructor1" 
MasterMerge_FGN_noInstructor1 <- MasterMerge_FGN[which(MasterMerge_FGN$Class != "Instructor1"),]  #FGN data without instructor 1
MasterMerge_CGN_noInstructor1 <- MasterMerge_CGN[which(MasterMerge_CGN$Class != "Instructor1"),]  #CGN data without instructor 1
predict_Instructor1 <- MasterMerge[which(MasterMerge$Class == "Instructor1"),]  #getting data for instructor 1
Instructor1_FGN <- bsem(bsem_full, data = MasterMerge_FGN_noInstructor1, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
Instructor1_CGN <- bsem(bsem_full, data = MasterMerge_CGN_noInstructor1, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
saveRDS(Instructor1_FGN, file = "Instructor1_FGN.RDS")
saveRDS(Instructor1_CGN, file = "Instructor1_CGN.RDS")
combined_Instructor1 <- RunPredict(predict_Instructor1, Instructor1_FGN, Instructor1_CGN)  #this function is the same function used in the out-of-sample

# The code above runs 50 times with the instructor name replaced by a new one.
# We generate a summary dataset with all LOO results, named "combined_LOO" here. The data contains predicted and observed mean and inequity and associated SE.
# We also combine the combined_LOO and combined_out as "combined_all" for further summaries


# generating OVL for LOO results
ovl_gen <- function(mu1, mu2, sigma1, sigma2) {   #create a function to calculate OVL using numerical integration 
  integrand <- function(x) pmin(dnorm(x, mu1, sigma1), 
                                dnorm(x, mu2, sigma2))
  lower_bound <- min(mu1, mu2) - 4 * max(sigma1, sigma2)
  upper_bound <- max(mu1, mu2) + 4 * max(sigma1, sigma2)
  
  result <- integrate(integrand, lower_bound, upper_bound)
  return(result$value)
}

df_LOO <- combined_LOO %>%
  mutate(
    # Recover SE (spread of the sampling distribution) from CIs
    se_actual    = (upper_actual - lower_actual) / (2 * 1.96),
    se_predicted = (upper_pred   - lower_pred)   / (2 * 1.96)
  )
df_LOO <- df_LOO %>%   #loop through instructors to generate OVLs
  rowwise() %>%
  mutate(
    OVL = ovl_gen(Actual, Predicted, se_actual, se_predicted)  #the same OVL function for out sample
  ) %>%
  ungroup()

cat("Mean OVL:", round(mean(df_LOO$OVL), 3), "\n")
cat("Range OVL: [", round(min(df_LOO$OVL), 3), ",", round(max(df_LOO$OVL), 3), "]\n")  #report the mean and range of the OVL




                              ## Part E-2: Out-of-Sample Prediction ----

# We use FGN/CGN inequity as an example to show how well we can predict using BSEM
# Out-of-sample are classes that are not included in the BSEM
# Therefore, we could use the full BSEM RDS as the posterior distribution to run the prediction 
# See SI Table S23 for out sample details 

### Running the prediction ####

# loop through all instructors
MasterMerge_out <- read.csv("C:\\~path~\\MASTER_MERGE_out.csv")
instructors <- unique(MasterMerge_out$Instructor)  #MasterMerge_out is the main dataset for out-of-sample prediction
results <- list()
for (inst in instructors) {
  SurveyData_sub <- MasterMerge_out[which(MasterMerge_out$Instructor == inst), ]
  results[[inst]] <- RunPredict(SurveyData_sub, All_FGN, All_CGN)  #this function is the same function used in the LOO
}
combined_out <- dplyr::bind_rows(results, .id = "Instructor")   #combine results for all instructors; generating inequity, SE and Pooled-SE based on this data; See supplemental D

#Visualization
combined_LOO <- read.csv("C:\\~path~\\combined_LOO.csv")  # the classroom-level prediction output data and simulation output data with the classes that are within our main sample
combined_out <- read.csv("C:\\~path~\\combined_out.csv")  # the classroom-level prediction output data with our out-of-sample classes
combined_all <- read.csv("C:\\~path~\\combined_all.csv")  # the classroom-level prediction output data with both LOO and out-of-sample classes

# Reporting 45-degree figure (predicted inequity vs actual inequity), see Fig. 3 for detail.  
# The out-sample and LOO results are combined within one figure
ggplot(combined_all, aes(x = Actual, y = Predicted, shape = Sample)) +   #sample type (LOO vs. out-sample) is labeled as Sample
  ylim(-0.2,1.5) +
  xlim(-0.5,1.5) +
  geom_point(
    aes(fill = Discipline,
        size = Enrollment,
        shape = Sample),
    color = "black",
    alpha = 0.8,
    stroke = 1.5
  ) +
  scale_size(range = c(2, 8)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black", size = 1.2) +  #45 degree dashed line the indicate a perfect prediction
  geom_abline(intercept = 0, slope = 0, linetype = "solid", color = "grey", size = 1) +   #line indicates no observed inequity
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1) +    #line indicates no predicted inequity
  scale_color_brewer(palette="Set1")  +  
  scale_shape_manual(
    values = c("In" = 21, "Out" = 24),
    labels = c("In-Sample", "Out-Sample")
  ) +
  labs(
    y = "Predicted Inequity",
    x = "Actual Inequity",
    color = "Discipline",
    size = "Enrollment",
    shape = "Sample Source"
  ) +

  expand_limits(x = 0.05, y = 0.05) +            
  theme_classic() +
  guides(
    color = "none",
    fill  = guide_legend(override.aes = list(shape = 21, size = 5, alpha = 1)),
    shape = guide_legend(override.aes = list(fill = "grey50", size = 5))
  ) +
  theme(
    legend.position = "right",
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.title   = element_text(size = 18, face = "bold"),
    axis.text    = element_text(size = 16, face = "bold"),
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
  )

### Displaying prediction results
# Fig. S8 - dot point with error bars: out sample
df_long <- combined_out %>%   #reshape to long format
  pivot_longer(
    cols = c(Actual, Predicted),
    names_to = "Type",
    values_to = "Gap"
  ) %>%
  mutate(
    Lower = ifelse(Type == "Actual", lower_actual, lower_pred),
    Upper = ifelse(Type == "Actual", upper_actual, upper_pred),
    Instructor = fct_reorder(Instructor, ifelse(Type == "Actual", Gap, NA), 
                             .fun = function(x) x[!is.na(x)], .na_rm = TRUE)
  )

ggplot(df_long, aes(x = Gap, y = Instructor, color = Type, shape = Type)) +
  geom_errorbar(
    aes(xmin = Lower, xmax = Upper),
    width = 0.3, color = "black",
    position = position_dodgev(height = 0.6)
  ) +
  geom_point(
    size = 4,
    position = position_dodgev(height = 0.6)
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.5) +  #reference line at 0
  
  scale_color_manual(
    values = c("Actual" = "gold", "Predicted" = "purple"),
    labels = c("Actual", "Predicted")
  ) +
  scale_shape_manual(
    values = c("Actual" = 16, "Predicted" = 17),
    labels = c("Actual", "Predicted")
  ) +
  
  labs(
    x = "Inequity (SD)",
    y = "Instructor",
    color = NULL,
    shape = NULL,
  ) +
  
  theme_classic(base_size = 13) +
  theme(
    axis.title   = element_text(size = 18, face = "bold"),
    axis.text    = element_text(size = 12),
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 14),
    panel.grid = element_blank(),   
    axis.ticks.y = element_line(),  
    panel.border = element_rect(    
      colour = "black",
      fill = NA,
      linewidth = 0.8
    )
  )


# calculating OVL (Overlap coefficients) See the main text Result Part 2
df <- combined_out %>%
  mutate(
    se_actual    = (upper_actual - lower_actual) / (2 * 1.96),
    se_predicted = (upper_pred   - lower_pred)   / (2 * 1.96)
  )



df <- df %>%   #loop through instructors to generate OVLs
  rowwise() %>%
  mutate(
    OVL = ovl_gen(Actual, Predicted, se_actual, se_predicted)
  ) %>%
  ungroup()

cat("Mean OVL:", round(mean(df$OVL), 3), "\n")
cat("Range OVL: [", round(min(df$OVL), 3), ",", round(max(df$OVL), 3), "]\n")  #report the mean and range of the OVL



                                ##  Part E-3: After-prediction evaluation  ----

# We evaluate the prediction results by checking the prediction sensitivity based on discipline, enrollment, median exam scores, and percent FGN students
# We use LOO results to run the evaluation

# disciplines with weighted effect coding (wec) -- bio as omitted group first   
combined_LOO$Discipline.wec <- factor(combined_LOO$Discipline)
contrasts(combined_LOO$Discipline.wec) <- contr.wec(combined_LOO$Discipline.wec, "Biology")
contrasts(combined_LOO$Discipline.wec)
disci.wec <- lm(AbsDiff ~ Discipline.wec, data = combined_LOO)
summary(disci.wec)$coefficients
# chem as the second omitted group to generate the coefficient for bio
combined_LOO$Discipline.wec.c <- factor(combined_LOO$Discipline)
contrasts(combined_LOO$Discipline.wec.c) <- contr.wec(combined_LOO$Discipline.wec.c, "Chemistry")
contrasts(combined_LOO$Discipline.wec.c)
disci.wec.c <- lm(AbsDiff ~ Discipline.wec.c, data = combined_LOO)
summary(disci.wec.c)$coefficients

# intensity with wec -- Low as omitted group first. 
combined_LOO$Intensity.wec <- factor(combined_LOO$Intensity)
contrasts(combined_LOO$Intensity.wec) <- contr.wec(combined_LOO$Intensity.wec, "Low")
contrasts(combined_LOO$Intensity.wec)
inten.wec <- lm(AbsDiff ~ Intensity.wec, data = combined_LOO)
summary(inten.wec)$coefficients
# high as the second omitted group to generate the coefficient for low
combined_LOO$Intensity.wec.h <- factor(combined_LOO$Intensity)
contrasts(combined_LOO$Intensity.wec.h) <- contr.wec(combined_LOO$Intensity.wec.h, "High")
contrasts(combined_LOO$Intensity.wec.h)
inten.wec.h <- lm(AbsDiff ~ Intensity.wec.h, data = combined_LOO)
summary(inten.wec.h)$coefficients

#Enrollment
enroll <- lm(AbsDiff ~ Enrollment , data = combined_LOO)
summary(enroll)

#perc FGN     
FGN <- lm(AbsDiff ~ Perc_FGN , data = combined_LOO)
summary(FGN)

#median score
Med.exam <- lm(AbsDiff ~ MedianExam , data = combined_LOO)
summary(Med.exam)

# All coefficients are saved in the dataframe: evaluation. We use this data to generate the visualization   
ggplot(evaluation, aes(x = beta, y = reorder(Categories, order), color = model)) +
  geom_point(size = 3.2) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.15,
                 linewidth = 1.2) +
  geom_vline(xintercept = 0,
             linetype = "dashed",
             linewidth = 0.8,
             color = "black") +
  labs(
    x = "Beta ± 95% CI",
    y = NULL
  ) +
  scale_colour_paletteer_d("MexBrewer::Alacena") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.title.y = element_blank(),
    axis.text = element_text(color = "black"),
    axis.title = element_text(size = 18),
    axis.title.x = element_text(color = "black"),
    legend.position = "none"
  )+
  theme(
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 1
    )
  )

# See Tables S32-S35 and Table S7 for outputs