####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,            ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section D: BSEM # # # # # # # # # # # #

### Running multi-group BSEM for first-generation and continuing-generation students
### See Results Part 1 and SI Section 3

# Setting up the device space for extensive BSEM running.
options(future.globals.maxSize = 30 * 1024^3)  #30GB whenever available 

### Specifying the BSEM model #### 
bsem_full <- ' 
#measurement model 
control =~ Control_3 + Control_5 + Control_6 + Control_8 
value =~ Value_1 + Value_2 + Value_6 
belong =~ Belongingness_2 + Belongingness_3 + Belongingness_4 
relevance =~ RelevanceHelp_2 + RelevanceHelp_3 + RelevanceHelp_4 + RelevanceHelp_5 + RelevanceHelp_6 
competition =~ Competition_2 + Competition_6 + Competition_7 + Competition_8 
mastery =~ Mastery_2 + Mastery_4 + Mastery_6 
trust =~ Trust_1 + Trust_3 + Trust_4 + Trust_5 + Trust_8 + Trust_11 + Trust_12 
selfEfficacy =~ SelfEfficacy_1 + SelfEfficacy_2 + SelfEfficacy_3 + SelfEfficacy_4 

#regression models
z_aveExam ~ control + value + belong  + selfEfficacy + Active 
Active ~ Class
belong ~ relevance + competition + mastery + trust 
selfEfficacy ~ relevance + competition + mastery + trust 
control ~ relevance + competition + mastery + trust 
value ~ relevance + competition + mastery + trust 

#Instructor ID 
mastery ~ Class 
trust ~ Class 
relevance ~ Class 
competition ~ Class'

### Running BSEM ####  
MasterMerge <- read.csv("C:\\~path~\\MASTER_MERGE.csv")    # the student-level Master data with survey, gradebook, and video data
# We run the BSEM by identity groups
# First splitting the sample by identity groups
# FGN/CGN
MasterMerge_FGN <- MasterMerge[which(MasterMerge$FirstGen == "First Generation"),]
MasterMerge_CGN <- MasterMerge[which(MasterMerge$FirstGen == "Continuing Generation"),]
# Gender Identity 
MasterMerge_Male <- MasterMerge[which(MasterMerge$gender_cat == "Male"),]
MasterMerge_Female <- MasterMerge[which(MasterMerge$gender_cat == "Female"),]
MasterMerge_Nonconforming <- MasterMerge[which(MasterMerge$gender_cat == "Nonconforming"),]
# Racial identity 
MasterMerge_NonURM <- MasterMerge[which(MasterMerge$race_cat == "Non URM"),]
MasterMerge_Black <- MasterMerge[which(MasterMerge$race_cat == "Black"),]
MasterMerge_Hispanic <- MasterMerge[which(MasterMerge$race_cat == "Hispanic"),]
MasterMerge_Other <- MasterMerge[which(MasterMerge$race_cat == "Other URM"),]


# run BSEM for sample by FGN status, gender identity, and racial identity 
# We used weak default prior
All_FGN <- bsem(bsem_full, data = MasterMerge_FGN, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))  #1000 warm-ups and 2000 iteration with 4 chains. use 6 cores. 
All_CGN <- bsem(bsem_full, data = MasterMerge_CGN, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
saveRDS(All_FGN, file = "All_FGN.RDS")  #save the fitted BSEM in an RDS file, for further use
saveRDS(All_CGN, file = "All_CGN.RDS")
summary(All_FGN, fit.measures = TRUE)
summary(All_CGN, fit.measures = TRUE)

All_Male <- bsem(bsem_full, data = MasterMerge_Male, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
All_Female <- bsem(bsem_full, data = MasterMerge_Female, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
All_Nonconforming <- bsem(bsem_full, data = MasterMerge_Nonconforming, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
saveRDS(All_Male, file = "All_Male.RDS")
saveRDS(All_Female, file = "All_Female.RDS")
saveRDS(All_Nonconforming, file = "All_Nonconforming.RDS")

All_NonURM <- bsem(bsem_full, data = MasterMerge_NonURM, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
All_Hispanic <- bsem(bsem_full, data = MasterMerge_Hispanic, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
All_Other <- bsem(bsem_full, data = MasterMerge_Other, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
All_Black <- bsem(bsem_full, data = MasterMerge_Black, burnin = 1000, sample = 2000, n.chains = 4, bcontrol = list(cores = 6))
saveRDS(All_NonURM, file = "All_NonURM.RDS")
saveRDS(All_Hispanic, file = "All_Hispanic.RDS")
saveRDS(All_Other, file = "All_Other.RDS")
saveRDS(All_Black, file = "All_Black.RDS")


# Display the results (Tables S23-S31; Figs S3-S6)
summary(All_FGN)  #create results tables and diagrams based on results
summary(All_CGN)
summary(All_Male)
summary(All_Female)
summary(All_Nonconforming)
summary(All_NonURM)
summary(All_Hispanic)
summary(All_Other)
summary(All_Black)


# Checking the chain mixing
mcmc_list <- blavInspect(All_CGN, what = "mcmc")   #we are just showing one example for chain mixing checking, but we checked for all models. 
param_names <- colnames(mcmc_list[[1]])
print(param_names)
# Fig S2
mcmc_trace(mcmc_list, pars = param_names[26:31])   #the chain mixing figure was split into several parts for better format
mcmc_trace(mcmc_list, pars = param_names[32:37])
mcmc_trace(mcmc_list, pars = param_names[38:43])
mcmc_trace(mcmc_list, pars = param_names[44:47])
