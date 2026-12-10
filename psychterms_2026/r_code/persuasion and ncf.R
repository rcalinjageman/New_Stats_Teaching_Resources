# Script to prep data from
# Ebersole, C. R., Alaei, R., Atherton, O. E., Bernstein, M. J., Brown, M., Chartier, C. R., Chung, L. Y., Hermann, A. D., Joy-Gaba, J. A., Line, M. J., Rule, N. O., Sacco, D. F., Vaughn, L. A., & Nosek, B. A. (2017). Observe, hypothesize, test, repeat: Luttrell, Petty and Xu (2017) demonstrate good science. Journal of Experimental Social Psychology, 69, 184–186. https://doi.org/10.1016/j.jesp.2016.12.005
# For use with some teaching demonstrations
# Note that VCU is excluded due to insufficient data

library(forcats)
library(esci)
library(qpcR)

mydata <- read.csv("./data/ML3ELMFollowUp_withConditions.csv")

# -----------------------------------------
# Data pre and cleaning
# -----------------------------------------

# Doesn't seem to be enough data from VCU to analyze the interaction
mydata <- mydata[mydata$Site != "VCU", ]

mydata$Site <- as.factor(mydata$Site)

mydata$AQ <- fct_recode(
  as.factor(mydata$AQ),
  "Low Quality" = "-1",
  "High Quality" = "1"
)

mydata$RepType <- fct_recode(
  as.factor(mydata$RepType),
  "Poor Protocol" = "-1",
  "Strong Protocol" = "1"
)

mydata$Need_for_Cognition_Group <- ifelse(
  is.na(mydata$NFC), NA,
  ifelse(
    mydata$NFC > median(mydata$NFC, na.rm = TRUE), "High", "Low"
  )
)

mydata$Need_for_Cognition_Group <- factor(mydata$Need_for_Cognition_Group, levels = c("Low", "High"))

# Rename pers to Support
mydata$Support <- mydata$pers
mydata$pers <- NULL


# -----------------------------------------
# Parsing and outputs
# -----------------------------------------


single <- NULL
two_group <- NULL
two_effects <- NULL
just_persuasion <- NULL

for (myprotocol in levels(mydata$RepType)) {


  for (mysite in levels(mydata$Site)) {
    
    thisdata <- mydata[mydata$RepType == myprotocol & mydata$Site == mysite, ]
    
    if (myprotocol == "Strong Protocol") {

      just_persuasion <- qpcR:::cbind.na(
        just_persuasion,
        setNames(data.frame(thisdata$Support), mysite)
      )
    }
    
    write.csv(
      thisdata,
      paste(
        "./output/persuasion_and_nfc_argument_quality_at_",
        mysite,
        ".csv",
        sep = ""
      )
    )
    
    thesecolumns <- data.frame(site = mysite, protocol = myprotocol)
    
    single <- rbind(single, cbind(esci::estimate_magnitude(thisdata, Support)$overview, thesecolumns))
    
    tgres <- esci::estimate_mdiff_two(thisdata, Support, AQ)
    
    two_group <- rbind(
      two_group, 
      cbind(
        tgres$es_mean_difference[3, ], 
        tgres$overview[1, ]$n,
        tgres$overview[2, ]$n,
        tgres$overview[1, ]$sd,
        tgres$overview[2, ]$sd,
        thesecolumns
      )
    )    
    
    
    two_effects <- rbind(
      two_effects, 
      cbind(
        esci::estimate_mdiff_2x2_between(
          data = thisdata, 
          outcome_variable = Support, 
          grouping_variable_A = Need_for_Cognition_Group, 
          grouping_variable_B = AQ
        )$es_mean_difference[15, ],
        thesecolumns
      )
    )
    
  }  
  
}


write.csv(x = single, "./output/persuasion_and_nfc_overall_support.csv")
write.csv(x = two_group, "./output/persuasion_and_nfc_argument_quality.csv")
write.csv(x = two_effects, "./output/persuasion_and_nfc_interaction.csv")

write.csv(x = just_persuasion, "./output/persuasion_and_nfc_overall_by_site.csv")
