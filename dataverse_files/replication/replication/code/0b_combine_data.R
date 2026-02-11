rm(list = ls())
library(tidyverse)
library(dplyr)
library(readxl)
 
path0 <- getwd()
path <- paste0(path0, "/output//estimates//")
path.test <- paste0(path0, "/output//tests//")
path.honest <- paste0(path0, "/output//honests//")
summary <- as.data.frame(read_xlsx(paste0(path0, "/metadata/paper_summary.xlsx")))
name.list <- c("beazer","bischof","bisgaard","blair","bokobza","Caughey",
               "chris_sub","Clark","clayton","Cox","Distelhorst",
               "eckhouse","Fouirnaies","FouirnaiesHall","Fouirnaies2022",
               "Fresh","garfias","GH","Grumbach","Hainmueller","hallyoder",
               "hirano","jiang","kilborn","kogan","magaloni","paglayan",
               "paysona","paysonb","Pierskalla","ravanilla","schafer",
               "Schubiger","Schuit","trounstine","weschle","zhang",
               "dahlstrom","dipoppa","esberg","grumbach2023","Hankinson",
               "kroeger","kuipers","latura","liao","marsh","sanford","skorge"
)
length(name.list)
# remove dreher


#colnames
#name reported reported_se  replicated replicated_se twfe twfe_se twfe_boot_se fect fect_boot_se
# iw iw_se iw_boot_se stack stack_se stack_boot_se cs_notyet cs_notyet_se cs_notyet_boot_se 
# cs_never cs_never_se cs_never_boot_se


output.colnames <- c("name", "reported", "reported_se", "replicated", "replicated_se", "twfe", "twfe_se", "twfe_boot_se", "fect", "fect_boot_se",
                     "iw", "iw_se", "iw_boot_se", "stack", "stack_se", "stack_boot_se", "cs_notyet", "cs_notyet_se", "cs_notyet_boot_se",
                     "didm","didm_se","didm_boot_se",
                     "cs_never", "cs_never_se", "cs_never_boot_se", 
                     "F_p","placebo_p","carryover_p",
                     "att_placebo","att_placebo_se",
                     "att_carryover","att_carryover_se",
                     "num.unit","unit.purecontrol","unit.always","num.obs","obs.purecontrol","obs.always", 
                     "placebo_honest_lb_m0", "placebo_honest_ub_m0","placebo_honest_mean_m0","placebo_honest_se_m0","placebo_honest_t_m0","placebo_honest_p_m0",
                     "placebo_honest_lb_m1", "placebo_honest_ub_m1","placebo_honest_mean_m1","placebo_honest_se_m1","placebo_honest_t_m1","placebo_honest_p_m1",
                     "placebo_honest_lb_m50", "placebo_honest_ub_m50","placebo_honest_mean_m50","placebo_honest_se_m50","placebo_honest_t_m50","placebo_honest_p_m50",
                     "placebo_honest_lb_m25", "placebo_honest_ub_m25","placebo_honest_mean_m25","placebo_honest_se_m25","placebo_honest_t_m25","placebo_honest_p_m25",
                     "att_carryover_all","att_carryover_all_se")
output <- as.data.frame(matrix(NA,nrow=0,ncol=length(output.colnames)))
colnames(output) <- output.colnames
files.list <- list.files(path)
files.test <- list.files(path.test)
files.honest <- list.files(path.honest)


for(name in name.list){
  load(paste0(path,name,".RData"))
  sub.output <- as.data.frame(matrix(NA,nrow=1,ncol=length(output.colnames)))
  colnames(sub.output) <- output.colnames
  sub.output$name <- name
  sub.output$reported <- tosave[which(tosave$name=="Reported"),"estimate"]
  sub.output$reported_se <- tosave[which(tosave$name=="Reported"),"se"]
  sub.output$replicated <- tosave[which(tosave$name=="Replicated"),"estimate"]
  sub.output$replicated_se <- tosave[which(tosave$name=="Replicated"),"se"]
  sub.output$twfe <- tosave[which(tosave$name=="TWFE"),"estimate"]
  sub.output$twfe_se <- tosave[which(tosave$name=="TWFE"),"se"]
  sub.output$twfe_boot_se <- tosave[which(tosave$name=="TWFE"),"se.boot"]
  sub.output$fect <- tosave[which(tosave$name=="FEct"),"estimate"]
  sub.output$fect_boot_se <- tosave[which(tosave$name=="FEct"),"se.boot"]
  if("Sun&Abraham" %in% tosave$name){
    sub.output$iw <- tosave[which(tosave$name=="Sun&Abraham"),"estimate"]
    sub.output$iw_se <- tosave[which(tosave$name=="Sun&Abraham"),"se"]
    sub.output$iw_boot_se <- tosave[which(tosave$name=="Sun&Abraham"),"se.boot"]
  }
  if("Stacked\nDID" %in% tosave$name){
    sub.output$stack <- tosave[which(tosave$name=="Stacked\nDID"),"estimate"]
    sub.output$stack_se <- tosave[which(tosave$name=="Stacked\nDID"),"se"]
    sub.output$stack_boot_se <- tosave[which(tosave$name=="Stacked\nDID"),"se.boot"]
  }
  if("Callaway\nSant'anna \n(NotYet)" %in% tosave$name){
    sub.output$cs_notyet <- tosave[which(tosave$name=="Callaway\nSant'anna \n(NotYet)"),"estimate"]
    sub.output$cs_notyet_se <- tosave[which(tosave$name=="Callaway\nSant'anna \n(NotYet)"),"se"]
    sub.output$cs_notyet_boot_se <- tosave[which(tosave$name=="Callaway\nSant'anna \n(NotYet)"),"se.boot"]
  }
  if("Callaway\nSant'anna \n(Never)" %in% tosave$name){
    sub.output$cs_never <- tosave[which(tosave$name=="Callaway\nSant'anna \n(Never)"),"estimate"]
    sub.output$cs_never_se <- tosave[which(tosave$name=="Callaway\nSant'anna \n(Never)"),"se"]
    sub.output$cs_never_boot_se <- tosave[which(tosave$name=="Callaway\nSant'anna \n(Never)"),"se.boot"]
  }
  if("DID_M" %in% tosave$name){
    sub.output$didm <- tosave[which(tosave$name=="DID_M"),"estimate"]
    sub.output$didm_se <- tosave[which(tosave$name=="DID_M"),"se"]
    sub.output$didm_boot_se <- tosave[which(tosave$name=="DID_M"),"se.boot"]
  }
  

  if(paste0(name,"_test.RData") %in% files.test){
    load(paste0(path.test,name,"_test.RData"))
    test.out <- c(test.out)
    sub.output$F_p <- test.out[1]
    sub.output$placebo_p <- test.out[4]
    sub.output$carryover_p <- test.out[5]
  }
  
  
  if(paste0(name,"_4.RData") %in% files.list){
    load(paste0(path,name,"_4.RData"))
    sub.output$num.obs <- output4['num.obs']
    sub.output$obs.purecontrol <- output4['obs.purecontrol']
    sub.output$obs.always <- output4['obs.always']
    sub.output$num.unit <- output4['num.unit']
    sub.output$unit.purecontrol <- output4['unit.purecontrol']
    sub.output$unit.always <- output4['unit.always']
    if("placebo.att" %in% names(output4)){
      sub.output$att_placebo <- output4["placebo.att"]
      sub.output$att_placebo_se <- output4["placebo.att.se"]
    }
    if("carryover.att" %in% names(output4)){
      sub.output$att_carryover <- output4["carryover.att"]
      sub.output$att_carryover_se <- output4["carryover.att.se"]      
    }
  }
  
  if(paste0(name,"_honest_p.RData") %in% files.honest){
    load(paste0(path.honest,name,"_honest_p.RData"))

    sub.output$placebo_honest_lb_m0 <- out.save.att1.p[1]
    sub.output$placebo_honest_ub_m0 <- out.save.att1.p[5]
    sub.output$placebo_honest_mean_m0 <- (out.save.att1.p[1]+out.save.att1.p[5])/2
    sub.output$placebo_honest_se_m0 <- (out.save.att1.p[5]-out.save.att1.p[1])/(1.96*2)
    sub.output$placebo_honest_t_m0 <- sub.output$placebo_honest_mean_m0/sub.output$placebo_honest_se_m0
    sub.output$placebo_honest_p_m0 <- 2 * (1 - pnorm(abs(sub.output$placebo_honest_t_m0)))
    
    sub.output$placebo_honest_lb_m1 <- out.save.att1.p[4]
    sub.output$placebo_honest_ub_m1 <- out.save.att1.p[8]
    sub.output$placebo_honest_mean_m1 <- (out.save.att1.p[4]+out.save.att1.p[8])/2
    sub.output$placebo_honest_se_m1 <- (out.save.att1.p[8]-out.save.att1.p[4])/(1.96*2)
    sub.output$placebo_honest_t_m1 <- sub.output$placebo_honest_mean_m1/sub.output$placebo_honest_se_m1
    sub.output$placebo_honest_p_m1 <- 2 * (1 - pnorm(abs(sub.output$placebo_honest_t_m1)))
    
    sub.output$placebo_honest_lb_m50 <- out.save.att1.p[3]
    sub.output$placebo_honest_ub_m50 <- out.save.att1.p[7]
    sub.output$placebo_honest_mean_m50 <- (out.save.att1.p[3]+out.save.att1.p[7])/2
    sub.output$placebo_honest_se_m50 <- (out.save.att1.p[7]-out.save.att1.p[3])/(1.96*2)
    sub.output$placebo_honest_t_m50 <- sub.output$placebo_honest_mean_m50/sub.output$placebo_honest_se_m50
    sub.output$placebo_honest_p_m50 <- 2 * (1 - pnorm(abs(sub.output$placebo_honest_t_m50)))
    
    sub.output$placebo_honest_lb_m25 <- out.save.att1.p[2]
    sub.output$placebo_honest_ub_m25 <- out.save.att1.p[6]
    sub.output$placebo_honest_mean_m25 <- (out.save.att1.p[2]+out.save.att1.p[6])/2
    sub.output$placebo_honest_se_m25 <- (out.save.att1.p[6]-out.save.att1.p[2])/(1.96*2)
    sub.output$placebo_honest_t_m25 <- sub.output$placebo_honest_mean_m25/sub.output$placebo_honest_se_m25
    sub.output$placebo_honest_p_m25 <- 2 * (1 - pnorm(abs(sub.output$placebo_honest_t_m25)))
  }
  
  if(paste0(name,"_carryoverall.RData") %in% files.list){
    load(paste0(path,name,"_carryoverall.RData"))
    sub.output$att_carryover_all <- out.carryover.all[,1]
    sub.output$att_carryover_all_se <- out.carryover.all[,2]
  }
  
  
  output <- rbind(output,sub.output)
}



output$Paper_Index <- output$name
output$name <- NULL
d <- inner_join(summary, output, by = "Paper_Index")

                                                                    
                                                                    
# $$$$$$$$\          $$$$$$$\  $$$$$$$\  $$$$$$\   $$$$$$\   $$$$$$\  
# \____$$  |$$$$$$\ $$  _____|$$  _____|$$  __$$\ $$  __$$\ $$  __$$\ 
#   $$$$ _/ \______|\$$$$$$\  $$ /      $$ /  $$ |$$ |  \__|$$$$$$$$ |
#  $$  _/            \____$$\ $$ |      $$ |  $$ |$$ |      $$   ____|
# $$$$$$$$\         $$$$$$$  |\$$$$$$$\ \$$$$$$  |$$ |      \$$$$$$$\ 
# \________|        \_______/  \_______| \______/ \__|       \_______|
                                                                    

# reported                 
d$z.reported <- d$reported/d$reported_se
d$z.reported.rep <- d$reported/d$replicated_se
d$z.reported.boot <- d$reported/d$twfe_boot_se

# replicated
d$z.replicated <- d$replicated/d$replicated_se 

# twfe
d$z.twfe <- d$twfe/d$twfe_se
d$z.twfe.boot <- d$twfe/d$twfe_boot_se
d$z.twfe.boot[is.na(d$z.twfe.boot)] <- d$z.twfe[is.na(d$z.twfe.boot)]


# fect
d$z.fect <- d$fect/d$fect_boot_se
d$z.fect_c <- d$att_carryover/d$att_carryover_se

# others
d$z.iw <- ifelse(is.na(d$iw_boot_se), d$iw/d$iw_se, d$iw/d$iw_boot_se)
d$z.stack <- ifelse(is.na(d$stack_boot_se), d$stack/d$stack_se, d$stack/d$stack_boot_se)
d$z.cs_notyet <- ifelse(is.na(d$cs_notyet_boot_se), d$cs_notyet/d$cs_notyet_se, d$cs_notyet/d$cs_notyet_boot_se)
d$z.cs_never <- ifelse(is.na(d$cs_never_boot_se), d$cs_never/d$cs_never_se, d$cs_never/d$cs_never_boot_se)
d$z.didm <- ifelse(is.na(d$didm_boot_se), d$didm/d$didm_se,
d$didm/d$didm_boot_se)


cat(d$Paper_Index,"\n")
dim(d)
colnames(d)

# remove Zhang's placebo p values because it only has one pretreatment period
# it is technically possible because it has one untreated posttreatment period
d$placebo_p[which(d$Paper_Index == "zhang")] <- NA 


save(d, file = paste0(path0, "/output/summary.RData"))






 