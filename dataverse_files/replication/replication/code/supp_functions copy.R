# TSCS Replication Final
library(dplyr)
library(readstata13)
library(fixest)
library(did)
library(fect)
library(panelView)
library(PanelMatch)
library(ggplot2)
library(patchwork)
library(bacondecomp)
library(dplyr)
library(parallel)
library(foreach)
library(doParallel)
library(HonestDiD)
library(DIDmultiplegtDYN)
#library(rJava)
library(doSNOW)
#also needs to source the bacon_analysis file

# This function drops the always treated units and generate the relative periods to the treatment.
data.preprocess <- function(data,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            drop.always.treated = TRUE,
                            drop.start.treat = FALSE,
                            drop.period = FALSE){

    # 0. Drop if D or index is missing
    size.0 <- dim(data)[1]
    data <- data[complete.cases(data[,c(D,index)]),]
    size.1 <- dim(data)[1]
    diff.1 <- size.0 - size.1
    cat(paste0("Number of Missing Observations Removed:",diff.1,".\n"))

    # 1. first drop always treated units
    if(drop.always.treated == TRUE){
      size.0 <- dim(data)[1]
      index.unit <- index[1]
      data <- as.data.frame(data %>% group_by(get(index.unit)) %>% mutate(treatment_mean = mean(get(D),na.rm = TRUE)))
      data <- data[which(data$treatment_mean<1),]
      size.1 <- dim(data)[1]
      diff.1 <- size.0 - size.1
      cat(paste0("Number of Always Treated Observations Removed:",diff.1,".\n"))
      data[,'treatment_mean'] <- NULL      
    }

    # 1.1 drop always treated periods
    if(drop.period==TRUE){
      size.0 <- dim(data)[1]
      index.time <- index[2]
      data <- as.data.frame(data %>% group_by(get(index.time)) %>% mutate(treatment_mean = mean(get(D),na.rm = TRUE)))
      data <- data[which(data$treatment_mean<1),]
      size.1 <- dim(data)[1]
      diff.1 <- size.0 - size.1
      cat(paste0("Number of Always Treated Periods Observations Removed:",diff.1,".\n"))
      data[,'treatment_mean'] <- NULL      
    }

    # 2. get cohort
    data <- get.cohort(data,
                       D = D,
                       start0 = TRUE,
                       index = index)

    # 3. Generate a Treatment Indicator treat
    data$treat <- 0
    data[which(data$Cohort!='Control'),'treat'] <- 1
    data[which(is.na(data$Time_to_Treatment)), "treat"] <- 0

    # 4. remove observations that starts with treated status
    remove <- intersect(which(is.na(data$Time_to_Treatment)), which(data[,d]==1)) 
    if(drop.start.treat){
      if(length(remove)>0){data <- data[-remove,]}
    }

    # 5. replace NA
    data[which(is.na(data$FirstTreat)),"FirstTreat"] <- 0
    data[which(is.na(data$Time_to_Treatment)), "Time_to_Treatment"] <- 9999
    return(data)
}


# TWFE point estimate
# input: an output of get.cohort()
# Y, D, X, index, cluster, LDV, ULT, FE_plus (additional fixed effects)
# return estimated coef and clustered standard error using TWFE 
twfe.point <- function(data,
                       Y,
                       D,
                       X,
                       index,
                       cluster,
                       force = 3,
                       FE_plus = NULL,
                       LDV = 0,
                       ULT = 0){
    if (length(X) > 0) {
      fm.reg <- paste(Y, "~", D, "+", paste(X, collapse = "+")) 
    } 
    else {
      fm.reg <- paste0(Y, "~", D) 
    }

    if (force == 3){
      index.use <- index
    }
    else if(force == 2){
      index.use <- index[2]
    }
    else if(force == 1){
      index.use <- index[1]
    }

    if (length(FE_plus) == 0){
      fm.fe <- paste(index.use, collapse="+")
    } 
    else{
      fm.fe <- paste(c(index.use, FE_plus), collapse="+")
    }

    if(ULT == 1){
        fm.fe <- paste0(fm.fe, "+", index[1], "[[", index[2], "]]")
    }

    if(LDV == 1){
        fm.reg <- paste0(fm.reg, "+l(",Y,",1)")
    }

    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))
    output <- try(feols(formula,data = data, cluster = index[1], panel.id = index),silent = TRUE)
    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      if(D %in% rownames(output$coeftable)){
        return(output$coeftable[D,])        
      }
      else{return(NA)}

    }
}


# cluster bootstrap on cluster
twfe.point.boot <- function(data,
                            nboots = 200,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            force = 3,
                            FE_plus = NULL,
                            LDV = 0,
                            ULT = 0,
                            parallel = 1){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)

    if(parallel == 1){
      bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'twfe.point') %dopar% {
        boot.id <- c()
        new.id <- c()
        level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
        for (j in 1:length(level.id)) {
            boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
            new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
        }
        s <- as.data.frame(data[boot.id,])
        s[,'new.id'] <- new.id
        index.new <- c('new.id',index[2])
        est_twfe <- twfe.point(data = s,
                              Y = Y,
                              D = D,
                              X = X,
                              index = index.new,
                              cluster = index.new[1],
                              force = force,
                              FE_plus = FE_plus,
                              LDV = LDV,
                              ULT = ULT)
        sub.output <- est_twfe[1]
        return(sub.output)
      }
      stopCluster(myCluster)
    }

    if(parallel == 0){
      bootout <- matrix(NA,nrow=1,ncol=0)
      for(ii in c(1:nboots)){
        boot.id <- c()
        new.id <- c()
        level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
        for (j in 1:length(level.id)) {
            boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
            new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
        }
        s <- as.data.frame(data[boot.id,])
        s[,'new.id'] <- new.id
        index.new <- c('new.id',index[2])
        est_twfe <- twfe.point(data = s,
                              Y = Y,
                              D = D,
                              X = X,
                              index = index.new,
                              cluster = index.new[1],
                              force = force,
                              FE_plus = FE_plus,
                              LDV = LDV,
                              ULT = ULT)
        sub.output <- est_twfe[1]
        bootout <- cbind(bootout,sub.output)
      }
    }

    return(bootout)
}





twfe.point.jackknife <- function(data,
                                 Y,
                                 D,
                                 X,
                                 index,
                                 force = 3,
                                 FE_plus = NULL,
                                 LDV = 0,
                                 ULT = 0,
                                 parallel = 1){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    unique.id <- unique(data[,index[1]])
    n.jack <- length(unique.id)

    if(parallel == 1){
        bootout <- foreach(i=1:n.jack, .combine = cbind, .packages = "fixest", .export = 'twfe.point') %dopar% {
        s <- data[which(data[,index[1]]!=unique.id[i]),]
        est_twfe <- twfe.point(data = s,
                              Y = Y,
                              D = D,
                              X = X,
                              index = index,
                              cluster = index[1],
                              force = force,
                              FE_plus = FE_plus,
                              LDV = LDV,
                              ULT = ULT)
        sub.output <- est_twfe[1]
        return(sub.output)
      }
      stopCluster(myCluster)
    }

    if(parallel == 0){
      bootout <- matrix(NA,nrow=1,ncol=0)
      for(i in c(1:n.jack)){
        s <- data[which(data[,index[1]]!=unique.id[i]),]
        est_twfe <- twfe.point(data = s,
                              Y = Y,
                              D = D,
                              X = X,
                              index = index,
                              cluster = index[1],
                              force = force,
                              FE_plus = FE_plus,
                              LDV = LDV,
                              ULT = ULT)
        sub.output <- est_twfe[1]
        bootout <- cbind(bootout,sub.output)
      }
    }

    return(bootout)
}



# output the est (boot)
twfe.point.coef <- function(data,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            force = 3,
                            FE_plus = NULL,
                            LDV = 0,
                            ULT = 0,
                            boot = TRUE,
                            vartype = "bootstrap",
                            nboots = 200,
                            parallel = TRUE
                            ){
    est <- twfe.point(data = data,
                      Y = Y,
                      D = D,
                      X = X,
                      index = index,
                      cluster = cluster,
                      force = force,
                      FE_plus = FE_plus,
                      LDV = LDV,
                      ULT = ULT)
    if(boot == TRUE & vartype == "bootstrap"){
        est.boot <- twfe.point.boot(data = data,
                                    Y = Y,
                                    D = D,
                                    X = X,
                                    index = index,
                                    cluster = cluster,
                                    force = force,
                                    FE_plus = FE_plus,
                                    LDV = LDV,
                                    ULT = ULT,
                                    nboots = nboots,
                                    parallel = parallel)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE))
    }
    else if(boot == TRUE & vartype == "jackknife"){
      est.jackknife <- twfe.point.jackknife(data = data,
                                            Y = Y,
                                            D = D,
                                            X = X,
                                            index = index,
                                            force = force,
                                            FE_plus = FE_plus,
                                            LDV = LDV,
                                            ULT = ULT,
                                            parallel = parallel)
        est.j <- jackknifed(est[1], 
                            est.jackknife)
        est.sd <- est.j$se
        est.CI <- c(est.j$CI.l,est.j$CI.u)
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- est[1]
    est.out[1,2] <- est[2]
    est.out[1,3] <- est[1] - 1.96*est[2]
    est.out[1,4] <- est[1] + 1.96*est[2]
    if(boot == TRUE){
        est.out[1,5] <- est.sd
        est.out[1,6] <- est.CI[1]
        est.out[1,7] <- est.CI[2]
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    else{
        est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    return(est.out)
} 


# SA Point Estimate
# after dropping always treated units
# after generating the relative periods to the treatment
sa.point <- function(data,
                     Y,
                     D,
                     X,
                     index,
                     cluster){
    if (length(X) > 0) {
        fm.reg <- paste0(Y, "~", paste0("sunab(FirstTreat,",index[2], ",att = TRUE)"), "+", paste(X, collapse = "+")) 
    } 
    else{
        fm.reg <- paste0(Y, "~", paste0("sunab(FirstTreat,",index[2], ",att = TRUE)")) 
    }
    fm.fe <- paste(index, collapse="+")
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))
    output <- try(feols(formula,data = data, cluster = index[1], panel.id = index),silent = TRUE)
    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      return(output$coeftable['ATT',])
    }
}

# cluster bootstrap on cluster
sa.point.boot <- function(data,
                          nboots = 200,
                          Y,
                          D,
                          X,
                          index,
                          cluster){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)

    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'sa.point') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new <- c('new.id',index[2])
      est_sa <- sa.point(data = s,
                         Y = Y,
                         D = D,
                         X = X,
                         index = index.new,
                         cluster = index.new[1])
      sub.output <- est_sa[1]
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}

sa.point.coef <- function(data,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            boot = TRUE,
                            nboots = 200
                            ){
    est <- sa.point(data = data,
                      Y = Y,
                      D = D,
                      X = X,
                      index = index,
                      cluster = cluster)
    if(boot == TRUE){
        est.boot <- sa.point.boot(data = data,
                                    Y = Y,
                                    D = D,
                                    X = X,
                                    index = index,
                                    cluster = cluster,
                                    nboots = nboots)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- est[1]
    est.out[1,2] <- est[2]
    est.out[1,3] <- est[1] - 1.96*est[2]
    est.out[1,4] <- est[1] + 1.96*est[2]
    if(boot == TRUE){
        est.out[1,5] <- est.sd
        est.out[1,6] <- est.CI[1]
        est.out[1,7] <- est.CI[2]
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    else{
        est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    return(est.out)
} 


# stacked DiD
stack.point <- function(data,
                        Y,
                        D,
                        X,
                        index,
                        cluster){
    df.st <- NULL
    target.cohorts <- setdiff(unique(data$Cohort),"Control")
    k <- 1
    for(cohort in target.cohorts){
      df.sub <- data[which(data$Cohort%in%c(cohort,"Control")),]
      df.sub$stack <- k
      df.st <- rbind(df.st,df.sub)
      k <- k + 1
    }
    df.st$st_unit <- as.numeric(factor(paste0(df.st$stack,'-',df.st[,index[1]])))
    df.st$st_time <- as.numeric(factor(paste0(df.st$stack,'-',df.st[,index[2]])))
    index.new <- c('st_unit',"st_time")
    if (length(X) > 0) {
      fm.reg <- paste(Y, "~", D, "+", paste(X, collapse = "+")) 
    } 
    else {
      fm.reg <- paste0(Y, "~", D) 
    }
    fm.fe <- paste(index.new, collapse="+")
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))
    output <- try(feols(formula,data = df.st, cluster = index.new[1]),silent = TRUE)
    #output <- feols(formula,data = df.st, cluster = index.new[1])
    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      #print(output)
      return(output$coeftable[D,])
    }
}


stack.point.boot <- function(data,
                             nboots = 200,
                             Y,
                             D,
                             X,
                             index,
                             cluster){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)

    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'stack.point') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new <- c('new.id',index[2])
      est_stack <- stack.point(data = s,
                               Y = Y,
                               D = D,
                               X = X,
                               index = index.new,
                               cluster = index.new[1])
      sub.output <- est_stack[1]
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


stack.point.coef <- function(data,
                             Y,
                             D,
                             X,
                             index,
                             cluster,
                             boot = TRUE,
                             nboots = 200
                            ){
    est <- stack.point(data = data,
                      Y = Y,
                      D = D,
                      X = X,
                      index = index,
                      cluster = cluster)
    if(boot == TRUE){
        est.boot <- stack.point.boot(data = data,
                                    Y = Y,
                                    D = D,
                                    X = X,
                                    index = index,
                                    cluster = cluster,
                                    nboots = nboots)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- est[1]
    est.out[1,2] <- est[2]
    est.out[1,3] <- est[1] - 1.96*est[2]
    est.out[1,4] <- est[1] + 1.96*est[2]
    if(boot == TRUE){
        est.out[1,5] <- est.sd
        est.out[1,6] <- est.CI[1]
        est.out[1,7] <- est.CI[2]
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    else{
        est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    return(est.out)
} 



cs.point <- function(data,
                     Y,
                     D,
                     X,
                     index,
                     cluster, 
                     control_group = "notyettreated",
                     allow_unbalanced_panel = TRUE){

  if(length(X)==0){
    xfm <- as.formula("~1")
  }
  else{
    xfm <- as.formula(paste0("~",paste(X, collapse = "+")))
  }

  cs_est <- try(att_gt(yname = Y,
                   gname = "FirstTreat",
                   idname = index[1],
                   tname = index[2],
                   xformla = xfm,
                   control_group = control_group,
                   allow_unbalanced_panel = allow_unbalanced_panel,
                   data = data,
                   clustervars = cluster,
                   est_method = "reg"),silent = TRUE)
  
  if('try-error' %in% class(cs_est)){
    return(NA)
  }

  cs.est.att <- aggte(cs_est, type = "simple",na.rm=T,bstrap=FALSE)

  return(c(cs.est.att$overall.att, cs.est.att$overall.se))
}



cs.point.boot <- function(data,
                          nboots = 200,
                          Y,
                          D,
                          X,
                          index,
                          cluster,
                          control_group = "notyettreated",
                          allow_unbalanced_panel = TRUE){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)

    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "did", .export = 'cs.point') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new <- c('new.id',index[2])
      est_cs <- cs.point(data = s,
                         Y = Y,
                         D = D,
                         X = X,
                         index = index.new,
                         cluster = index.new[1], 
                         control_group = control_group,
                         allow_unbalanced_panel = allow_unbalanced_panel)
      sub.output <- est_cs[1]
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


cs.point.coef <- function(data,
                          Y,
                          D,
                          X,
                          index,
                          cluster,
                          control_group = "notyettreated",
                          allow_unbalanced_panel = TRUE,
                          boot = TRUE,
                          nboots = 200){
    est <- cs.point(data = data,
                    Y = Y,
                    D = D,
                    X = X,
                    index = index,
                    cluster = cluster,
                    control_group = control_group,
                    allow_unbalanced_panel = allow_unbalanced_panel)
    if(boot == TRUE){
        est.boot <- cs.point.boot(data = data,
                                  Y = Y,
                                  D = D,
                                  X = X,
                                  index = index,
                                  cluster = cluster,
                                  nboots = nboots,
                                  control_group = control_group,
                                  allow_unbalanced_panel = allow_unbalanced_panel)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- est[1]
    est.out[1,2] <- est[2]
    est.out[1,3] <- est[1] - 1.96*est[2]
    est.out[1,4] <- est[1] + 1.96*est[2]
    if(boot == TRUE){
        est.out[1,5] <- est.sd
        est.out[1,6] <- est.CI[1]
        est.out[1,7] <- est.CI[2]
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    else{
        est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
        colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    return(est.out)
} 

#TWFE Dynamic Treatment Effects
twfe.dynamic <- function(data,
                         Y,
                         D,
                         X,
                         index,
                         cluster,
                         ref = -1,
                         force = 3,
                         FE_plus = NULL,
                         LDV = 0,
                         ULT = 0){
    if (length(X) > 0) {
      fm.reg <- paste(Y, "~", paste0("i(Time_to_Treatment, treat, ref =",ref  ,")"), "+", paste(X, collapse = "+"))
    } 
    else {
      fm.reg <- paste(Y, "~", paste0("i(Time_to_Treatment, treat, ref =",ref  ,")"))
    }

    if (force == 3){
      index.use <- index
    }
    else if(force == 2){
      index.use <- index[2]
    }
    else if(force == 1){
      index.use <- index[1]
    }
    
    if (length(FE_plus) == 0){
      fm.fe <- paste(index.use, collapse="+")
    } 
    else{
      fm.fe <- paste(c(index.use, FE_plus), collapse="+")
    }
    if(ULT == 1){
        fm.fe <- paste0(fm.fe, "+", index[1], "[[", index[2], "]]")
    }
    if(LDV == 1){
        fm.reg <- paste0(fm.reg, "+l(",Y,",1)")
    }
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))

    #output <- try(feols(formula,data = data, cluster = cluster, panel.id = index), silent = TRUE)
    output <- feols(formula,data = data, cluster = cluster, panel.id = index)
    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      use.name <- intersect(paste0("Time_to_Treatment::",setdiff(sort(unique(data$Time_to_Treatment)),-1),":treat"),rownames(output$coeftable))
      if(length(use.name) >1){
        return(output$coeftable[use.name,])
      }
      else{
        final.output <- matrix(output$coeftable[use.name,],nrow = 1)
        rownames(final.output) <- "Time_to_Treatment::0:treat"
        colnames(final.output) <- c("Estimate", "Std. Error",    "t value",     "Pr(>|t|)")
        return(final.output)
      }
    }                   
}

twfe.dynamic.boot <- function(est,
                              data,
                              nboots = 200,
                              Y,
                              D,
                              X,
                              index,
                              cluster,
                              ref = -1,
                              force = 3,
                              FE_plus = NULL, 
                              LDV = 0,
                              ULT = 0){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)
    use.name <- rownames(est)
    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'twfe.dynamic') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new <- c('new.id',index[2])
      boot <- twfe.dynamic(data = s,
                               Y = Y,
                               D = D,
                               X = X,
                               index = index.new,
                               cluster = index.new[1],
                               ref= ref,
                               force = force,
                               FE_plus = FE_plus,
                               LDV = LDV,
                               ULT = ULT)
      
      sub.output <- matrix(NA,nrow=dim(est)[1],ncol = 1)
      rownames(sub.output) <- rownames(est)
      if(length(boot)==1){
        return(sub.output)
      }
      
      for(sub.name in rownames(boot)){
        if(sub.name %in% rownames(est)){
          sub.output[sub.name,1] <- boot[sub.name,1]
        }
      }
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}

twfe.dynamic.jackknife <- function(est,
                                   data,
                                   Y,
                                   D,
                                   X,
                                   index,
                                   ref = -1,
                                   force = 3,
                                   FE_plus = NULL, 
                                   LDV = 0,
                                   ULT = 0){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    unique.id <- unique(data[,index[1]])
    n.jack <- length(unique.id)
    use.name <- rownames(est)
    bootout <- foreach(i=1:n.jack, .combine = cbind, .packages = "fixest", .export = 'twfe.dynamic') %dopar% {
    s <- data[which(data[,index[1]]!=unique.id[i]),]
    boot <- twfe.dynamic(data = s,
                           Y = Y,
                           D = D,
                           X = X,
                           index = index,
                           cluster = index[1],
                           ref= ref,
                           force = force,
                           FE_plus = FE_plus,
                           LDV = LDV,
                           ULT = ULT)
      
      sub.output <- matrix(NA,nrow=dim(est)[1],ncol = 1)
      rownames(sub.output) <- rownames(est)
      if(length(boot)==1){
        return(sub.output)
      }
      
      for(sub.name in rownames(boot)){
        if(sub.name %in% rownames(est)){
          sub.output[sub.name,1] <- boot[sub.name,1]
        }
      }
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


twfe.dynamic.coef <- function(data,
                              Y,
                              D,
                              X,
                              index,
                              cluster,
                              force = 3,
                              ref = -1,
                              LDV = 0,
                              ULT = 0,
                              FE_plus = NULL,
                              boot = TRUE,
                              nboots = 200,
                              vartype = "bootstrap"){
    est <- twfe.dynamic(data = data,
                        Y = Y,
                        D = D,
                        X = X,
                        index = index,
                        cluster = cluster,
                        ref = ref,
                        force = force,
                        FE_plus = FE_plus,
                        LDV = LDV,
                        ULT = ULT)
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 8)
    est.out[,1] <- as.numeric(gsub(":treat","",gsub("Time_to_Treatment::","",rownames(est)))) + 1
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,1] - 1.96*est[,2]
    est.out[,5] <- est[,1] + 1.96*est[,2]

    if(boot == TRUE & vartype == "bootstrap"){
        est.boot <- twfe.dynamic.boot(est = est,
                                      data = data,
                                      Y = Y,
                                      D = D,
                                      X = X,
                                      index = index,
                                      cluster = cluster,
                                      ref = ref,
                                      force = force,
                                      FE_plus = FE_plus,
                                      LDV = LDV,
                                      ULT = ULT,
                                      nboots = nboots)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- t(apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE)))
    }
    else if(boot == TRUE & vartype == "jackknife"){
      est.boot <- twfe.dynamic.jackknife(est = est,
                                         data = data,
                                         Y = Y,
                                         D = D,
                                         X = X,
                                         index = index,
                                         ref = ref,
                                         force = force,
                                         FE_plus = FE_plus,
                                         LDV = LDV,
                                         ULT = ULT)
      est.j <- jackknifed(c(est.out[,2]), 
                            (est.boot))
      #return(est.j)
      est.sd <- est.j$se
      est.CI.l <- est.j$CI.l
      est.CI.u <- est.j$CI.u
      est.CI <- cbind(est.CI.l,est.CI.u)
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }

    #T; #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot

    if(boot == TRUE){
        est.out[,6] <- est.sd
        est.out[,7] <- est.CI[,1]
        est.out[,8] <- est.CI[,2]
        colnames(est.out) <- c("T","estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
        est.out <- rbind(est.out,rep(0,8))
    }
    else{
        est.out <- est.out[,c(1:5)]
        colnames(est.out) <- c("T","estimate","se","lb","ub")
        est.out <- rbind(est.out,rep(0,5))
    }
    
    est.out <- as.data.frame(est.out)
    est.out <- est.out[order(est.out$T),]
    return(est.out)
}



sa.dynamic <- function(data,
                         Y,
                         D,
                         X,
                         index,
                         cluster){
    if (length(X) > 0) {
        fm.reg <- paste0(Y, "~", paste0("sunab(FirstTreat,",index[2], ")"), "+", paste(X, collapse = "+")) 
    } 
    else{
        fm.reg <- paste0(Y, "~", paste0("sunab(FirstTreat,",index[2], ")")) 
    }
    fm.fe <- paste(index, collapse="+")
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))
    fm.fe <- paste(index, collapse="+")
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))

    output <- try(feols(formula,data = data, cluster = cluster, panel.id = index),silent = TRUE)

    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      use.name <- intersect(paste0(index[2],"::",setdiff(sort(unique(data$Time_to_Treatment)),-1)),rownames(output$coeftable))
      return(output$coeftable[use.name,])
    }                   
}

sa.dynamic.boot <- function(est,
                            data,
                            nboots = 200,
                            Y,
                            D,
                            X,
                            index,
                            cluster){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)
    use.name <- rownames(est)
    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'sa.dynamic') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new <- c('new.id',index[2])
      boot <- sa.dynamic(data = s,
                         Y = Y,
                         D = D,
                         X = X,
                         index = index.new,
                         cluster = index.new[1])
      
      sub.output <- matrix(NA,nrow=dim(est)[1],ncol = 1)
      rownames(sub.output) <- rownames(est)
      if(length(boot)==1){
        return(sub.output)
      }
      
      for(sub.name in rownames(boot)){
        if(sub.name %in% rownames(est)){
          sub.output[sub.name,1] <- boot[sub.name,1]
        }
      }
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


sa.dynamic.coef <- function(data,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            boot = TRUE,
                            nboots = 200){
    est <- sa.dynamic(data = data,
                        Y = Y,
                        D = D,
                        X = X,
                        index = index,
                        cluster = cluster)
    if(boot == TRUE){
        est.boot <- sa.dynamic.boot(est = est,
                                    data = data,
                                    Y = Y,
                                    D = D,
                                    X = X,
                                    index = index,
                                    cluster = cluster,
                                    nboots = nboots)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- t(apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE)))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }

    #T; #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 8)
    est.out[,1] <- as.numeric(gsub(paste0(index[2],"::"),"",rownames(est))) + 1
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,1] - 1.96*est[,2]
    est.out[,5] <- est[,1] + 1.96*est[,2]
    if(boot == TRUE){
        est.out[,6] <- est.sd
        est.out[,7] <- est.CI[,1]
        est.out[,8] <- est.CI[,2]
        colnames(est.out) <- c("T","estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
        est.out <- rbind(est.out,rep(0,8))
    }
    else{
        est.out <- est.out[,c(1:5)]
        colnames(est.out) <- c("T","estimate","se","lb","ub")
        est.out <- rbind(est.out,rep(0,5))
    }
    est.out <- as.data.frame(est.out)
    est.out <- est.out[order(est.out$T),]
    return(est.out)
}


stack.dynamic <- function(data,
                          Y,
                          D,
                          X,
                          index,
                          cluster){
    df.st <- NULL
    target.cohorts <- setdiff(unique(data$Cohort),"Control")
    k <- 1
    for(cohort in target.cohorts){
      df.sub <- data[which(data$Cohort%in%c(cohort,"Control")),]
      df.sub$stack <- k
      df.st <- rbind(df.st,df.sub)
      k <- k + 1
    }
    df.st$st_unit <- as.numeric(factor(paste0(df.st$stack,'-',df.st[,index[1]])))
    df.st$st_time <- as.numeric(factor(paste0(df.st$stack,'-',df.st[,index[2]])))
    index.new <- c('st_unit',"st_time")
    if (length(X) > 0) {
      fm.reg <- paste(Y, "~", paste0("i(Time_to_Treatment, treat, ref =",-1 ,")"), "+", paste(X, collapse = "+"))
    } 
    else {
      fm.reg <- paste(Y, "~", paste0("i(Time_to_Treatment, treat, ref =",-1 ,")"))
    }
    
    fm.fe <- paste(index.new, collapse="+")
    formula <- as.formula(paste(c(fm.reg, fm.fe), collapse="|"))
    output <- try(feols(formula,data = df.st, cluster = index.new[1]),silent = TRUE)
    #output <- feols(formula,data = df.st, cluster = index.new[1])

    if('try-error' %in% class(output)){
      return(NA)
    }
    else{
      use.name <- intersect(paste0("Time_to_Treatment::",setdiff(sort(unique(data$Time_to_Treatment)),-1),":treat"),rownames(output$coeftable))
      return(output$coeftable[use.name,])
    }
}

stack.dynamic.boot <- function(est,
                               data,
                               nboots = 200,
                               Y,
                               D,
                               X,
                               index,
                               cluster){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)
    use.name <- rownames(est)
    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "fixest", .export = 'stack.dynamic') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new2 <- c('new.id',index[2])
      boot <- stack.dynamic(data = s,
                            Y = Y,
                            D = D,
                            X = X,
                            index = index.new2,
                            cluster = index.new2[1])
      sub.output <- matrix(NA,nrow=dim(est)[1],ncol = 1)
      rownames(sub.output) <- rownames(est)
      if(length(boot)==1){
        return(sub.output)
      }
      
      for(sub.name in rownames(boot)){
        if(sub.name %in% rownames(est)){
          sub.output[sub.name,1] <- boot[sub.name,1]
        }
      }
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


stack.dynamic.coef <- function(data,
                               Y,
                               D,
                               X,
                               index,
                               cluster,
                               boot = TRUE,
                               nboots = 200){
    est <- stack.dynamic(data = data,
                         Y = Y,
                         D = D,
                         X = X,
                         index = index,
                         cluster = cluster)
    if(boot == TRUE){
        est.boot <- stack.dynamic.boot(est = est,
                                       data = data,
                                       Y = Y,
                                       D = D,
                                       X = X,
                                       index = index,
                                       cluster = cluster,
                                       nboots = nboots)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- t(apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE)))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }

    #T; #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 8)
    est.out[,1] <- as.numeric(gsub(":treat","",gsub("Time_to_Treatment::","",rownames(est)))) + 1
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,1] - 1.96*est[,2]
    est.out[,5] <- est[,1] + 1.96*est[,2]
    if(boot == TRUE){
        est.out[,6] <- est.sd
        est.out[,7] <- est.CI[,1]
        est.out[,8] <- est.CI[,2]
        colnames(est.out) <- c("T","estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
        est.out <- rbind(est.out,rep(0,8))
    }
    else{
        est.out <- est.out[,c(1:5)]
        colnames(est.out) <- c("T","estimate","se","lb","ub")
        est.out <- rbind(est.out,rep(0,5))
    }
    est.out <- as.data.frame(est.out)
    est.out <- est.out[order(est.out$T),]
    return(est.out)
}


cs.dynamic <- function(data,
                       Y,
                       D,
                       X,
                       index,
                       cluster, 
                       control_group = "notyettreated",
                       base_period = 'varying',
                       allow_unbalanced_panel = TRUE){

  if(length(X)==0){
    xfm <- as.formula("~1")
  }
  else{
    xfm <- as.formula(paste0("~",paste(X, collapse = "+")))
  }

cs_est <- try(att_gt(yname = Y,
                     gname = "FirstTreat",
                     idname = index[1],
                     tname = index[2],
                     xformla = xfm,
                     control_group = control_group,
                     allow_unbalanced_panel = allow_unbalanced_panel,
                     base_period = base_period,
                     data = data,
                     clustervars = cluster,
                     est_method = "reg"), silent = TRUE)

# Check for errors in cs_est
if (inherits(cs_est, "try-error")) {
  return(NA)
}

cs_est_agg <- try(aggte(cs_est, type = "dynamic",
                         na.rm = TRUE, bstrap = FALSE, cband = FALSE), 
                  silent = TRUE)

# Check for errors in cs_est_agg
if (inherits(cs_est_agg, "try-error")) {
  return(NA)
}
  output <- cbind(cs_est_agg$att.egt,cs_est_agg$se.egt,cs_est_agg$egt)
  colnames(output) <- c("ATT",'SE','T')
  rownames(output) <- as.character(output[,'T'])
  return(output)
}




cs.dynamic.boot <- function(est,
                            data,
                            Y,
                            D,
                            X,
                            index,
                            cluster, 
                            control_group = "notyettreated",
                            allow_unbalanced_panel = TRUE,
                            base_period = 'varying',
                            nboots = 200){
    myCluster <- makeCluster(30)
    registerDoParallel(myCluster)
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)
    use.name <- rownames(est)
    bootout <- foreach(i=1:nboots, .combine = cbind, .packages = "did", .export = 'cs.dynamic') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,])
      s[,'new.id'] <- new.id
      index.new2 <- c('new.id',index[2])
      boot <- cs.dynamic(data = s,
                         Y = Y,
                         D = D,
                         X = X,
                         index = index.new2,
                         cluster = index.new2[1],
                         control_group = control_group,
                         base_period = base_period,
                         allow_unbalanced_panel = allow_unbalanced_panel)
      sub.output <- matrix(NA,nrow=dim(est)[1],ncol = 1)
      rownames(sub.output) <- rownames(est)
      if(length(boot)==1){
        return(sub.output)
      }
      
      for(sub.name in rownames(boot)){
        if(sub.name %in% rownames(est)){
          sub.output[sub.name,1] <- boot[sub.name,1]
        }
      }
      return(sub.output)
    }
    stopCluster(myCluster)
    return(bootout)
}


cs.dynamic.coef <- function(data,
                            Y,
                            D,
                            X,
                            index,
                            cluster,
                            control_group = "notyettreated",
                            allow_unbalanced_panel = TRUE,
                            base_period = 'varying',
                            boot = TRUE,
                            nboots = 200){
    est <- cs.dynamic(data = data,
                      Y = Y,
                      D = D,
                      X = X,
                      index = index,
                      cluster = cluster,
                      control_group = control_group,
                      base_period = base_period,
                      allow_unbalanced_panel = allow_unbalanced_panel)
    if(boot == TRUE){
        est.boot <- cs.dynamic.boot(est = est,
                                    data = data,
                                    Y = Y,
                                    D = D,
                                    X = X,
                                    index = index,
                                    cluster = cluster,
                                    nboots = nboots,
                                    control_group = control_group,
                                    allow_unbalanced_panel = allow_unbalanced_panel,
                                    base_period = base_period)
        est.sd <- apply(est.boot,1,sd,na.rm=TRUE)
        est.CI <- t(apply(est.boot,1,function(x) quantile(x,c(0.025,0.975),na.rm=TRUE)))
    }
    else{
        est.sd <- est.CI <- est.boot <- NULL
    }

    #T; #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 8)
    est.out[,1] <- as.numeric(est[,'T']) + 1
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,1] - 1.96*est[,2]
    est.out[,5] <- est[,1] + 1.96*est[,2]
    if(boot == TRUE){
        est.out[,6] <- est.sd
        est.out[,7] <- est.CI[,1]
        est.out[,8] <- est.CI[,2]
        colnames(est.out) <- c("T","estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    }
    else{
        est.out <- est.out[,c(1:5)]
        colnames(est.out) <- c("T","estimate","se","lb","ub")
    }
    est.out <- as.data.frame(est.out)
    est.out <- est.out[order(est.out$T),]
    return(est.out)
}

fect.coef <- function(data,
                      Y,
                      D,
                      X,
                      index,
                      nboots = 200,
                      force = 3,
                      FE_plus = NULL,
                      LDV = 0,
                      ULT = 0,
                      quantile.CI = 0,
                      vartype = 'bootstrap',
                      parallel = TRUE){
    if(is.null(FE_plus)){
        if(LDV == 0 & ULT == 0){
            out <- fect(data = data, Y = Y, D = D, X = X, index = index, force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "fe", se = 1, parallel = parallel,vartype=vartype)
        }
        else if(LDV == 0 & ULT == 1){
            out <- fect(data = data, Y = Y, D = D, X = X, index = index, force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "polynomial", degree = 1, se = 1, parallel = parallel,vartype=vartype)
        }
        else if(LDV == 1 & ULT == 0){
            data <- as.data.frame(data %>% group_by(get(index[1])) %>% mutate(Y_lag_1 = lag(get(Y))))
            out <- fect(data = data, Y = Y, D = D, X = c("Y_lag_1",X), index = index, nboots = nboots, quantile.CI = quantile.CI,
                        method = "fe", se = 1, parallel = parallel,vartype=vartype)
        }
        else{
            data <- as.data.frame(data %>% group_by(get(index[1])) %>% mutate(Y_lag_1 = lag(get(Y))))
            out <- fect(data = data, Y = Y, D = D, X = c("Y_lag_1",X), index = index,  force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "cfe",  cfe = list(c(index[1],index[2])), se = 1, parallel = parallel,vartype=vartype)
        }
    }
    else{
        if(LDV == 0 & ULT == 0){
            out <- fect(data = data, Y = Y, D = D, X = X, index = index,  force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "cfe", sfe = FE_plus, se = 1, parallel = parallel,vartype=vartype)
        }
        else if(LDV == 0 & ULT == 1){
            out <- fect(data = data, Y = Y, D = D, X = X, index = index,  force = force,
                        nboots = nboots, method = "cfe", sfe = FE_plus, cfe = list(c(index[1],index[2])), se = 1, parallel = parallel,vartype=vartype)
        }
        else if(LDV == 1 & ULT == 0){
            data <- as.data.frame(data %>% group_by(get(index[1])) %>% mutate(Y_lag_1 = lag(get(Y))))
            out <- fect(data = data, Y = Y, D = D, X = c("Y_lag_1",X), index = index,  force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "cfe", sfe = FE_plus, se = 1, parallel = parallel,vartype=vartype)
        }
        else{
            data <- as.data.frame(data %>% group_by(get(index[1])) %>% mutate(Y_lag_1 = lag(get(Y))))
            out <- fect(data = data, Y = Y, D = D, X = c("Y_lag_1",X), index = index,  force = force,quantile.CI = quantile.CI,
                        nboots = nboots, method = "cfe", sfe = FE_plus, cfe = list(c(index[1],index[2])), se = 1, parallel = parallel,vartype=vartype)
        }
    }
    # point estimates
    est <- out$est.avg
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- est[1]
    est.out[1,5] <- est[2]
    est.out[1,6] <- est[3]
    est.out[1,7] <- est[4]
    colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
    est.avg <- est.out

    # dynamic estimates
    est <- out$est.att
    #T; #att; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 5)
    est.out[,1] <- as.numeric(rownames(est))
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,3]
    est.out[,5] <- est[,4]
    colnames(est.out) <- c("T","estimate","se.boot","lb.boot","ub.boot")
    est.out <- as.data.frame(est.out)
    return(list(point = est.avg, dynamic = est.out, out = out))
}


# PanelMatch
pm.coef <- function(data,
                    Y,
                    D,
                    X,
                    index,
                    lag, #lag periods in panelmatch
                    lead, #lead periods in panelmatch
                    match.missing = TRUE){ #whether to match missing values)
    data[,index[1]] <- as.integer(as.factor(data[,index[1]]))
    data[,index[2]] <- as.integer(as.factor(data[,index[2]]))
    data <- data[,c(Y,D,index)]
    PM.results <- PanelMatch(lag=lag, 
                             time.id=index[2], 
                             unit.id = index[1], 
                             treatment = D, 
                             refinement.method = "none", 
                             data = data, 
                             qoi = "att", 
                             lead = c(0:lead), 
                             outcome.var = Y, 
                             match.missing = match.missing)
    

    PM.placebo <- PanelMatch(lag=lag, 
                             time.id=index[2], 
                             unit.id = index[1], 
                             treatment = D, 
                             refinement.method = "none", 
                             data = data, 
                             qoi = "att", 
                             lead = c(0:lead), 
                             outcome.var = Y, 
                             match.missing = match.missing,
                             placebo.test = TRUE)

  # ATT
  PE.results.pool <- PanelEstimate(PM.results, data = data)
  est <- summary(PE.results.pool)$summary
  est.out <- matrix(NA,nrow=1,ncol = 4)
  est.out[1,1] <- est[1,1]
  est.out[1,2] <- est[1,2]
  est.out[1,3] <- est[1,3]
  est.out[1,4] <- est[1,4]
  colnames(est.out) <- c("estimate","se.boot","lb.boot","ub.boot")
  est.avg <- est.out

  # Dynamic ATT
  PE.results <- PanelEstimate(PM.results, data = data)
  cat("Placebo Test...\n")
  PE.results.placebo <- placebo_test(PM.placebo, data = data, plot = F)
  est_lead <- as.vector(PE.results$estimates)
  est_lag <- as.vector(PE.results.placebo$estimates)
  sd_lead <- apply(PE.results$bootstrapped.estimates,2,sd)
  sd_lag <- apply(PE.results.placebo$bootstrapped.estimates,2,sd)
  coef <- c(est_lag, 0, est_lead)
  sd <- c(sd_lag, 0, sd_lead)
  data_toplot <- cbind.data.frame(T=c(-(lag-1):(lead+1)),estimate=coef, se.boot=sd)
  data_toplot$lb.boot <- data_toplot$estimate-1.96*data_toplot$se.boot
  data_toplot$ub.boot <- data_toplot$estimate+1.96*data_toplot$se.boot
  return(list(point = est.avg, dynamic = data_toplot))
}

fect.balance.coef <- function(data,
                              Y,
                              D,
                              X,
                              index,
                              lag,
                              lead,
                              nboots = 200,
                              force = 3,
                              FE_plus = NULL,
                              ULT = 0,
                              parallel = TRUE,
                              quantile.CI = 0,
                              vartype="bootstrap"){
    if(is.null(FE_plus)){
      if(ULT){
        out <- fect(data = data, Y = Y, D = D, X = X, index = index, nboots = nboots, force = force,
                    method = "polynomial", se = 1,parallel=parallel, degree = 1,quantile.CI = quantile.CI,vartype = vartype,
                    balance.period = c(-(lag-1),(lead+1)))  
      }
      else{
        out <- fect(data = data, Y = Y, D = D, X = X, index = index, nboots = nboots,  force = force,
                    method = "fe", se = 1,parallel=parallel,quantile.CI = quantile.CI,vartype = vartype,
                    balance.period = c(-(lag-1),(lead+1)))        
      }

    }
    else{
      if(ULT){
        out <- fect(data = data, Y = Y, D = D, X = X, index = index, nboots = nboots,  force = force,quantile.CI = quantile.CI,
                    se = 1,parallel=parallel,method = "cfe", sfe = FE_plus, cfe = list(c(index[1],index[2])),vartype = vartype,
                    balance.period = c(-(lag-1),(lead+1)))      
      }
      else{
        out <- fect(data = data, Y = Y, D = D, X = X, index = index, nboots = nboots, quantile.CI = quantile.CI,
                    se = 1,parallel=parallel,method = "cfe", sfe = FE_plus, force = force,vartype = vartype,
                    balance.period = c(-(lag-1),(lead+1)))        
      }


    }

    # point estimates
    est <- out$est.balance.avg
    #estimate; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=1,ncol = 4)
    est.out[1,1] <- est[1]
    est.out[1,2] <- est[2]
    est.out[1,3] <- est[3]
    est.out[1,4] <- est[4]
    colnames(est.out) <- c("estimate","se.boot","lb.boot","ub.boot")
    est.avg <- est.out

    # dynamic estimates
    est <- out$est.balance.att
    #T; #att; #se; #lb; #ub; #se.boot; #lb.boot; #ub.boot
    est.out <- matrix(NA,nrow=dim(est)[1],ncol = 5)
    est.out[,1] <- as.numeric(rownames(est))
    est.out[,2] <- est[,1]
    est.out[,3] <- est[,2]
    est.out[,4] <- est[,3]
    est.out[,5] <- est[,4]
    colnames(est.out) <- c("T","estimate","se.boot","lb.boot","ub.boot")
    est.out <- as.data.frame(est.out)
    return(list(point = est.avg, dynamic = est.out, out = out))
}

# Draw the Dynamic Treatment Effects
get_plot <- function(data,ylim,xlim,main=NULL,xlab = NULL,ylab = NULL,color_use = NULL){
  g <- ggplot() + theme_bw()
  g <- g + geom_hline(yintercept = 0,size=1.2,color='gray50')
  g <- g + geom_vline(xintercept = 0.5,size=1,linetype = "dashed",color = 'pink')
  data <- data[which(data$T %in% c(xlim[1]:xlim[2])),]
  
  if(is.null(color_use)){
    color.1 <- 'blue'
    color.2 <- 'black'
  }else{
    color.1 <- color.2 <- color_use
  }


  if("se" %in% colnames(data) & "se.boot" %in% colnames(data)){
    g <- g + geom_pointrange(data=data,aes(x=T-0.15,y=estimate,ymin=lb,ymax=ub),size = 0.3,color = color.1,fatten = 2.5)
    g <- g + geom_pointrange(data=data,aes(x=T+0.15,y=estimate,ymin=lb.boot,ymax=ub.boot),size = 0.3,color = color.2,fatten = 2.5)
  }
  else if("se" %in% colnames(data) & (!"se.boot" %in% colnames(data))){
    g <- g + geom_pointrange(data=data,aes(x=T,y=estimate,ymin=lb,ymax=ub),size = 0.3,color = color.1,fatten = 2.5)
  }
  else if("se.boot" %in% colnames(data) & (!"se" %in% colnames(data))){
    g <- g + geom_pointrange(data=data,aes(x=T,y=estimate,ymin=lb.boot,ymax=ub.boot),size = 0.3,color = color.2,fatten = 2.5)
  }
  g <- g + scale_x_continuous(breaks = c(xlim[1]:xlim[2]))
  g <- g + ylim(ylim)
  g <- g + xlab("Time Relative to Treatment") + ylab("Coefficients and 95% CI")
  if(!is.null(main)){
    g <- g + ggtitle(main) + theme(plot.title = element_text(hjust = 0.5))
  }
  if(!is.null(xlab)){
    g <- g + xlab(xlab)
  }
  if(!is.null(ylab)){
    g <- g + ylab(ylab)
  }
  return(g)
}

# Compare the Point Estimates
point_compare <- function(output_list, name_list, ylim = NULL, xlim = NULL, color_use = NULL){
  if(length(output_list)!=length(name_list)){
    stop("Different Length of List.\n")
  }

  for(k in c(1:length(output_list))){
    if(dim(output_list[[k]])[2]!=7){
      sub_output <- matrix(NA, nrow = 1, ncol = 7)
      colnames(sub_output) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
      sub_check <- output_list[[k]]
      sub_output[1,1] <- sub_check[1,1]
      if("se" %in% colnames(sub_check)){
        sub_output[1,2] <- sub_check[1,2]
        sub_output[1,3] <- sub_check[1,3]
        sub_output[1,4] <- sub_check[1,4]
      }
      if("se.boot" %in% colnames(sub_check)){
        sub_output[1,5] <- sub_check[1,2]
        sub_output[1,6] <- sub_check[1,3]
        sub_output[1,7] <- sub_check[1,4]
      }
      output_list[[k]] <- sub_output
    }
  }

  #index, estimate, lb, ub, lb.boot, ub.boot
  data_toplot <- matrix(NA, nrow = 0, ncol = 7)
  for(output in output_list){
    data_toplot <- rbind(data_toplot, output)
  }
  data_toplot <- as.data.frame(data_toplot)
  data_toplot$index <- c(1:dim(data_toplot)[1])
  data_toplot$name <- name_list
  data_toplot1 <- data_toplot[which(is.na(data_toplot$se)),]
  data_toplot2 <- data_toplot[which(is.na(data_toplot$se.boot)),]
  data_toplot3 <- data_toplot[which((!is.na(data_toplot$se.boot)) & (!is.na(data_toplot$se))),]

  if(is.null(color_use)){
    color.1 <- 'blue'
    color.2 <- 'black'
  }else{
    color.1 <- color.2 <- color_use
  }

  g <- ggplot() + theme_bw()
  g <- g + geom_hline(yintercept = 0,size=1.2,color='gray50')
  g <- g + geom_pointrange(data=data_toplot3,aes(x=index-0.1,y=estimate,ymin=lb,ymax=ub),size = 0.5,color = color.1)
  g <- g + geom_pointrange(data=data_toplot3,aes(x=index+0.1,y=estimate,ymin=lb.boot,ymax=ub.boot),size = 0.5,color = color.2)
  if(dim(data_toplot1)[1]>0){
    g <- g + geom_pointrange(data=data_toplot1,aes(x=index,y=estimate,ymin=lb.boot,ymax=ub.boot),size = 0.5,color = color.2)
  }
  if(dim(data_toplot2)[1]>0){
     g <- g + geom_pointrange(data=data_toplot2,aes(x=index,y=estimate,ymin=lb,ymax=ub),size = 0.5,color = color.1)   
  }

  g <- g + scale_x_continuous(breaks=data_toplot$index,labels=name_list,limits = xlim)
  g <- g + theme(axis.text.x = element_text(size=12, color = 'black'))
  g <- g + ylab("Coefficients and 95% CI")
  g <- g + xlab(NULL)

  if(!is.null(ylim)){
    g <- g + ylim(ylim)
  }


  print(g)
  return(list(g=g,data=data_toplot))
}


jackknifed <- function(x,  ## ols estimates
                       y,
                       alpha = 0.05) { ## sub-sample ols estimates) 
  
  p <- length(x)
  N <- dim(y)[2]  ## sample size
  X <- matrix(rep(c(x), N), p, N) * N
  Y <- X - y * (N - 1)
  Yvar <- apply(Y, 1, var, na.rm = TRUE)
  vn <- N - apply(is.na(y), 1, sum) 
  Ysd <- sqrt(Yvar/vn)  ## jackknife se
  CI.l <- Ysd * qnorm(alpha/2) + c(x)
  CI.u <- Ysd * qnorm(1 - alpha/2) + c(x)
  ## wald test
  P <- NULL
  for (i in 1:p) {
    subz <- pnorm(c(x)[i]/Ysd[i])
    P <- c(P, 2 * min(1 - subz, subz))
  }
  out <- list(se = Ysd, CI.l = CI.l, CI.u = CI.u, P = P)
  return(out)
}

get.didm.results <- function(data,
                             Y,
                             D,
                             X,
                             id,
                             time,
                             cluster=NULL,
                             effects = 5000,
                             placebo = 5000,
                             switchers = "",
                             verbose = TRUE){
  
  if(is.null(cluster)){
    cl <- id
  }else{
    cl <- cluster
  }
  
  if(verbose==TRUE){
   sol.didm <- did_multiplegt_dyn(
      df = data,
      outcome = Y,
      group = id,
      controls = X,
      time = time,
      treatment = D,
      effects = effects, # use maximum post and placebo periods
      placebo = placebo,
      only_never_switchers = F,
      switchers = switchers,
      cluster = cl,
      graph_off = T
    )
  }else{
    suppressMessages(sol.didm <- did_multiplegt_dyn(
      df = data,
      outcome = Y,
      group = id,
      controls = X,
      time = time,
      treatment = D,
      effects = 5000, # use maximum post and placebo periods
      placebo = 5000,
      only_never_switchers = F,
      switchers = switchers,
      cluster = cl,
      graph_off = T
    ))
  }


  if(placebo>0){
    T.post <- dim(sol.didm$results$Effects)[1]
    T.pre <- dim(sol.didm$results$Placebos)[1]
    didm.vis <- rbind(sol.didm$results$Placebos,sol.didm$results$Effects)
    didm.vis <- as.data.frame(didm.vis)
    didm.vis[,'Time'] <- c(c(-1:-(T.pre)),c(1:T.post))    
  }
  else{
    T.post <- dim(sol.didm$results$Effects)[1]
    didm.vis <- rbind(sol.didm$results$Effects)
    didm.vis <- as.data.frame(didm.vis)
    didm.vis[,'Time'] <- c(1:T.post)
  }

  est.out <- matrix(NA,nrow=1,ncol = 7)
  est.out[1,1] <- sol.didm$results$ATE[1]
  est.out[1,2] <- sol.didm$results$ATE[2]
  est.out[1,3] <- sol.didm$results$ATE[3]
  est.out[1,4] <- sol.didm$results$ATE[4]
  colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
  est.avg <- est.out

  est.dynamic <- didm.vis[,c(9,1,2,3,4)]
  colnames(est.dynamic) <- c("T","estimate","se","lb","ub")
  return(list(data = didm.vis,sol = sol.didm, point = est.avg, dynamic = est.dynamic))
}


get.didm.boot.results <- function(data,
                             Y,
                             D,
                             X,
                             id,
                             time,
                             nboots = 200,
                             cluster=NULL,
                             effects = 5000,
                             placebo = 5000,
                             switchers = "",
                             verbose = TRUE){

    sol0 <- get.didm.results(data=data,
                                Y=Y,
                                D=D,
                                X=X,
                                id=id,
                                time=time,
                                cluster=cluster,
                                effects = effects,
                                placebo = placebo,
                                switchers = switchers,
                                verbose = TRUE)
    print("baseline finished")
    myCluster <- makeCluster(31)
    registerDoSNOW(myCluster)
    if(is.null(cluster)){
      cluster <- id
    }
    data <- data[which(!is.na(data[,cluster])),]
    cluster.name <- cluster
    cluster <- data[,cluster.name]
    raw.cluster <- as.numeric(as.factor(cluster))
    level.cluster <- unique(raw.cluster)
    split.id <- split(1:dim(data)[1], raw.cluster)

    pb <- txtProgressBar(max = nboots, style = 3)
    progress <- function(nn) setTxtProgressBar(pb, nn)
    opts <- list(progress = progress)


    bootout <- foreach(i=1:nboots, .options.snow = opts,
                       .combine = cbind, 
                       .packages = "DIDmultiplegtDYN", 
                       .export = 'get.didm.results') %dopar% {
      boot.id <- c()
      new.id <- c()
      level.id <- sample(level.cluster, length(level.cluster), replace = TRUE)
      for (j in 1:length(level.id)) {
          boot.id <- c(boot.id, split.id[[as.character(level.id[j])]])
          new.id <- c(new.id, rep(j,length(split.id[[as.character(level.id[j])]])))
      }
      s <- as.data.frame(data[boot.id,]) 
      s[,'new.id'] <- new.id
      sol <- try(get.didm.results(data = s,
                                Y=Y,
                                D=D,
                                X=X,
                                id='new.id',
                                time=time,
                                cluster='new.id',
                                effects = effects,
                                placebo = placebo,
                                switchers = switchers),silent = TRUE)
      if('try-error' %in% class(sol)){
        return(NA)
      }
      else{
        return(sol$point[1])
      }
    }
    stopCluster(myCluster)
    
    est.out <- matrix(NA,nrow=1,ncol = 7)
    est.out[1,1] <- sol0$point[1]
    est.out[1,2] <- sol0$point[2]
    est.out[1,3] <- sol0$point[3]
    est.out[1,4] <- sol0$point[4]
    est.out[1,5] <- sd(bootout,na.rm = TRUE)
    est.out[1,6] <- quantile(bootout,0.025,na.rm = TRUE)
    est.out[1,7] <- quantile(bootout,0.975,na.rm = TRUE)
    colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")

    return(list(point = est.out))

}