library(ggplot2)
library(fmsb)
library(RColorBrewer)
library(scales)
library(grid)



###################################################################
data.read.raw=function()
{

  g1.dat=read.csv(file="group1_rating.csv", header=T)
  g2.dat=read.csv(file="group2_rating.csv", header=T)
  g3.dat=read.csv(file="group3_rating.csv", header=T)
  
  
  res=list(g1.dat=g1.dat, g2.dat=g2.dat, g3.dat=g3.dat)
   
  return(res)
  
}

######################################################################
data.clean=function(obj)
{
   g1.dat=obj$g1.dat
   g2.dat=obj$g2.dat
   g3.dat=obj$g3.dat
   
   #################################
   g1a.dat=tmp.group.mean.fun(dat=g1.dat, col.ids=c("C1_1", "C1_2", "C1_3", "C1_4", "C1_5"), fun="mean")
   g1sd.dat=tmp.group.mean.fun(dat=g1.dat, col.ids=c("C1_1", "C1_2", "C1_3", "C1_4", "C1_5"), fun="sd")   

   g2a.dat=tmp.group.mean.fun(dat=g2.dat, col.ids=c("C2_1", "C2_2"), fun="mean")
   g2sd.dat=tmp.group.mean.fun(dat=g2.dat, col.ids=c("C2_1", "C2_2"), fun="sd")    
      
   g3a.dat=tmp.group.mean.fun(dat=g3.dat, col.ids=c("C3_1", "C3_2", "C3_3"), fun="mean")
   g3sd.dat=tmp.group.mean.fun(dat=g3.dat, col.ids=c("C3_1", "C3_2", "C3_3"), fun="sd")    

   #################################
   g1a.dat=data.frame(g1a.dat, C1=rowSums(g1a.dat[, c("C1_1", "C1_2", "C1_3", "C1_4", "C1_5")]))
   g2a.dat=data.frame(g2a.dat, C2=rowSums(g2a.dat[, c("C2_1", "C2_2")]))
   g3a.dat=data.frame(g3a.dat, C3=rowSums(g3a.dat[, c("C3_1", "C3_2", "C3_3")]))
   
   
   g1a.dat=g1a.dat[order(g1a.dat[, "ID"], g1a.dat[, "Model"]),]
   g2a.dat=g2a.dat[order(g2a.dat[, "ID"], g2a.dat[, "Model"]),]
   g3a.dat=g3a.dat[order(g3a.dat[, "ID"], g3a.dat[, "Model"]),]
   
   ga.dat=data.frame(g1a.dat[,1:2], Score=g1a.dat[,"C1"]+g2a.dat[,"C2"]+g3a.dat[,"C3"])
   
   
   ############################
   g.uni.dat=tmp.to.univariate(dat1=g1.dat, dat2=g2.dat, dat3=g3.dat)
   g1.uni.dat=tmp.uni.subset(dat=g.uni.dat, gg.name="C1", col.ids=c("C1_1", "C1_2", "C1_3", "C1_4", "C1_5"))
   g2.uni.dat=tmp.uni.subset(dat=g.uni.dat, gg.name="C2", col.ids=c("C2_1", "C2_2"))   
   g3.uni.dat=tmp.uni.subset(dat=g.uni.dat, gg.name="C3", col.ids=c("C3_1", "C3_2", "C3_3"))   
   
   #############################
   
   
   crt.names=c("Data/model Structure", "Data/variable Correctness", "Model and Output", "Readability and Structure", "Code Conciseness", "Variable/dataset Error", "Other Error/warning", "Output Correctness", "Relevance/conciseness", "Output Redundancy")
   
   gg.crt.names=c("Code Quality", "Code Executability", "Output Quality")
   
   llm.names=c("GPT-3.5", "GPT-4.0", "Llama-3.1 70B")
   
    
   
   res=list(g1.dat=g1.dat, g2.dat=g2.dat, g3.dat=g3.dat, g1a.dat=g1a.dat, g2a.dat=g2a.dat, g3a.dat=g3a.dat, g1sd.dat=g1sd.dat, g2sd.dat=g2sd.dat, g3sd.dat=g3sd.dat, ga.dat=ga.dat, g.uni.dat=g.uni.dat, g1.uni.dat=g1.uni.dat, g2.uni.dat=g2.uni.dat, g3.uni.dat=g3.uni.dat, crt.names=crt.names, gg.crt.names=gg.crt.names, llm.names=llm.names)

   return(res)
   
}
######################################################################
tmp.group.mean.fun=function(dat, col.ids, fun)
{
   tmp1<- aggregate(x=dat[, col.ids[1]], by = list(ID=dat[,"ID"], Model=dat[,"Model"]),FUN = mean)
   
   res=matrix(0, nrow=nrow(tmp1), ncol=length(col.ids))
   
   for(i in 1:(length(col.ids)))
   {
   
     if(fun=="mean")
     {
       xtmp<- aggregate(x=dat[, col.ids[i]], by = list(ID=dat[,"ID"], Model=dat[,"Model"]),FUN = mean)
     }

     if(fun=="sd")
     {
       xtmp<- aggregate(x=dat[, col.ids[i]], by = list(ID=dat[,"ID"], Model=dat[,"Model"]),FUN = sd)
     }
     
     res[,i]=xtmp[,3]  
        
   }
   
   res=cbind(tmp1[,1:2], res)
   colnames(res)=c(c("ID", "Model"), col.ids)
   res=as.data.frame(res)
   res=res[order(res[,"ID"], res[,"Model"]),]
   return(res)
   
}
######################################################################
tmp.to.univariate=function(dat1, dat2, dat3)
{
  col.ids=c("C1_1", "C1_2", "C1_3", "C1_4", "C1_5")
  
  res=NULL
  
  for(i in 1:(length(col.ids)))
  {
     xdat=data.frame(dat1[,1:3], Criterion=col.ids[i], Score=dat1[, col.ids[i]])
     res=rbind(res, xdat)
  
  }
  
  
  col.ids=c("C2_1", "C2_2")
  
  for(i in 1:(length(col.ids)))
  {
     xdat=data.frame(dat2[,1:3], Criterion=col.ids[i], Score=dat2[, col.ids[i]])
     res=rbind(res, xdat)
  
  }
    
  col.ids=c("C3_1", "C3_2", "C3_3")

  for(i in 1:(length(col.ids)))
  {
     xdat=data.frame(dat3[,1:3], Criterion=col.ids[i], Score=dat3[, col.ids[i]])
     res=rbind(res, xdat)
  
  }  
    
  rownames(res)=NULL
  res=as.data.frame(res)
  return(res)
  
}
######################################################################
tmp.uni.subset=function(dat, gg.name, col.ids)
{
  tdat=dat[dat[,"Criterion"] %in% col.ids, ]

  res<- aggregate(x=tdat[, "Score"], by = list(ID=tdat[,"ID"], Model=tdat[,"Model"], Rater=tdat[,"Rater"]),FUN = sum)
  
  colnames(res)=c("ID", "Model", "Rater", gg.name)
  
  res=res[order(res[,"ID"], res[, "Model"], res[, "Rater"]), ]
  
  rownames(res)=NULL
  
  return(res) 
  
}

######################################################################
total.err.bar.plot=function(dat)
{
  cat("Total scores. \n")
  print(mean(dat[,"Score"])/10)
  print(sd(dat[,"Score"])/10)

  means=tapply(dat[,"Score"], dat[, "Model"], "mean")
  sds=tapply(dat[,"Score"], dat[, "Model"], "sd")
  llm=names(means)
  
  llm[llm=="GPT35"]="GPT-3.5"
  llm[llm=="GPT4"]="GPT-4.0"
  llm[llm=="Llama"]="Llama-3.1 70B"    
  
  
  means=means/10
  sds=sds/10
  
  pdat=data.frame(means=round(means, 3), sds=round(sds, 3), llm=llm)
  

  
  ggplot(pdat, aes(x = llm, y=means, fill = factor(llm))) + 
  geom_col(alpha=0.5) +
  geom_errorbar(aes(ymin = means - sds, ymax = means + sds), width =.2) + 
  geom_label(aes(label = paste(means, "\ub1", sds)), nudge_y = 5/10, size = 5,
             label.size = 0, label.r = unit(0, "pt"), fill = "#ebebeb") +
  geom_point(size = 3)+theme(axis.text=element_text(size=16), axis.title=element_text(size=16), legend.text=element_text(size=16), legend.title=element_text(size=16), legend.position = "none")+labs(x = "LLM", y = "Total Rating Score (Rescaled to 5)")
  
}
#####################################################################
two.group.bar.err.plot=function(dat)
{
  g1a.dat=dat$g1a.dat
  g2a.dat=dat$g2a.dat
  g3a.dat=dat$g3a.dat

  C1=tapply(g1a.dat[,"C1"], g1a.dat[, "Model"], "mean")
  C2=tapply(g2a.dat[,"C2"], g2a.dat[, "Model"], "mean")
  C3=tapply(g3a.dat[,"C3"], g3a.dat[, "Model"], "mean")

  s1=tapply(g1a.dat[,"C1"], g1a.dat[, "Model"], "sd")
  s2=tapply(g2a.dat[,"C2"], g2a.dat[, "Model"], "sd")
  s3=tapply(g3a.dat[,"C3"], g3a.dat[, "Model"], "sd")

  C1=round(C1/25*5, 2)
  C2=round(C2/10*5, 2)
  C3=round(C3/15*5, 2)  

  s1=round(s1/25*5, 2)
  s2=round(s2/10*5, 2)
  s3=round(s3/15*5, 2)  




  gg.crt.names=dat$gg.crt.names
  
  print(gg.crt.names)
  
  data=rbind(data.frame(gg="C1", model=names(C1), means=C1, sds=s1), data.frame(gg="C2", model=names(C2), means=C2, sds=s2), data.frame(gg="C3", model=names(C3), means=C3, sds=s3))
  
  rownames(data)=NULL
  



  data[data[,"model"]=="GPT35", "model"]="GPT-3.5"
  data[data[,"model"]=="GPT4", "model"]="GPT-4.0"
  data[data[,"model"]=="Llama", "model"]="Llama-3.1 70B"
  


g1 <- ggplot(data = data, aes(x = interaction(model, gg), y = means, fill = factor(model))) +
  geom_col(alpha=0.5) +
  coord_cartesian(ylim = c(0, 26.25/25*5))+
  geom_errorbar(aes(ymin = means - sds, ymax = means + sds), width =.15) + 
  geom_label(aes(label = paste(means, "\ub1", sds)), nudge_y = 2.5/25*5, size = 4,
             label.size = 0, label.r = unit(0, "pt"), fill = "#ebebeb") +
  geom_point(size = 2)+
  annotate("text", x = 1:9, y = - 3/25*5,
           label = rep(c("GPT-3.5", "GPT-4.0","Llama-3.1 70B"), 3), size=5) +
  annotate("text", c(2, 5, 8), y = -4.5/25*5, label = c("Code Quality (Rescaled to 5)", "Code Executability (Rescaled to 5)", "Output Quality (Rescaled to 5)"), size=5) + theme(axis.text=element_text(size=16), axis.title=element_text(size=16), legend.text=element_text(size=16), legend.title=element_text(size=16), legend.position = "none")+theme(plot.margin = unit(c(1, 1, 4, 1), "lines"), axis.title.x = element_blank(), axis.text.x = element_blank())+labs(y = "Rating Score")


g2 <- ggplot_gtable(ggplot_build(g1))
g2$layout$clip[g2$layout$name == "panel"] <- "off"
grid.draw(g2) 
}

#####################################################################
total.hist.plot=function(dat)
{
  dat[,"Score"]=dat[,"Score"]/10
  
  dat[dat[,"Model"]=="GPT35", "Model"]="GPT-3.5"
  dat[dat[,"Model"]=="GPT4", "Model"]="GPT-4.0"
  dat[dat[,"Model"]=="Llama", "Model"]="Llama-3.1 70B" 

  
  p<-ggplot(dat, aes(x=Score, fill=Model, color=Model)) + geom_histogram(position="identity", alpha=0.5, binwidth=2/10)+facet_grid(Model ~ .)+theme(axis.text=element_text(size=16), axis.title=element_text(size=16), legend.text=element_text(size=16), legend.title=element_text(size=16), legend.position = "none", strip.text.y = element_text(size = 16))+labs(x = "Total Rating Score (Rescaled to 5)", y = "Counts")
  
  p
  
}  
######################################################################


################################################################################
ind.hist.plot=function(dat, yvar="C1", bw=1, my.xlab="Rating Score (Out of 30)", my.title="Code Quality", ss=1)
{
  
  dat1=data.frame(Model=dat[, c("Model")], Score=dat[,yvar]/ss)
  
  
  dat1[dat1[,"Model"]=="GPT35", "Model"]="GPT-3.5"
  dat1[dat1[,"Model"]=="GPT4", "Model"]="GPT-4.0"
  dat1[dat1[,"Model"]=="Llama", "Model"]="Llama-3.1 70B"
  
  p<-ggplot(dat1, aes(x=Score, fill=Model, color=Model)) + geom_histogram(position="identity", alpha=0.5, binwidth=bw)+facet_grid(Model ~ .)+theme(axis.text=element_text(size=16), axis.title=element_text(size=16), legend.text=element_text(size=16), legend.title=element_text(size=16), legend.position = "none", strip.text.y = element_text(size = 16))+labs(x = my.xlab, y = "Counts", title=my.title)+theme(plot.title = element_text(hjust = 0.5), title =element_text(size=16))
  
  p
  
}
#####################################################################
ind.crt.mean.std.cmpt=function(dat, type="mean")
{
  g1a.dat=dat$g1a.dat
  g2a.dat=dat$g2a.dat
  g3a.dat=dat$g3a.dat

  res=matrix(0, nrow=3, ncol=10)

  if(type=="mean")
  {
   for(i in 1:5)
   {
    print(colnames(g1a.dat)[i+2])
    res[,i]=tapply(g1a.dat[,i+2], g1a.dat[, "Model"], "mean")
    
   }

   for(i in 6:7)
   {
    res[,i]=tapply(g2a.dat[,i-3], g2a.dat[, "Model"], "mean")
    print(colnames(g2a.dat)[i-3])
   }

   for(i in 8:10)
   {
    tmp=tapply(g3a.dat[,i-5], g3a.dat[, "Model"], "mean")
    res[,i]=tmp
    print(colnames(g3a.dat)[i-5])
   }

   xx=paste0("Q", 1:10, ": ")
   colnames(res) <- paste0(xx, dat$crt.names)
   rownames(res) <- names(tmp)
   
   res <- as.data.frame(res)
   res=cbind(Model=rownames(res), res)

   res[,"Model"]=c("GPT-3.5", "GPT-4.0", "Llama-3.1 70B")
   print(res)
   
   
   write.csv(res, file="ind_mean.csv", row.names=F)
  }

  if(type=="sd")
  {
   for(i in 1:5)
   {
    print(colnames(g1a.dat)[i+2])
    res[,i]=tapply(g1a.dat[,i+2], g1a.dat[, "Model"], "sd")
    
   }

   for(i in 6:7)
   {
    res[,i]=tapply(g2a.dat[,i-3], g2a.dat[, "Model"], "sd")
    print(colnames(g2a.dat)[i-3])
   }

   for(i in 8:10)
   {
    tmp=tapply(g3a.dat[,i-5], g3a.dat[, "Model"], "sd")
    res[,i]=tmp
    print(colnames(g3a.dat)[i-5])
   }

   xx=paste0("Q", 1:10, ": ")
   colnames(res) <- paste0(xx, dat$crt.names)
   rownames(res) <- names(tmp)
   
   res <- as.data.frame(res)
   res=cbind(Model=rownames(res), res)

   res[,"Model"]=c("GPT-3.5", "GPT-4.0", "Llama-3.1 70B")
   print(res)

   write.csv(res, file="ind_sd.csv", row.names=F)
  }   
   


}



################################################################################
group.mean.summary=function(dat)
{
  g1a.dat=dat$g1a.dat
  g2a.dat=dat$g2a.dat
  g3a.dat=dat$g3a.dat

  cat("Total score out of 25, 10, 15 for each group.\n")
  print(c(mean(g1a.dat[,"C1"]), mean(g1a.dat[,"C1"])/25*100, sd(g1a.dat[,"C1"])))
  print(c(mean(g2a.dat[,"C2"]), mean(g2a.dat[,"C2"])/10*100, sd(g2a.dat[,"C2"])))
  print(c(mean(g3a.dat[,"C3"]), mean(g3a.dat[,"C3"])/15*100, sd(g3a.dat[,"C3"])))

  cat("Rescaled to 5.\n")
  print(c(mean(g1a.dat[,"C1"]/5), mean(g1a.dat[,"C1"])/25*100, sd(g1a.dat[,"C1"]/5)))
  print(c(mean(g2a.dat[,"C2"]/2), mean(g2a.dat[,"C2"])/10*100, sd(g2a.dat[,"C2"]/2)))
  print(c(mean(g3a.dat[,"C3"]/3), mean(g3a.dat[,"C3"])/15*100, sd(g3a.dat[,"C3"]/3)))


}
################################################################################

save.individual.scores=function(dat, filename)
{
   write.csv(dat, file=filename, row.names=F)

}

################################################################################
save.criterion.scores=function(dat, filename)
{
  tdat=aggregate(Score~ID+Model+Criterion, data = dat$g.uni.dat, FUN = mean)
   
  write.csv(tdat, file=filename, row.names=F)

}


############################################################################
criterion.lmm.fit.all=function(dat)
{
   crit.names=unique(dat[,"Criterion"])
   
   fit.obj=vector("list", length(crit.names))
   
   overall.conv.status=TRUE
   
   for(i in 1:(length(crit.names)))
   {
     crit.name=crit.names[i]
     tdat=dat[dat[, "Criterion"]==crit.name, c("ID", "Model", "Score")]
     tfit <- suppressMessages(lmer(Score ~ Model + (1 | ID), data = tdat))
     conv.status=is.null(tfit@optinfo$conv$lme4$messages)
     
     if(!conv.status)
     {
       overall.conv.status=FALSE
     }
     
     fit.obj[[i]]=list(crit.name=crit.name, tfit=tfit, tdat=tdat, conv.status=conv.status)  
     
   }
   
   res=list(crit.names=crit.names, fit.obj=fit.obj, overall.conv.status=overall.conv.status)

   return(res)
}

################################################################################
criterion.lmm.est.extract.all=function(obj)
{
  crit.names=obj$crit.names
  fit.obj=obj$fit.obj
  
  est.obj=vector("list", length(crit.names))

  for(i in 1:(length(crit.names)))
  {
    tfit=fit.obj[[i]]$tfit   
    re_task  <- ranef(tfit)$ID[[1]]    
    task_eff  <- as.numeric(re_task)
    var_task  <- as.numeric(VarCorr(tfit)$ID[1])
    var_eps   <- sigma(tfit)^2
    task_eff_adj  <- sqrt(var_task/mean(task_eff^2))*task_eff
    eps     <- resid(tfit)
    eps_adj <- sqrt(var_eps/mean(eps^2))*eps
    betas <- fixef(tfit)
    
    Xmat <- getME(tfit, "X")
    Zmat <- getME(tfit, "Z")
      
    tmp <- list(task_eff = task_eff, var_task = var_task, var_eps = var_eps, task_eff_adj = task_eff_adj, eps = eps, eps_adj = eps_adj, betas = betas, Xmat=Xmat, Zmat=Zmat) 
   
    est.obj[[i]]=tmp
 }


 res=list(crit.names=crit.names, est.obj=est.obj, overall.conv.status=obj$overall.conv.status) 
 
 return(res)
  
}
################################################################################
criterion.lmm.boot.data.gen=function(f.obj, e.obj)
{
  crit.names=f.obj$crit.names
  fit.obj=f.obj$fit.obj
  est.obj=e.obj$est.obj
  
  mm=length(crit.names)
  
  res=NULL
  
  for(i in 1:mm)
  {
    crit.name=crit.names[i]
    tdat=fit.obj[[i]]$tdat
    t.obj=est.obj[[i]]

    task_eff_adj <- t.obj$task_eff_adj
    eps_adj      <- t.obj$eps_adj
    betas        <- t.obj$betas
    Xmat         <- t.obj$Xmat
    Zmat         <- t.obj$Zmat
    
    task_star  <- sample(task_eff_adj,  length(task_eff_adj), replace = TRUE)
    eps_star   <- sample(eps_adj, length(eps_adj), replace = TRUE)  
    y_star <- Xmat %*% betas + Zmat%*%task_star + eps_star
    y_star=as.vector(y_star)
    
    

    tdat[,"Score"]=y_star
    tdat=cbind(tdat, Criterion=crit.name)
  
    res=rbind(res, tdat)
  }
  
  row.names(res)=NULL
  res=as.data.frame=(res)
  
  res=res[,c("ID", "Model", "Criterion", "Score")]
  
  res$Model <- factor(res$Model, levels = c("GPT35", "GPT4", "Llama"))
  res$ID <- factor(res$ID)
  

  
  return(res)
  
}
################################################################################
criterion.lmm.boot.single.run=function(f.obj, e.obj)
{
  t.crit.dat=criterion.lmm.boot.data.gen(f.obj=f.obj, e.obj=e.obj)
  
  res<-criterion.lmm.fit.all(dat=t.crit.dat)
  
  return(res)
}
################################################################################
# This function uses the fixed three-model, three-group comparison in the paper.
criterion.lmm.stats.cmpt=function(obj)
{  
  crit.names=obj$crit.names
  kk=length(crit.names)
  
  est.obj=obj$est.obj 
  
  Cmat=matrix(c(0, 1, 0, 0, 0, 1, 0, -1, 1), nrow=3, byrow=T)
  tmp1=c("M2vsM1", "M3vsM1", "M3vsM2")
  cc.names=paste0(rep(crit.names, rep(length(tmp1), kk)), ":", rep(tmp1, kk))

  tmp2=c("Group1", "Group2", "Group3")
  gg.names=paste0(rep(tmp2, rep(length(tmp1), length(tmp2))), ":", rep(tmp1, length(tmp2)))

  tot.names=paste0("Total:", tmp1)
  
  cc.est=double(length(cc.names))
  names(cc.est)=cc.names
  
  gg.est=double(length(gg.names))
  names(gg.est)=gg.names
  
  tot.est=double(length(tot.names))
  names(tot.est)=tot.names

  task.var.est=double(kk)
  names(task.var.est)=crit.names
  eps.var.est=double(kk)
  names(eps.var.est)=crit.names  

  for(i in 1:kk)
  {
    t.obj=est.obj[[i]]
    betas=t.obj$betas
    
    xtmp=Cmat%*%betas
    cc.est[((i-1)*length(tmp1)+1):(i*length(tmp1))]=as.vector(xtmp)
    
    task.var.est[i]=t.obj$var_task
    eps.var.est[i]=t.obj$var_eps

  }

  tmp.mat=matrix(cc.est, nrow=kk, byrow=T)

  gg.est[1:3]=colMeans(tmp.mat[1:5,])
  gg.est[4:6]=colMeans(tmp.mat[6:7,])
  gg.est[7:9]=colMeans(tmp.mat[8:10,])
  
  tot.est=colMeans(tmp.mat)
  names(tot.est)=tot.names

  res=list(cc.est=cc.est, gg.est=gg.est, tot.est=tot.est, task.var.est=task.var.est, eps.var.est=eps.var.est, overall.conv.status=obj$overall.conv.status)

  return(res)
  
}
################################################################################
criterion.lmm.boot.multiple.run=function(obj, B, B.sd=0)
{
  cat("boot started \n")
  t.est.all<-criterion.lmm.est.extract.all(obj=obj)
  t.stats.all=criterion.lmm.stats.cmpt(obj=t.est.all)
  
  cc.est=t.stats.all$cc.est
  gg.est=t.stats.all$gg.est
  tot.est=t.stats.all$tot.est
  task.var.est=t.stats.all$task.var.est
  eps.var.est=t.stats.all$eps.var.est
  
  
  cc.est.mat <- matrix(NA, nrow = length(cc.est), ncol = B)
  gg.est.mat <- matrix(NA, nrow = length(gg.est), ncol = B)
  tot.est.mat <- matrix(NA, nrow = length(tot.est), ncol = B)
  task.var.est.mat <- matrix(NA, nrow = length(task.var.est), ncol = B)
  eps.var.est.mat <- matrix(NA, nrow = length(eps.var.est), ncol = B)
  overall.conv.status.vec <- double(B)


  cc.sd.mat <- matrix(NA, nrow = length(cc.est), ncol = B)
  gg.sd.mat <- matrix(NA, nrow = length(gg.est), ncol = B)
  tot.sd.mat <- matrix(NA, nrow = length(tot.est), ncol = B)
  task.var.sd.mat <- matrix(NA, nrow = length(task.var.est), ncol = B)
  eps.var.sd.mat <- matrix(NA, nrow = length(eps.var.est), ncol = B)


  cc.stud.mat <- matrix(NA, nrow = length(cc.est), ncol = B)
  gg.stud.mat <- matrix(NA, nrow = length(gg.est), ncol = B)
  tot.stud.mat <- matrix(NA, nrow = length(tot.est), ncol = B)
  task.var.stud.mat <- matrix(NA, nrow = length(task.var.est), ncol = B)
  eps.var.stud.mat <- matrix(NA, nrow = length(eps.var.est), ncol = B)


  for(i in 1:B)
  {
    obj.star=criterion.lmm.boot.single.run(f.obj=obj, e.obj=t.est.all)
    t.est.all.star<-criterion.lmm.est.extract.all(obj=obj.star)
    t.stats.all.star=criterion.lmm.stats.cmpt(obj=t.est.all.star)    

    cc.est.mat[, i] <- t.stats.all.star$cc.est
    gg.est.mat[, i] <- t.stats.all.star$gg.est
    tot.est.mat[, i] <- t.stats.all.star$tot.est
    task.var.est.mat[, i] <- t.stats.all.star$task.var.est
    eps.var.est.mat[, i] <- t.stats.all.star$eps.var.est
    overall.conv.status.vec[i] <- t.stats.all.star$overall.conv.status

    
    cat("i=", i, "\n")
    if(overall.conv.status.vec[i]==1)
    {
      tmp.sd.obj=criterion.lmm.boot.sd(obj=obj.star, B=B.sd)
    
      s.idx=(tmp.sd.obj$overall.conv.status.vec==1)
              
      cc.sd.mat[, i] <- apply(tmp.sd.obj$cc.est.mat[, s.idx], 1, sd)
      gg.sd.mat[, i] <- apply(tmp.sd.obj$gg.est.mat[, s.idx], 1, sd)
      tot.sd.mat[, i] <- apply(tmp.sd.obj$tot.est.mat[, s.idx], 1, sd)
      task.var.sd.mat[, i] <- apply(tmp.sd.obj$task.var.est.mat[, s.idx], 1, sd)
      eps.var.sd.mat[, i] <- apply(tmp.sd.obj$eps.var.est.mat[, s.idx], 1, sd)       
    }else{
         } 
     
  }
  
  idx=(overall.conv.status.vec==1)
  
    
  cc.stud.mat <- sweep(cc.est.mat[, idx], 1, cc.est, "-") / cc.sd.mat[, idx]
  gg.stud.mat <- sweep(gg.est.mat[, idx], 1, gg.est, "-") / gg.sd.mat[, idx]
  tot.stud.mat <- sweep(tot.est.mat[, idx], 1, tot.est, "-") / tot.sd.mat[, idx]
  task.var.stud.mat <- sweep(task.var.est.mat[, idx], 1, task.var.est, "-") / task.var.sd.mat[, idx]
  eps.var.stud.mat <- sweep(eps.var.est.mat[, idx], 1, eps.var.est, "-") / eps.var.sd.mat[, idx]

  sd.obj=list(cc.sd.mat = cc.sd.mat[,idx], gg.sd.mat = gg.sd.mat[,idx], tot.sd.mat = tot.sd.mat[,idx], task.var.sd.mat = task.var.sd.mat[,idx], eps.var.sd.mat = eps.var.sd.mat[,idx])

  stud.obj <- list(cc.stud.mat = cc.stud.mat, gg.stud.mat = gg.stud.mat, tot.stud.mat = tot.stud.mat, task.var.stud.mat = task.var.stud.mat, eps.var.stud.mat = eps.var.stud.mat)
  
  
  res=list(t.stats.all=t.stats.all, cc.est.mat = cc.est.mat[,idx], gg.est.mat = gg.est.mat[,idx], tot.est.mat = tot.est.mat[,idx], task.var.est.mat = task.var.est.mat[,idx], eps.var.est.mat = eps.var.est.mat[,idx], sd.obj=sd.obj, stud.obj=stud.obj)
  
  return(res)

}
################################################################################
criterion.lmm.boot.sd=function(obj, B)
{
  t.est.all<-criterion.lmm.est.extract.all(obj=obj)
  t.stats.all=criterion.lmm.stats.cmpt(obj=t.est.all)
  
  cc.est=t.stats.all$cc.est
  gg.est=t.stats.all$gg.est
  tot.est=t.stats.all$tot.est
  task.var.est=t.stats.all$task.var.est
  eps.var.est=t.stats.all$eps.var.est
  
  
  cc.est.mat <- matrix(NA, nrow = length(cc.est), ncol = B)
  gg.est.mat <- matrix(NA, nrow = length(gg.est), ncol = B)
  tot.est.mat <- matrix(NA, nrow = length(tot.est), ncol = B)
  task.var.est.mat <- matrix(NA, nrow = length(task.var.est), ncol = B)
  eps.var.est.mat <- matrix(NA, nrow = length(eps.var.est), ncol = B)
  overall.conv.status.vec <- double(B)

  for(i in 1:B)
  { 
    
    obj.star=criterion.lmm.boot.single.run(f.obj=obj, e.obj=t.est.all)
    t.est.all.star<-criterion.lmm.est.extract.all(obj=obj.star)
    t.stats.all.star=criterion.lmm.stats.cmpt(obj=t.est.all.star)    

    cc.est.mat[, i] <- t.stats.all.star$cc.est
    gg.est.mat[, i] <- t.stats.all.star$gg.est
    tot.est.mat[, i] <- t.stats.all.star$tot.est
    task.var.est.mat[, i] <- t.stats.all.star$task.var.est
    eps.var.est.mat[, i] <- t.stats.all.star$eps.var.est
    overall.conv.status.vec[i] <- t.stats.all.star$overall.conv.status

  }
  
  
  res=list(cc.est.mat = cc.est.mat, gg.est.mat = gg.est.mat, tot.est.mat = tot.est.mat, task.var.est.mat = task.var.est.mat, eps.var.est.mat = eps.var.est.mat, overall.conv.status.vec = overall.conv.status.vec)
  
  return(res)

}
################################################################################
criterion.lmm.boot.result.compute=function(obj)
{
   t.stats.all<-obj$t.stats.all
   
   cc.est.mat<-obj$cc.est.mat
   gg.est.mat<-obj$gg.est.mat
   tot.est.mat<-obj$tot.est.mat
   
   task.var.est.mat<-obj$task.var.est.mat
   eps.var.est.mat<-obj$eps.var.est.mat
   stud.obj<-obj$stud.obj


   cc.est<-t.stats.all$cc.est
   gg.est<-t.stats.all$gg.est
   tot.est<-t.stats.all$tot.est
   
   task.var.est<-t.stats.all$task.var.est
   eps.var.est<-t.stats.all$eps.var.est

   #####
   cc.stud.mat=stud.obj$cc.stud.mat
   gg.stud.mat=stud.obj$gg.stud.mat
   tot.stud.mat=stud.obj$tot.stud.mat
      
   cc.ci.pvalue=boot.ci.pvalue.cmpt(est=cc.est, est.mat=cc.est.mat, stud.mat=cc.stud.mat)
   gg.ci.pvalue=boot.ci.pvalue.cmpt(est=gg.est, est.mat=gg.est.mat, stud.mat=gg.stud.mat)
   tot.ci.pvalue=boot.ci.pvalue.cmpt(est=tot.est, est.mat=tot.est.mat, stud.mat=tot.stud.mat)
   
   ####
   tmp1=RSW.test(tval=abs(cc.ci.pvalue[,"tval"]), tval.star=abs(cc.stud.mat))
   cc.ci.pvalue=data.frame(cc.ci.pvalue, BH=BH.test(p=cc.ci.pvalue[,"pval"]), BY=BY.test(p=cc.ci.pvalue[,"pval"]), RSW=tmp1$reject)
   
   tmp2=RSW.test(tval=abs(gg.ci.pvalue[,"tval"]),tval.star=abs(gg.stud.mat))
   gg.ci.pvalue=data.frame(gg.ci.pvalue, BH=BH.test(p=gg.ci.pvalue[,"pval"]), BY=BY.test(p=gg.ci.pvalue[,"pval"]), RSW=tmp2$reject)
   
   tmp3=RSW.test(tval=abs(tot.ci.pvalue[,"tval"]),tval.star=abs(tot.stud.mat))
   tot.ci.pvalue=data.frame(tot.ci.pvalue, BH=BH.test(p=tot.ci.pvalue[,"pval"]), BY=BY.test(p=tot.ci.pvalue[,"pval"]), RSW=tmp3$reject) 
 
   ###
   task.var.ci=boot.var.ci.cmpt(est=task.var.est, est.mat=task.var.est.mat)
   eps.var.ci=boot.var.ci.cmpt(est=eps.var.est, est.mat=eps.var.est.mat)
   
         
   res<-list(cc.ci.pvalue=cc.ci.pvalue,gg.ci.pvalue=gg.ci.pvalue,tot.ci.pvalue=tot.ci.pvalue,task.var.ci=task.var.ci,eps.var.ci=eps.var.ci)
   
   return(res)

}
################################################################################
boot.ci.pvalue.cmpt=function(est, est.mat, stud.mat)
{
   est.sd=apply(est.mat, 1, sd)
   
   est.tval=est/est.sd
   
   tmp.quant.fun=function(x)
   {
     quantile(x, c(0.025, 0.975))
   }

   tmp.pval.fun=function(x)
   {
     tt=x[1]
     xx=x[-1]
     
     mean(xx>=abs(tt))+mean(xx<=(-abs(tt)))
   }

   ci.cval=apply(stud.mat, 1, tmp.quant.fun) 
   
   ci.lower=est+est.sd*ci.cval[1,]
   ci.upper=est+est.sd*ci.cval[2,]   

   pval=apply(cbind(est.tval, stud.mat), 1, tmp.pval.fun)    
   
   res=data.frame(names(est), est, est.sd, ci.lower, ci.upper, pval, est.tval)
   row.names(res)=NULL
   colnames(res)=c("para", "est", "std.err", "lower", "upper", "pval", "tval")
   
   return(res)
   
}
################################################################################
boot.var.ci.cmpt=function(est, est.mat)
{
   est.sd=apply(est.mat, 1, sd)
   
   tmp.quant.fun=function(x)
   {
     quantile(x, c(0.025, 0.975))
   }

   ci.mat=apply(est.mat, 1, tmp.quant.fun)   
   
   res=data.frame(names(est), est, est.sd, ci.lower=ci.mat[1,], ci.upper=ci.mat[2,])
   row.names(res)=NULL
   colnames(res)=c("para", "est", "std.err", "lower", "upper")
   
   return(res)
   
}
################################################################################
BH.test<-function(p, alpha=0.05)
{
  q<-length(p)
  ord<-order(p)
  p.sort<-p[ord]
  crit<-alpha*(1:q)/q
  k<-max(c(0,which(p.sort<=crit)))
  reject<-rep(0,q)
  if(k>0)
  {
    reject[ord[1:k]]<- 1
  }
 
  res=reject
  
  return(res)

}
################################################################################
BY.test<-function(p, alpha=0.05)
{
  q<-length(p)
  cq<-sum(1/(1:q))
  ord<-order(p)
  p.sort<-p[ord]
  crit<-alpha*(1:q)/(q*cq)
  k<-max(c(0,which(p.sort<=crit)))
  reject<-rep(0,q)
  if(k>0)
  {
    reject[ord[1:k]]<- 1
  }
  
  res=reject
   
  return(res)
  
}
################################################################################
RSW.test<-function(tval, tval.star, alpha=0.05, dd=2000)
{
  tval<-as.numeric(tval)
  q<-length(tval)
  B<-ncol(tval.star)
  
  ord<-order(tval)
  z<-tval[ord]
  
  
  z.star<-tval.star[ord,]
  
  c.val<-rep(NA,q)
  
  cand<-seq(min(c(as.vector(z.star),z))-1, max(c(as.vector(z.star),z))+1,,dd)
  
  for(h in 1:q)
  {
    tmp.z.star=z.star[1:h, , drop=F]
    
    t.z.star<-apply(tmp.z.star,2,sort)
    
    if(h==1)
    {
      t.z.star=t(as.matrix(t.z.star))
    }    
 
    
    risk<-rep(NA,length(cand))
    
    for(ii in seq_along(cand))
    {
      c.tmp<-cand[ii]
      ss<-0
      
      for(hp in (q-h+1):q)
      {
        ind<-rep(TRUE,B)
        ind<-ind&(t.z.star[h,]>=c.tmp)
        
        if(h>q-hp+1)
        {
          for(jj in (h-1):(q-hp+1))
          {
            ind<-ind&(t.z.star[jj,]>=c.val[jj])
          }
        }
        
        if(q-hp>=1)
        {
          ind<-ind&(t.z.star[q-hp,]<c.val[q-hp])
        }
        
        ss<-ss+(hp-(q-h))/hp*mean(ind)
        
        
      }
      
      risk[ii]<-ss
    }
    
    
    idx<-which(risk<=alpha)
    c.val[h]<-if(length(idx)>0) cand[min(idx)] else Inf
  }
  
  
  
  k<-0
  for(hp in 1:q)
  {
    idx<-(q-hp+1):q
    if(all(z[idx]>=c.val[idx])) k<-hp
  }
  
  reject.sort<-rep(FALSE,q)
  if(k>0) reject.sort[(q-k+1):q]<-TRUE
  
  reject<-rep(FALSE,q)
  reject[ord]<-reject.sort
  
  
  res=list(reject=as.numeric(reject), c.val=c.val, k=k, ord=ord)
  
  return(res)

}
################################################################################
rater.data.residual.cmpt=function(r.dat, f.obj)
{
  crit.names=f.obj$crit.names
  fit.obj=f.obj$fit.obj
  
  all.est.obj<-criterion.lmm.est.extract.all(obj=f.obj)
  
  kk=length(crit.names)
  
  res=NULL
  
  for(i in 1:kk)
  {
    crit.name=crit.names[i]
    tmp.f.obj=fit.obj[[i]]
    tmp.e.obj=all.est.obj$est.obj[[i]]
    
    tdat=tmp.f.obj$tdat
    eps=tmp.e.obj$eps
    tmp.dat=data.frame(tdat, yhat=tdat[,"Score"]-eps)
  
    rk.dat=r.dat[r.dat[,"Criterion"]==crit.name,]
    
    new.dat<-merge(rk.dat,tmp.dat[,c("ID","Model","yhat")],by=c("ID","Model"),all.x=TRUE)
    new.dat=new.dat[order(new.dat[,"ID"], new.dat[,"Model"]),]
    
    mScore=new.dat[,"Score"]-mean(new.dat[,"Score"])
    new.dat=data.frame(new.dat, mScore=mScore, eps=new.dat[,"Score"]-new.dat[,"yhat"])
    
    res=rbind(res, new.dat)
    
  } 
  
  res=as.data.frame(res)
  rownames(res)=NULL
  
  return(res)

}
################################################################################
rater.eps.sum.of.sq.cmpt=function(dat)
{
  
  SST=sum((dat[,"mScore"])^2)
  SSE=sum((dat[,"eps"])^2)
  SSM=SST-SSE

  tfit=lm(eps~Rater, data=dat)
  
  summary(tfit)
  print(anova(tfit))
  
  cat("SSM/SST:", SSM/SST, "\n")
  cat("SS Rater/SST, SS Residuals/SST:\n")
  print(anova(tfit)[,2]/SST)
  print(c(SST, SSM, anova(tfit)[,2]))

}
################################################################################
tex.tab.output=function(mat)
{
  res<-mat[,c("para","est","lower","upper","pval","BH","BY","RSW")]
  res[,c("est","lower","upper","pval")]<-round(res[,c("est","lower","upper","pval")],3)

  library(xtable) 
  
  tab<-xtable(res,digits=c(0,0,3,3,3,3,0,0,0))

  print(tab, include.rownames=FALSE,floating=FALSE)
  
}
################################################################################

 
