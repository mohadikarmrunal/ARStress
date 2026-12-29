
#
#
#   FUNCTIONS FOR AR STUDY
#
#
#

star.symbol<-function(p){
	Stars <- vector(mode="character", length=length(p))
	Stars<-rep("",length(p))
	Stars <- ifelse(p <= 0.1, "+" , Stars)
	Stars <- ifelse(p <= 0.05, "*" , Stars)
	Stars <- ifelse(p <= 0.01, "**" , Stars)
	Stars <- ifelse(p <= 0.001, "***" , Stars)
	return(Stars)
}

 star.symbol.corr<-function(p){
   	Stars <- vector(mode="character", length=length(p))
   	Stars<-rep("",length(p))
   	Stars <- ifelse(p <= 0.05, "*" , Stars)
   	return(Stars)
 }
 
	




print.tex.cnt <- function(cnt.df,m){
  for (i in 1:length(cnt.df[,1])){
    cat(paste(gsub("&", "\\\\&", as.character(cnt.df[i,]$x)),"& & ",cnt.df[i,]$freq, "& & ",round(cnt.df[i,]$freq/m*10000)/100,"\\%\n"))
  }
}

get.cnt <- function(var){
  tmp_cnt <- count(var)
  isMode = (sum(grepl("discount",tmp_cnt$x)*1)>0) # to make Mode be sorted non alphabetically
#  if(!isMode){
#    tmp_cnt<-tmp_cnt[order(as.character(tmp_cnt$x)),]
#  }
  return(tmp_cnt)
}


print.tex.effectVar<-function(localVar,varName){
  
  localVar<-as.numeric(localVar)
  l.min <- round(unname( stat.desc(localVar)[4]),3)
  l.max <- round(unname( stat.desc(localVar)[5]),3)
  l.mean <-round(unname( stat.desc(localVar)[9]),3)
  l.std <- round(unname( stat.desc(localVar)[13]),3)
  l.cnt <- round(unname( stat.desc(localVar)[1]),3)
  
  INT.min <- floor(l.min)==ceil(l.min)
  INT.max <- floor(l.max)==ceil(l.max)
  INT <- INT.min & INT.max
  
  if(!INT){
    return(paste(gsub("&", "\\\\&", varName) ,"&&",
                 sprintf("%.3f",l.min),"&&",
                 sprintf("%.3f",l.max),"&&",
                 sprintf("%.3f",l.mean),"&&",
                 sprintf("%.3f",l.std),"\\\\[3pt]\n"))
  }
  else{
    return(paste(gsub("&", "\\\\&", varName) ,"&&",
                 sprintf("%.0f",l.min),"&&",
                 sprintf("%.0f",l.max),"&&",
                 sprintf("%.3f",l.mean),"&&",
                 sprintf("%.3f",l.std),"\\\\[3pt]\n"))
  }
}


star.symbol<-function(p){
  #  if(is.na(p)){
  #    return("");
  #  }
  #  else{
  Stars <- vector(mode="character", length=length(p))
  Stars<-rep("",length(p))
  Stars <- ifelse(p <= 0.1, "+" , Stars)
  Stars <- ifelse(p <= 0.05, "*" , Stars)
  Stars <- ifelse(p <= 0.01, "**" , Stars)
  Stars <- ifelse(p <= 0.001, "***" , Stars)
  return(Stars)
  #  }
}

star.symbol.tex<-function(p){
  #  if(is.na(p)){
  #    return("");
  #  }
  #  else{
  Stars <- vector(mode="character", length=length(p))
  Stars<-rep("",length(p))
  Stars <- ifelse(p <= 0.1, "^{+}" , Stars)
  Stars <- ifelse(p <= 0.05, "^{*}" , Stars)
  Stars <- ifelse(p <= 0.01, "^{**}" , Stars)
  Stars <- ifelse(p <= 0.001, "^{***}" , Stars)
  return(Stars)
  #  }
}

customRound<-function(val){
  return(ifelse(abs(val)>0.1,round(val,3),round(val*10,3)/10))
}



stackColumn<-function(col.in,names.in){
  for(i in 1:length(col.in)){
    cnt.df<-get.cnt(col.in[[i]])
    cnt.df$x<-gsub("&","\\\\&",as.character(cnt.df$x))
    m<-sum(cnt.df$freq)
    cnt.df$rel <- paste(sprintf("%.0f",round(cnt.df$freq/m*10000)/100),"\\%",sep="")
    cnt.df<-rbind(c(names.in[i],"{Count}","{Percentage}"),cnt.df,c("\\textbf{Total}",m,"100\\%" ),c("","",""))
    if(i==1){
      col <- cnt.df
    }
    else{
      col<-rbind(col,cnt.df)
    }
  }
  return(col)
}

get.finish.lines<-function(col.in){
  line = 1
  line.vec = c()
  for(i in 1:length(col.in)){
    cnt = get.cnt(col.in[[i]])
    line = line + length(cnt$freq)
    line.vec = c(line.vec,line)
    line=line+3
  }
  return(line.vec)
}

get.start.lines<-function(col.in){
  line = 1
  line.vec = c(line)
  for(i in 1:(length(col.in))){
    if(i<length(col.in)){
      cnt = get.cnt(col.in[[i]])
      line = line + length(cnt$freq)+3
      line.vec = c(line.vec,line)
    }
  }
  return(line.vec)
}

createTable<-function(col.1.in,names.1.in,col.2.in,names.2.in){
  col.1 <- stackColumn(col.1.in,names.1.in)
  col.2 <- stackColumn(col.2.in,names.2.in)
  while(length(col.1[,1])<length(col.2[,1])){
    col.1<-rbind(col.1,c("","",""))
  }
  while(length(col.2[,1])<length(col.1[,1])){
    col.2<-rbind(col.2,c("","",""))
  }
  col.1.start.lines<-get.start.lines(col.1.in)
  col.2.start.lines<-get.start.lines(col.2.in)
  col.1.finish.lines<-get.finish.lines(col.1.in)
  col.2.finish.lines<-get.finish.lines(col.2.in)
  
  df<-(unname(cbind(col.1,col.2)))
  
  num.cols <- length(df) 
  num.rows <- length(df[,1])
  for(r in 1:num.rows){
    string=""
    for(c in 1:num.cols){
      if(c<num.cols){
        string = paste(string,df[r,c],"&&")
      }
      else{
        string= paste(string,df[r,c])
      }
    }
    string = paste(string,"\\\\[3pt]")
    if(r %in% col.1.start.lines){
      string=paste(string,"\\cline{1-1}\\cline{3-3}\\cline{5-5}\\\\[-10pt]")
    }
    if(r %in% col.2.start.lines){
      string=paste(string,"\\cline{7-7}\\cline{9-9}\\cline{11-11}\\\\[-10pt]")
    }
    if(r %in% col.1.finish.lines){
      string=paste(string,"\\cline{1-5}\\\\[-10pt]")
    }
    if(r %in% col.2.finish.lines){
      string=paste(string,"\\cline{7-11}\\\\[-10pt]")
    }
    cat(string,"\n")
  }
}

getEstimates.george<-function(MODEL){
  
  if(class(MODEL) %in% "lmerModLmerTest"){
    # t-tests use Satterthwaite's method
    # https://featuredcontent.psychonomic.org/putting-ps-into-lmer-mixed-model-regression-and-statistical-significance/
    
    MODEL <- summary(MODEL)$coefficients
    df <- data.frame(names(MODEL[,"Estimate"]),MODEL[,"Estimate"], MODEL[,"Pr(>|t|)"], MODEL[,"Std. Error"])
    colnames(df) <- c("var","estimate","p","se")
    rownames(df) <- NULL
  }
  
  df.out <- data.frame(covariates=character(),cells=character())
  
  for(row in 1:length(df[,1])){
    top.cell <- as.character(paste( sprintf("%.2f", round(df[row,"estimate"],2)),star.symbol.tex(df[row,"p"]),sep=""))
    bottom.cell <- as.character(paste("(", sprintf("%.2f", round(df[row,"se"],2)),")",sep=""))
    top.df <- data.frame(df[row,"var"],top.cell)
    bottom.df <- data.frame(paste("__D__",df[row,"var"],sep=""),bottom.cell)
    colnames(top.df) <- colnames(df.out)
    colnames(bottom.df) <- colnames(df.out)
    df.out <- rbind(df.out,top.df)
    df.out <- rbind(df.out,bottom.df)
  }
  return(df.out)
}

  

getFit <- function(MODEL){
  stats <- c("$R^2$","$F$","$N$","$p$")
  
  if(grepl("plm|panelmodel",class(MODEL))[1]){
    rsq <-  sprintf("%0.2f",(round(summary(MODEL)$r.squared[1]*100)/100))
    p.score <- summary(MODEL)$fstatistic$p.value
    if(p.score<0.0001){
      p.score <- "<0.0001"
    }
    else{
      p.score<-round(p.score*1E3)/1E3
    }
    cells <- c(rsq,
               round(summary(MODEL)$fstatistic$statistic*100)/100,
               paste("\\muc{1.75cm}{",length(summary(MODEL)$residuals),"}",sep=""),
               p.score)
    df <- data.frame(stats,cells)
  }
  else{
    cells <- c("","","","")
    df <- data.frame(stats,cells)
  }
  #https://stackoverflow.com/questions/45327217/r-squared-of-lmer-model-fit
  # R-squared: marginal R^2 value
  if(grepl("lmerModLmerTest",class(MODEL))){
    stats <- c("$R^2$")
    cells<-sprintf("%0.2f",(r.squaredGLMM(MODEL)[1]*100)/100)
    df <- data.frame(stats,cells)
  }
  return(df)
}

getFit.wide <- function(MODEL){
  stats <- c("$R^2$","$F$","$N$","$p$")
  
  if(grepl("plm|panelmodel",class(MODEL))[1]){
    rsq <-  sprintf("%0.2f",(round(summary(MODEL)$r.squared[1]*100)/100))
    p.score <- summary(MODEL)$fstatistic$p.value
    if(p.score<0.0001){
      p.score <- "<0.0001"
    }
    else{
      p.score<-round(p.score*1E3)/1E3
    }
    cells <- c(rsq,
               round(summary(MODEL)$fstatistic$statistic*100)/100,
               paste("\\muc{3cm}{",length(summary(MODEL)$residuals),"}",sep=""),
               p.score)
    df <- data.frame(stats,cells)
  }
  else{
    cells <- c("","","","")
    df <- data.frame(stats,cells)
  }
  return(df)
}

texify.df <- function(df){
  for (row in 1:length(df[,1])){
    for (col in 1:length(df)){
      if(!is.na(df[row,col]) && grepl("NA",df[row,col])==0){
        cat(paste(df[row,col]))
      }
      if(col<length(df)){
        cat(paste(" && "))
      }
    }
    if(df[row,"covariates"]==""){
      cat(paste("\\\\[3pt]\n"))
    }
    else{
      cat(paste("\\\\\n"))
    }
  }
}


mergeFits <- function(...){
  n.args <- length(list(...))
  cols <- c("stats")
  if(n.args>0){
    fits.df <- list(...)[1]
    cols <- c(cols,"Fit 1")
    for(i in 2:n.args){
      fits.df<-merge(fits.df, list(...)[i],by="stats",all=T)
      cols <- c(cols,paste("Fit ",i,sep=""))
    }
    colnames(fits.df)<-cols
   # fits.df<-fits.df[c(4,1:3),]
    return(fits.df)
  }
}

texify.fits.df <- function(df){
  for (row in 1:length(df[,1])){
    for (col in 1:length(df)){
      if(!is.na(df[row,col]) && grepl("NA",df[row,col])==0){
        cat(as.character(df[row,col]))
      }
      if(col<length(df)){
        cat(paste(" && "))
      }
    }
    if(df[row,"stats"]==""){
      cat(paste("\\\\[3pt]\n"))
    }
    else{
      cat(paste("\\\\\n"))
    }
  }
}



print.tex.numeric.summary <- function(df) {
  to.label <- function(varname) {
    varname <- gsub("\\.", " ", varname)                             # replace dots with space
    varname <- gsub("([a-z])([A-Z])", "\\1 \\2", varname)            # split camelCase
    varname <- tolower(varname)                                      # make all lowercase
    varname <- gsub("&", "\\\\&", varname)                           # escape ampersands
    return(varname)
  }
  
  vars <- names(df)[sapply(df, is.numeric)]
  
  out <- vapply(vars, function(v) {
    x <- as.numeric(df[[v]])
    label <- to.label(v)
    min.val <- min(x, na.rm = TRUE)
    max.val <- max(x, na.rm = TRUE)
    mean.val <- mean(x, na.rm = TRUE)
    sd.val <- sd(x, na.rm = TRUE)
    
    is.int <- floor(min.val) == ceiling(min.val) && floor(max.val) == ceiling(max.val)
    
    line <- paste0(
      label, "&&",
      if (is.int) sprintf("%.0f", min.val) else sprintf("%.3f", min.val), "&&",
      if (is.int) sprintf("%.0f", max.val) else sprintf("%.3f", max.val), "&&",
      sprintf("%.3f", mean.val), "&&",
      sprintf("%.3f", sd.val), "\\\\[3pt]\n"
    )
    
    return(line)
  }, FUN.VALUE = character(1))
  
  paste(out, collapse = "")
}