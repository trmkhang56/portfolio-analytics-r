# =============================================================================
# FACTOR BETAS AND STRESS TEST: MARKET, INTEREST RATE AND TECH RISK
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: YouTube tutorial (https://www.youtube.com/watch?v=CNUQVB-yUpo), used in MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: Fed Funds enters as monthly changes on matched dates; months with missing
# data are dropped; the -25% and -50% scenarios are stored separately.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "scatterplot3d", "plotly", "PerformanceAnalytics", "PortfolioAnalytics")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)


library(quantmod)
library(scatterplot3d)
library(plotly)
library(PerformanceAnalytics)
library(PortfolioAnalytics)

tickers <- c("VB","TGT","IVV","FNSBX")
e<-new.env()
getSymbols(tickers, env=e,from="2024-01-01")
e<-eapply(e,to.monthly)
port<-do.call(merge,lapply(e,Ad))
colnames<- names(e)
port<-ROC(port,type = "discrete")
port <- port[apply(port,1,function(x) all(!is.na(x))),]
#port[is.na(port)]<-0
port<-reclass(coredata(port) %*% c(rep(1/ncol(port),ncol(port))),match.to=port)
colnames(port)<-"port"
m.idx <-index(port)

rm(e,tickers)

getPortRisk = function(port)
{
  
  dat<-new.env()
  ii= 1
  #Market Risk
  bm = "^GSPC"
  RISK = ROC(Ad(to.monthly(getSymbols(bm,from="2024-01-01",auto.assign=FALSE),name = bm)), 
  type="discrete")
  RISK<-RISK[m.idx]
  tmp<-merge(port,RISK)
  tmp <- na.omit(tmp)   # drop missing months (do not fill with 0)
  LM <-lm(tmp[,1]~tmp[,2])
  ALPHA <- round(as.numeric(coef(LM)[1]*12),4)
  BETA <- round(as.numeric(coef(LM)[2]),4)
  COR <-round(as.numeric(cor(tmp[,1],tmp[,2])),4)
  PVAL <-cbind(round(cbind(as.numeric(summary(LM)$coefficients[,4][1]),
                           as.numeric(summary(LM)$coefficients[,4][2])),2))
  
  assign(paste0("RISK",ii),as.data.frame(cbind(BETA,COR,ALPHA,PVAL,bm,"Market Risk")),
         envir = dat);ii=ii+1
  
  #print(head(dat$RISK1))
  rm(RISK,ALPHA,BETA,COR,LM,tmp)
  #Fed Funds Rate:Interest Rate Risk
  bm= 'FEDFUNDS'
  #RISK = ROC(Ad(to.monthly(getSymbols.FRED(bm,from="2024-01-01",auto.assign=FALSE),name = bm)),  type="discrete") 
             
  # Use the monthly CHANGE in the Fed Funds rate (in decimal), not its level,
  # and put it on the same monthly index as the portfolio
  RISK = getSymbols(bm, src = "FRED", auto.assign = FALSE)
  RISK = diff(RISK) / 100
  index(RISK) <- as.yearmon(index(RISK))
 # RISK <- RISK[apply(RISK,1,function(x) all(!is.na(x))),]
  RISK<-RISK[m.idx]
  tmp<-merge(port,RISK)
  tmp <- na.omit(tmp)   # drop missing months (do not fill with 0)
  LM <-lm(tmp[,1]~tmp[,2])
  ALPHA <- round(as.numeric(coef(LM)[1]*12),4)
  BETA <- round(as.numeric(coef(LM)[2]),4)
  COR <-round(as.numeric(cor(tmp[,1],tmp[,2])),4)
  PVAL <-cbind(round(cbind(as.numeric(summary(LM)$coefficients[,4][1]),
                           as.numeric(summary(LM)$coefficients[,4][2])),2))
  
  assign(paste0("RISK",ii),as.data.frame(cbind(BETA,COR,ALPHA,PVAL,bm,"Fed Funds Rate")),
         envir = dat);ii=ii+1
  
  #print(head(dat$RISK2))
  rm(RISK,ALPHA,BETA,COR,LM,tmp)
  #Sector Risk :Technology
  bm= 'XLK'
  RISK = ROC(Ad(to.monthly(getSymbols(bm,from="2024-01-01",auto.assign=FALSE),name = bm)), type = "discrete")
             
  RISK<-RISK[m.idx]
  tmp<-merge(port,RISK)
  tmp <- na.omit(tmp)   # drop missing months (do not fill with 0)
  LM <-lm(tmp[,1]~tmp[,2])
  ALPHA <- round(as.numeric(coef(LM)[1]*12),4)
  BETA <- round(as.numeric(coef(LM)[2]),4)
  COR <-round(as.numeric(cor(tmp[,1],tmp[,2])),4)
  PVAL <-cbind(round(cbind(as.numeric(summary(LM)$coefficients[,4][1]),
                           as.numeric(summary(LM)$coefficients[,4][2])),2))
  
  assign(paste0("RISK",ii),as.data.frame(cbind(BETA,COR,ALPHA,PVAL,bm,"Technology Sector")),
         envir = dat);ii=ii+1
  rm(RISK,ALPHA,BETA,COR,LM,tmp)
  
ALL<-do.call(rbind,mget(names(dat),envir=dat))
colnames(ALL)[4:7]<-c("pval.ALPHA","pval.BETA","BM","RISK")  
ALL 
  
}

ALL<-getPortRisk(port)
# cbind() turned the numbers into text; convert them back before sorting
num_cols <- c("BETA", "COR", "ALPHA", "pval.ALPHA", "pval.BETA")
ALL[num_cols] <- lapply(ALL[num_cols], function(x) as.numeric(as.character(x)))
ALL<-ALL[order(ALL$ALPHA, decreasing = TRUE),]
plot_ly(x=~ALL$BETA,y=~ALL$COR,z=~ALL$ALPHA,type="scatter3d", mode="markers", color=ALL$RISK)

ExpRet<-function(ERm, Rf, Beta)
{
ERp = Rf+Beta*(ERm - Rf)  
round(ERp,4)

}

#Stress Test 

ERm = -0.25
# Rf = 0.75%: assumed risk-free return over the stress period
ALL$Port_Return_if_Factor_Minus25 <- ExpRet(ERm = ERm, Rf=0.0075, Beta = as.numeric(ALL$BETA))

#What would it take my portfolio to lose 50%
EL = function(ERp,Rf,Beta)
{
ERm = ((Beta-1)*Rf+ERp)/Beta
round(ERm,4)
}

ERp = -0.5
ALL$Factor_Move_for_Minus50 <- EL(ERp = ERp,Rf=0.0075,Beta = as.numeric(ALL$BETA))
print(ALL)
