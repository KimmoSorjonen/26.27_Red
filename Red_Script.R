
############################# BIENVENUE #############################

############# I SOLEMNLY SWEAR THAT I AM UP TO NO GOOD ##############

#################################
## Loading packages

library(lavaan)

#################################
## Data reported by Ding et al. (2026)

## X = interest in Chinese revolutionary ideals (ICRI)
## M1 = dispositional gratitude (DG)
## M2 = meaning in life (ML)
## Y = learning engagement (LE)

n <- 1157 ## sample size

ind.o <- c(0.050,0.227,0.075,0.352,0.216,0.568) ## effects

low <- c(0.027,0.190,0.057,0.309) ## lower CI

upp <- c(0.075,0.266,0.094,0.397) ## upper CI

se.o <- c((upp-low)/3.92,0.024,sqrt((1-0.568^2)/(n-2))) ## standard error

rm <- matrix(c( ## correlations
  
  1.000, 0.466, 0.566, 0.565,
  0.466, 1.000, 0.533, 0.504,
  0.566, 0.533, 1.000, 0.735,
  0.565, 0.504, 0.735, 1.000),nrow=4)

colnames(rm) <- rownames(rm) <- c("X","M1","M2","Y") ## order


#################################
## Models

## single shared cause model

ccmod <- "

CC =~ X+M1+M2+Y

## (Error) variances

CC ~~ 1*CC

X ~~ X
M1 ~~ M1
M2 ~~ M2
Y ~~ Y

"

## Mediation model, corresponding to model 
## in scrutinized study

medmod <- "

## Regression effects

M1 ~ a1*X
M2 ~ a2*X+mm*M1
Y ~ c*X+b1*M1+b2*M2

## (Error) variances

X ~~ X
M1 ~~ M1
M2 ~~ M2
Y ~~ Y

## Mediated, direct, 
## and total effects

ind1 := a1*b1
ind2 := a2*b2
ind3 := a1*mm*b2
totind := ind1+ind2+ind3
dir := c
tot := totind+dir

"

#################################
## Table results

fit.cc <- lavaan(ccmod, sample.cov=rm, ## fitting cc-model to data 
                 sample.nobs=n, meanstructure=F)

summary(fit.cc, fit.measures=T, standardized=T, ci=T)

rm.pred <- lavInspect(fit.cc, what="cor.ov") ## implied correlations

fit.med <- lavaan(medmod, sample.cov=rm.pred, ## fitting mediation model 
                  sample.nobs=n, meanstructure=F)

summary(fit.med, fit.measures=T, standardized=T, ci=T)

pares <- parameterestimates(fit.med) ## parameter estimates

## Predicted indirect effects

ind.p <- pares[pares$op==":=","est"] ## vector of effects
se.p <- pares[pares$op==":=","se"] ## vector of SE

#### Fisher transformations

b.d.fish <- atanh(ind.o)-atanh(ind.p) ## difference
se.d.fish <- sqrt(atanh(se.o)^2 + atanh(se.p)^2) ## SE of difference

z.d <- b.d.fish/se.d.fish ## Z-value of difference
p.d <- 2 * pnorm(-abs(z.d)) ## p-value of difference

low.d.fish <- b.d.fish-1.96*se.d.fish ## lower CI
upp.d.fish <- b.d.fish+1.96*se.d.fish ## upper CI

#### Reverse transformations

b.d <- tanh(b.d.fish)
low.d <- tanh(low.d.fish)
upp.d <- tanh(upp.d.fish)

#### Results

restab <- data.frame(indeff = 1:length(ind.o),
                     ind.o=ind.o,
                     se.o=se.o,
                     ind.p=ind.p,
                     se.p=se.p,
                     b.d=b.d,
                     low.d=low.d,
                     upp.d=upp.d,
                     p.d=p.d)

                    
restabnew <- cbind(restab[,1],round(restab[,2:9],3)) ## rounding

restab$low.o <- restab$ind.o-1.96*restab$se.o ## lower CI, observed
restab$upp.o <- restab$ind.o+1.96*restab$se.o ## upper CI, observed
restab$low.p <- restab$ind.p-1.96*restab$se.p ## lower CI, expected
restab$upp.p <- restab$ind.p+1.96*restab$se.p ## upper CI, expected

pick <- c("ind.o","low.o","upp.o", ## to be used
          "ind.p","low.p","upp.p","p.d")

res <- restab[,pick] ##

difftab <- restabnew[,c("b.d","low.d","upp.d","p.d")] ## table
difftab

#################################
## Figure 4

indeff <- rev(c("Ind.DG","Ind.ML","Ind.DG.ML", ## y-labels
                "Tot. Ind","Direct","Total"))

sf <- 0.8 ## sizing factor

if(dev.cur()==2) dev.off() ## removing earlier plots
par(mar=c(3.5,5,1,6))

plot(c(0,0.8),c(0.5,6.5), type="n",yaxt="n", xaxt="n", xlab="",
     ylab="", cex.axis=sf) ## empty plot

axis(1,at=seq(0,1,0.2),labels=seq(0,1,0.2), cex.axis=sf) ## x-axis
mtext("Standardized Effect", side = 1, line=2, outer=F, cex=sf)
axis(2,1:6, labels=indeff,las=2, cex.axis=sf, cex.lab=0.09) ## Y-axis
abline(h=6.5, lwd=0.5, col="dark gray") ## gray line

for(i in 1:6){ ## for each effect
  
  yvo <- 7-i+0.2 ## y-value for reported effect
  yvp <- 7-i-0.2 ## y-value for predicted effect
  
  pc <- ifelse(res$p.d[i]<0.05,"black","white") ## color of marker
  
  ## Confidence intervals
  arrows(res$low.o[i],yvo,res$upp.o[i],yvo,angle=90,length=0.03,code=3,lwd=2)
  arrows(res$low.p[i],yvp,res$upp.p[i],yvp,angle=90,length=0.03,code=3,lwd=2)
  
  ## Effects
  points(res$ind.o[i],yvo,pch=21,col="black",bg=pc, cex=1.2)
  points(res$ind.p[i],yvp,pch=21,col="black",bg="gray", cex=1.2)
  
  ## Gray line
  abline(h=7-i-0.5, lwd=0.5, col="dark gray")
  
  ## Difference
  tx <- paste(round(difftab[i,1],2)," [", 
              round(difftab[i,2],2),"; ", 
              round(difftab[i,3],2),"]", sep="") ## string with values
  
  mtext(tx,4, line=0.2, at=7-i, las=1, cex=sf) ## add to the right margin
  
}
  
########################## MISCHIEF MANAGED #########################

############################# AU REVOIR #############################

