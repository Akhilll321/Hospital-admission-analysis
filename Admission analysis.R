library(nnet)
library(VGAM)
library(ggplot2)
library(dplyr)

data<-read.csv("admissions.csv")
head(data)
summary(data$age)
print(nrow(data))

table(data$admission)

str(data)

data$admission<-as.factor(data$admission)
data$age <- as.factor(data$age)
data$age80 <- as.factor(data$age80)

cor(data[, c( "los", "died", "white", "age80")])


full<-multinom(admission ~ age80 + white + los + died, data = data)
summary(full)

full1 <- multinom(admission~ age80 + white + los + died, data = data)
formula(full)
colnames(data)
install.packages("performance")
library(performance)

check_collinearity(full1)

data1 <- droplevels(data)



library(MuMIn)

options(na.action = "na.fail")
subset<-dredge(full)
top<-get.models(subset, subset = 1)[[1]]
top
coef(top)
formula(top)
bestmodel<-multinom(formula = admission ~ died + los + white + 1, data = data)
summary(top)

AIC(top)

AIC(top,full)
BIC(top,full)

predict(top, newdata=data.frame(died=0, los=0, white=0), type="probs")
predict(top,newdata=data.frame(died=c(0,1), los=5, white=1), type="probs")

coef(top)
alpha <- coef(top)[,1]
beta <- coef(top)[,-1]
elective<-0
emergency<-alpha[1] + beta[1,1]*0 + beta[1,2]*5 + beta[1,3]*1
emergency
urgent<- alpha[2] + beta[2,1]*0 + beta[2,2]*5 + beta[2,3]*1
urgent 
exp<-exp(c(elective,emergency,urgent))
p<-exp/sum(exp)
p





predict(top, newdata=data.frame(died=0, los=5, white=1), type="probs")

pred1 <- predict(top, newdata=data.frame(died=0, los=5, white=1), type="probs")
pred2 <- predict(top, newdata=data.frame(died=1, los=5, white=1), type="probs")
pred1
pred1[2]

logodds<- log(pred1[2] / pred1[1])
logodds
logodds2<-log(pred2[2] / pred2[1])
logodds2

logodds-logodds2
coef(top)["Emergency", "died"]

coef(top)["Emergency", "died"] - coef(top)["Urgent", "died"]
exp(0.424)


resid<-residuals(top)
fitted<-fitted(top)

observed<-resid+fitted

par(mfrow=c(1,3))
for(i in 1:3){
  plot(fitted[,i], observed[,i], 
       main=colnames(fitted)[i],
       xlab="fitted p ", 
       ylab="observed p")
  abline(a=0, b=1)
  lines(smooth.spline(fitted[,i], observed[,i], df=4), 
        col="red", lty=2)
}








par(mfrow=c(1,1))
library(VGAM)
top.vglm <- vglm(admission ~ died + los + white, 
                 family=multinomial, data=data)
null.vglm <- vglm(admission ~ 1, 
                  family=multinomial, data=data)
mcfadden.r2 <- 1 - logLik(top)/logLik(null.mult)
mcfadden.r2
null.mult <- multinom(admission ~ 1, data=data)


dev <- deviance(top.vglm)
n <- nrow(data)
k <- 3  
p <- length(coef(top.vglm))

df <- n * (k - 1) - p
gof.pvalue <- 1 - pchisq(dev, df)
gof.pvalue

los_range <- 0:max(data$los)
pred_los_died0 <- predict(top, 
                          newdata=data.frame(died=0, los=los_range, white=1), 
                          type="probs")
plot(los_range, pred_los_died0[,1], type="l", lty=1, lwd=2,
     ylim=c(0,1), ylab="Probability", xlab="Length of Stay (days)",
     main="Predicted admission type by length of stay\n(survived, white patients)")
lines(los_range, pred_los_died0[,2], lty=2, lwd=2)
lines(los_range, pred_los_died0[,3], lty=3, lwd=2)
legend("topright", legend=c("Elective", "Emergency", "Urgent"),
       lty=1:3, lwd=2, bty="n")

# Effect of died (holding los at median, white=1)
pred_died <- predict(top, 
                     newdata=data.frame(died=c(0,1), 
                                       los=median(data$los), 
                                       white=1), 
                     type="probs")


# Create bar plot
barplot(t(pred_died), beside=TRUE, 
        names.arg=c("Survived", "Died"),
        col=c("lightblue", "lightcoral", "lightgreen"),
        legend.text=c("Elective", "Emergency", "Urgent"),
        args.legend=list(x="topright", bty="n"),
        ylab="Probability",
        xlab="Patient Status",
        main="Predicted admission type by death status\n(median LOS, white patients)",
        ylim=c(0,1))

# Sample characteristics
table(data$admission)
prop.table(table(data$admission))
table(data$died)
table(data$white)
summary(data$los)

coef(top)
# Odds ratios (easier to interpret than log odds)
exp(coef(top))

# Confidence intervals
confint(top)
exp(confint(top))  # Odds ratio CIs

data$age_numeric <- as.numeric(as.character(data$age))
model_age_cont <- multinom(admission ~ died + los + white + age_numeric, data=data)
AIC
library(car)
vif(full)

# Test interaction between died and los
model_interact <- multinom(admission ~ died * los + white, data=data)
summary(model_interact)

AIC(top, model_interact)
BIC(top, model_interact)



model1 <- multinom(admission ~ died + los + white, data = data)

# Models with interactions
model2 <- multinom(admission ~ died + los + white + died:los, data = data)
model3 <- multinom(admission ~ died + los + white + died:white, data = data)
model4 <- multinom(admission ~ died + los + white + los:white, data = data)
model5 <- multinom(admission ~ died * los * white, data = data)  # all interactions

# Compare models
AIC(model1, model2, model3, model4, model5)
BIC(model1, model2, model3, model4, model5)
AIC(full)

library(effects)
par(mfrow=c(1,1))
# Create effects plots with confidence intervals
plot(allEffects(top))

# Or individual effects
plot(Effect("los", top))
plot(Effect("died", top))
plot(Effect("white", top))

# Customize appearance
plot(allEffects(top), 
     lines=list(multiline=TRUE),
     main="Effects on Admission Type")

###############################


par(mfrow=c(1,3))

# LOS effect - all admission types on ONE plot
plot(Effect("los", top), 
     lines=list(multiline=TRUE),
     main="Probability of admission types varying across length of Stay",
     xlab="Los",
     ylab="Prob")

# Died effect
plot(Effect("died", top), 
     lines=list(multiline=TRUE),
     main="Probability of admission types varying across death status",
     xlab="Died",
     ylab="prob")




# White effect
plot(Effect("white", top), 
     lines=list(multiline=TRUE),
     main="Probability of admission types varying across race",
     xlab="White",
     ylab="prob")

par(mfrow=c(1,1))
\

