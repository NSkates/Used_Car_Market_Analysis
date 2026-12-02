# Deliverable 2: What Factors Affect Used-Car Prices?
# Select cleaned_used_car_dataset.csv when prompted.
cars <- read.csv(file.choose(), na.strings=c('', 'NA'))
cars$vehicle_age <- 2016 - cars$year
cars$engType[cars$engType == 'Other'] <- NA
for (v in c('body','drive','engType','registration')) cars[[v]] <- factor(cars[[v]])
print(dim(cars)); print(colSums(is.na(cars)))
out <- file.path(getwd(), 'Deliverable2_results'); dir.create(out, showWarnings=FALSE)
sink(file.path(out,'results.txt'), split=TRUE)
print(summary(cars))

# Group tests: ordinary ANOVA plus Welch and Holm-adjusted Welch pairwise tests
for (v in c('body','drive')) {
  d <- droplevels(cars[complete.cases(cars[,c('price',v)]),])
  f <- reformulate(v,'price'); a <- aov(f,data=d)
  cat('\nGROUP TEST:',v,'\n')
  print(aggregate(f,d,function(x)c(n=length(x),mean=mean(x),sd=sd(x),median=median(x))))
  print(summary(a)); print(fligner.test(f,data=d)); print(oneway.test(f,data=d))
  print(TukeyHSD(a)); print(pairwise.t.test(d$price,d[[v]],pool.sd=FALSE,p.adjust.method='holm'))
  png(file.path(out,paste0(v,'_boxplot.png')),1000,750); boxplot(f,data=d,col='lightblue',ylab='Price (USD)',main=paste('Price by',v)); dev.off()
  png(file.path(out,paste0(v,'_qq.png')),900,700); qqnorm(residuals(a)); qqline(residuals(a)); dev.off()
}

# Use identical complete cases for both regression models.
vars <- c('price','mileage','engV','vehicle_age','body','drive','engType','registration')
d <- droplevels(cars[complete.cases(cars[,vars]),vars]); print(nrow(d))
m1 <- lm(price ~ mileage + engV + vehicle_age + body + drive + engType + registration + mileage:vehicle_age + engV:vehicle_age,data=d)
# Backward partial F tests, preserving hierarchy through drop1.
m2 <- m1

getwd()
list.files("Deliverable2_results")
repeat {
  tests <- drop1(m2,test='F'); p <- tests[-1,'Pr(>F)']; names(p) <- rownames(tests)[-1]
  p <- p[is.finite(p)]; if (!length(p) || max(p)<=0.05) break
  term <- names(which.max(p)); m2 <- update(m2,paste('. ~ . -',term))
}
for (i in 1:2) {
  m <- list(m1,m2)[[i]]; cat('\nMODEL',i,'\n'); print(formula(m)); print(summary(m)); print(drop1(m,test='F'))
  png(file.path(out,paste0('model',i,'_diagnostics.png')),1400,1100); par(mfrow=c(2,2)); plot(m); dev.off()
}
print(anova(m1,m2))

# Prediction for an actual observed predictor profile near typical values.
new <- d[which.min(abs(d$mileage-100)/100+abs(d$engV-2)+abs(d$vehicle_age-8)),,drop=FALSE]
print(new); print(predict(m2,new,interval='confidence')); print(predict(m2,new,interval='prediction'))
for(v in c('mileage','engV','vehicle_age')) {
 png(file.path(out,paste0(v,'_scatter.png')),1000,750); plot(d[[v]],d$price,pch=16,col=adjustcolor('steelblue',.25),xlab=v,ylab='Price (USD)'); abline(lm(reformulate(v,'price'),data=d),col='red',lwd=2); dev.off()
}

# Conditional interaction lines, holding other predictors at observed values.
for (v in c('mileage','engV')) {
 if (!any(c(paste0(v,':vehicle_age'),paste0('vehicle_age:',v)) %in% attr(terms(m2),'term.labels'))) next
 x <- seq(quantile(d[[v]],.05),quantile(d[[v]],.95),length.out=100); ages <- as.numeric(quantile(d$vehicle_age,c(.25,.5,.75)))
 nd <- new[rep(1,100),]; nd[[v]] <- x
 ys <- sapply(ages,function(a){nd$vehicle_age <- a; predict(m2,nd)})
 png(file.path(out,paste0(v,'_interaction.png')),1000,750); matplot(x,ys,type='l',lty=1,lwd=2,xlab=v,ylab='Predicted price (USD)'); legend('topright',legend=paste('Age',ages),col=1:3,lty=1); dev.off()
}
sink()
cat('Results saved in:',out,'\n')

system("open Deliverable2_results")

# Additional regression model testing
m1_updated <- update(m1, . ~ . + mileage:engV)

summary(m1_updated)

drop1(m1_updated, test = "F")

# Compare original and revised models
summary(m1)
summary(m1_updated)
anova(m1, m1_updated)

# Revised model prediction intervals
predict(m1_updated, new, interval = "confidence")
predict(m1_updated, new, interval = "prediction")

# Revised model diagnostic plots
par(mfrow = c(2, 2))
plot(m1_updated)

sink("Deliverable2_results/revised_model.txt")
print(summary(m1))
print(summary(m1_updated))
print(drop1(m1_updated, test = "F"))
print(anova(m1, m1_updated))
print(new)
print(predict(m1_updated, new, interval = "confidence"))
print(predict(m1_updated, new, interval = "prediction"))
sink()

png("Deliverable2_results/revised_diagnostics.png",
    width = 1400, height = 1200)
par(mfrow = c(2, 2))
plot(m1_updated)
dev.off()

system("open Deliverable2_results")