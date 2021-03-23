```
rm(list=ls())
a=read.csv("heart.csv",header=T)

# sex （0：男，1：女）
#cp: chest pain type 胸痛类型，4个值（0、1、2、3）
#trestbps：resting blood pressure：(静息血压,以毫米汞柱为单位）
#chol： serum cholestoral (血清胆汁，mg / dl)
#fbs:fasting blood sugar （空腹血糖> 120 mg / dl，1 =是; 0 =否）
#restecg:resting electrocardiographic results(静息心电图结果) (values 0,1,2)
#thalach:maximum heart rate achieved(达到最大心率)
#exang：exercise induced angina（运动引起的心绞痛，1 =是; 0 =否）
#oldpeak （运动引起的相对于休息的ST抑郁，浮点类型，取值在 0 - 6.2 之间）
#slope:the slope of the peak exercise ST segment（最高运动ST段的斜率,3个值 0、1、2）
#ca：number of major vessels colored by flourosopy（萤光显色的主要血管数目（0-3））
#thal:（地中海贫血，0 =正常；1 =固定缺陷；2 =可逆缺陷）
# target（是否有心脏病，0 = 无，1 = 有）

names(a)=c("age","sex","cp","trestbps","chol","fbs","restecg", "thalach", "exang", "oldpeak", "slope", "ca", "thal", "target")
a[c(1:10),]
summary(a)
dim(a)

a1=a[a$target==1,]
a1[1:5,]

#查看年龄数据
par(family='STXihei')  #解决 Mac 图表文字乱码
barplot(table(a1$age),xlab="年龄",main="年龄分布",col="#017BA8",border="white")
#年龄离散化处理
a$age=1*(a$age<40)+2*(a$age>=40 & a$age<50)+3*(a$age>=50 & a$age<60)+4*(a$age>=60)
a1=a[a$target==1,]
a1[1:5,]
barplot(table(a1$age),xlab="年龄段",main="年龄分布",col="#017BA8",border="white")

#查看性别数据
barplot(table(a$sex),xlab="性别， 0：男，1：女" ,main=NULL,col="#017BA8",border="white")

# 查看胸痛类型数据
barplot(table(a$cp),xlab="胸痛类型" ,main=NULL,col="#017BA8",border="white")

# 查看静脉血压数据
hist(a$trestbps,xlab="静脉血压" ,ylab = "单位：毫米汞柱",main=NULL,col="#017BA8",border="white")

#查看血清胆汁数据
hist(a$chol,xlab="血清胆汁" ,ylab = "单位：mg / dl",main=NULL,col="#017BA8",border="white")

#空腹血糖
barplot(table(a$fbs),xlab="空腹血糖> 120 mg / dl，1 =是; 0 =否" ,main=NULL,col="#017BA8",border="white")

#静息心电图
barplot(table(a$restecg),xlab="静息心电图" ,main=NULL,col="#017BA8",border="white")

#最大心率
hist(a$thalach,xlab="最大心率" ,ylab = "频率",main=NULL,col="#017BA8",border="white")
#离散化处理 <120，120-140，140-160，160-180，>180
a$thalach=1*(a$thalach<=120)+2*(a$thalach>120 & a$thalach<=140)+3*(a$thalach>140 & a$thalach<=160)+4*(a$thalach>160 & a$thalach<=180)+5*(a$thalach>180)
barplot(table(a1$thalach),xlab="最大心率",col="#017BA8",border="white")

#是否心绞痛
barplot(table(a$exang),xlab="是否心绞痛，1 =是; 0 =否" ,main=NULL,col="#017BA8",border="white")

#ST抑郁值
hist(a$oldpeak,xlab="ST抑郁值" ,ylab = "频率",main=NULL,col="#017BA8",border="white")
#离散化处理 0-1，1-2，2-3，>3
a$oldpeak=1*(a$oldpeak<=1)+2*(a$oldpeak>1 & a$oldpeak<=2)+3*(a$oldpeak>2 & a$oldpeak<=3)+4*(a$oldpeak>3)
a1=a[a$target==1,]
a1[1:5,]
barplot(table(a1$oldpeak),xlab="ST抑郁值",col="#017BA8",border="white")

#最高运动ST段的斜率
barplot(table(a$slope),xlab="最高运动ST段的斜率" ,main=NULL,col="#017BA8",border="white")

#萤光显色的主要血管数目
barplot(table(a$ca),xlab="血管数目" ,main=NULL,col="#017BA8",border="white")

#地中海贫血，0 =正常；1 =固定缺陷；2 =可逆缺陷
barplot(table(a$thal),xlab="地中海贫血，0 =正常；1 =固定缺陷；2 =可逆缺陷" ,main=NULL,col="#017BA8",border="white")
#！！！！！上面这个数据有异常，建议删除这个列！！！！！！！！！！


a$age = as.factor(a$age)
a$sex = as.factor(a$sex)
a$cp = as.factor(a$cp)
a$fbs = as.factor(a$fbs)
a$restecg = as.factor(a$restecg)
a$thalach = as.factor(a$thalach)
a$exang = as.factor(a$exang)
a$oldpeak = as.factor(a$oldpeak)
a$slope = as.factor(a$slope)
a$ca = as.factor(a$ca)
a$thal = as.factor(a$thal)
a$target = as.factor(a$target)
summary(a)
#以上数据统计分析


a$credit=log(a$credit)
hist(a$credit,xlab="对数授信额度", ylab = "频数",main=NULL)

a$Z1=1*(a$loan>0)
a$Z2=a$loan
a[a$loan>0,]$Z2=log(a[a$loan>0,]$Z2)
a[1:5,]
mean(a$Z1)
a2=a[a$Z1==1,]
hist(a2$Z2,xlab="对数房贷月供", ylab = "频数",main=NULL)


tab=table(a$history)
barplot(tab,xlab="历史逾期次数", ylab = "频数",main=NULL)

tab=table(a$accounts)
barplot(tab,xlab="信用卡开户数", ylab = "频数",main=NULL)

mu1=tapply(a$Y1,a$gender,mean)
mu2=tapply(a$Y1,a$usage,mean)
mu3=tapply(a$Y1,a$Z1,mean)
mu1
mu2
mu3

par(mfrow=c(1,3))
boxplot(credit~Y1,data=a,ylab="对数授信额度",xlab="是否逾期",names=c("非逾期","逾期"))
boxplot(history~Y1,data=a,ylab="历史逾期次数",xlab="是否逾期",names=c("非逾期","逾期"))
boxplot(accounts~Y1,data=a,ylab="信用卡开户数",xlab="是否逾期",names=c("非逾期","逾期"))


par(mfrow=c(1,1))
a1=a[a$loan>0,]
boxplot(Z2~Y1,data=a1,ylab="对数月供",xlab="是否逾期",names=c("非逾期","逾期"))


aa=a[a$Y1==1,]
aa$sex=1*(aa$gender=="男性")


par(mfrow=c(1,3))
plot(tapply(aa$sex,aa$Y2,mean),type="b",ylab="男性占比",xlab="逾期严重程度",ylim=c(0,1))
plot(tapply(aa$usage,aa$Y2,mean),type="b",ylab="正常使用率占比",xlab="逾期严重程度",ylim=c(0,1))
plot(tapply(aa$Z1,aa$Y2,mean),type="b",ylab="房贷占比",xlab="逾期严重程度",ylim=c(0,1))

par(mfrow=c(2,2))
boxplot(credit~Y2,data=aa,ylab="对数授信额度",xlab="逾期严重程度")
boxplot(history~Y2,data=aa,ylab="历史逾期次数",xlab="逾期严重程度")
boxplot(accounts~Y2,data=aa,ylab="信用卡开户数",xlab="逾期严重程度")
aa1=aa[aa$loan>0,]
boxplot(Z2~Y2,data=aa1,ylab="对数月供",xlab="逾期严重程度")

model.full=glm(Y1~gender+usage+credit+Z1+Z2+history+accounts,
               family=binomial(link=logit),data=a)
summary(model.full)
10665.2-8924.5
1-pchisq(1740.7,df=7)

model.aic=step(model.full,trace=F)
summary(model.aic)
10665.2-8925.1
1-pchisq(1740.1,df=6)

ss=length(a[,1])
model.bic=step(model.full,trace=F,k=log(ss))
summary(model.bic)
10665.2-8927.9
1-pchisq(1737.3,df=5)

library(pROC)
pred.full=predict(model.full,data=a)
pred.aic=predict(model.aic,data=a)
pred.bic=predict(model.bic,data=a)

roc.full=roc(a$Y1,pred.full)
roc.aic=roc(a$Y1,pred.aic)
roc.bic=roc(a$Y1,pred.bic)

print(c(roc.full$auc,roc.aic$auc,roc.bic$auc))
par(mfrow=c(1,3))
plot(roc.full,main="全模型")
plot(roc.aic,main="AIC模型")
plot(roc.bic,main="BIC模型")


library(MASS)
probit.full=polr(as.factor(Y2)~gender+usage+credit+Z1+Z2+history+accounts,method="probit",Hess=T,data=aa)
summary(probit.full)
tab = as.data.frame(coefficients(summary(probit.full))) 
tab$p.value = round(2*(1-pnorm(abs(tab$`t value`))),3)
tab
probit.null = polr(as.factor(Y2)~1,method="probit",Hess=T,data=aa)
summary(probit.null)
12802.75 - 12612.04
1-pchisq(190.71,df=7)


probit.aic=step(probit.full,trace=F)
summary(probit.aic)
tab = as.data.frame(coefficients(summary(probit.aic))) 
tab$p.value = round(2*(1-pnorm(abs(tab$`t value`))),3)
tab
12802.75 - 12614.12 
1-pchisq(188.63,df=5)

ss2=length(aa[,1])
probit.bic=step(probit.full,trace=F,k=log(ss2))
summary(probit.bic)
tab = as.data.frame(coefficients(summary(probit.bic))) 
tab$p.value = round(2*(1-pnorm(abs(tab$`t value`))),3)
tab
12802.75 - 12621.05 
1-pchisq(181.7,df=3)



#0-1模型预测
new = data.frame(gender="男性",usage=1,credit=log(20000),loan=4000,
                 history=4,accounts=3,Z1=1,Z2=log(4000))
pred=predict(model.bic,newdata=new)
exp(pred)/(1+exp(pred))
dat = data.frame(prediction = exp(predict(model.bic,a))/(1+exp(predict(model.bic,a)))) 
summary(dat)


#定序回归模型预测
predict(probit.bic,newdata=new)
```
