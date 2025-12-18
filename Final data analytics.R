#### D A T A    C L E A N I N G    P R O J E C T ####

##### ΕΡΩΤΗΜΑ 1 #####

# Αρχικά, εισάγουμε τα δεδομένα μέσω της εντολής "read.table" καθώς τα δεδομένα μας προέρχονται από ένα .txt αρχείο. 
# Επιπλέον, επιλέγουμε την παράμετρο "header"  να είναι True καθώς στο αρχείο περιλαμβάνονται και τα ονόματα των στηλών καθώς και 
# την παράμετρο "na.strings" να ισούται με  "*" για να δηλώσουμε τον τρόπο με τον οποίοείναι καταχωρημένες οι ΝΑ τιμές στο σύνολο δεδομένων.
# Με το αριστερό σκέλος δηλώνουμε πως θα αποθηκευτεί και θα "καλούμε" στη συνέχεια το σύνολο δεδομένων.

Data1=read.table("C:/Users/Thanos/Desktop/Data cleaning project/data.txt",header = T,na.strings ="*")

# Για να ελένξουμε τον τύπο των μεταβλητών χρησιμοποιούμε την εντολή "str".

str(Data1)


##### ΕΡΩΤΗΜΑ 2 #####

# Η ζητούμενη αλλαγή στον τύπο τον μεταβλητών θα γίνει με την εντολή "factor", δηλώνωντας ποια είναι τα επίπεδα
# με την παράμετρο "levels" και τις επτικέτες με την παράμετρο "labels" για κάθε (αντίστοιχο) επίπεδο της μεταβλητής.
# Το αριστερό σκέλος των παρακάτω ισοτήτων το χρησιμοποιούμε για να αποθηκεύσουμε 
# τις αλλαγές που θέλουμε στο σύνολο δεδομένων. 

Data1$COR=factor(Data1$COR,levels =c(0,1),labels = c("NO","YES"))


Data1$NE=factor(Data1$NE,levels =c(0,1),labels = c("NO","YES"))


##### ΕΡΩΤΗΜΑ 3 #####

# Αρχικά, εφαρμόζουμε την εντολή "apply" για την λίστα "is.na(Data1)" και
# δηλώνουμε ότι θέλουμε να εφαρμόσουμε την συνάρτηση "sum" για την πρώτη "1" διάσταση, 
# δηλαδή τις γραμμές. Επειδή η λίστα "is.na(Data1)" θα αποτελείται από TRUE και FALSE άρα 1 και 0 αντίστοιχα,
# εφαρμόζοντας τη συνάρτηση "sum" θα πάρουμε το πλήθος των ΝΑs ανά γραμμή. 
# Έπειτα, μέσω της εντολής "which" κάνουμε ένα λογικό έλεγχο για να ελένζουμε ποιες γραμμές
# ικανοποιούν το ζητούμενο μας. Δηλαδή ποιες γραμμές έχουν τουλάχτιστον 2 NAs.
# Τέλος, με την εντολή "Data1[-which(apply(is.na(Data1), 1, sum)>=2),]" αφαιρούμε τις γραμμές αυτές.
# Το αριστερό σκέλος της παρακάτω ισοτήτας το χρησιμοποιούμε για να αποθηκεύσουμε 
# τις αλλαγές που θέλουμε στο σύνολο δεδομένων. 


Data1=Data1[-which(apply(is.na(Data1), 1, sum)>=2),]


##### ΕΡΩΤΗΜΑ 4 #####

# Κάνουμ τη ζητούμενη αριθμητική αλλαγή στη μονάδα μέτρηση διαιρόντας με το 10.764. 
# Το αριστερό σκέλος των παρακάτω ισοτήτων το χρησιμοποιούμε για να αποθηκεύσουμε 
# τις αλλαγές που θέλουμε στο σύνολο δεδομένων.

Data1$SQFT=Data1$SQFT/10.764

# Στη συνέχεια παραθέτουμε τον κώδικα που χρειάζεται για να κάνουμε αλλαγή στο όνομα της στήλης.
# χρησιμοποιούμε την εντολή "which(colnames(Data1)=="SQFT")" για να δούμε σε ποιά θέση του
# διανύσματος "colnames(Data1)" όλων των ονομάτων των στηλών είναι αποθηκευμένη η μεταβλητή. 
# Έπειτα, στο δεξί μέλος της παρακάτω ισότητας ορίζουμε το νέο όνομα που θέλουμε να έχει.


colnames(Data1)[which(colnames(Data1)=="SQFT")]="SQM"

##### ΕΡΩΤΗΜΑ 5 #####
#Αρχικά, εξετάζουμε ποιες από τις μεταβλητές δεν έχουν κάποια καταχώρηση.
which(complete.cases(Data1$PRICE)==F)
which(complete.cases(Data1$SQM)==F)
which(complete.cases(Data1$AGE)==F)
which(complete.cases(Data1$FEATS)==F)
which(complete.cases(Data1$NE)==F)
which(complete.cases(Data1$COR)==F)
which(complete.cases(Data1$TAX)==F)
#Παρατηρούμε ότι οι μεταβλητές AGE και TAX έχουν ΝΑ τιμές και αυτές θα πρέπει να προσδιορίσουμε.
#Έπειτα, αφαιρούμε από το σύνολο δεδομένων μας τις κατηγορικές μεταβλητές και
#και τις γραμμές που έχουν NA καταχωρήσεις.Ονομάζουμε το νέο σύνολο δεδομένων που θα προκύψει
# ως OData1.  
OData1=na.omit(Data1)[,-c(5,6)]
# Για τις μεταβλητές που έμειναν  θεωρούμε τα ιστογράμματα τους και βλέπουμε αν η κατανομή 
# τους πλησιάζει την κανονική κατανομή. 
par(mfrow=c(2,3))
hist(OData1$PRICE,main="",xlab="price")
hist(OData1$SQM,main="",xlab="sqm")
hist(OData1$FEATS,main="",xlab="feats")
hist(OData1$TAX,main="",xlab="tax")
hist(OData1$AGE,main="",xlab="age")
mtext("Histograms of variables",side=3,outer=T,line=-3)
#Έπειτα κάνουμε τους κατάλληλους μετασχηματισμούς για να βελτιωθεί η παραπάνω εικόνα.
OData1$PRICE=(OData1$PRICE)^1/6
OData1$SQM=sqrt(OData1$SQM)
OData1$AGE=log(OData1$AGE)
OData1$FEATS=sqrt(OData1$FEATS)


#  ΓΙΑ ΤΗ ΜΕΤΑΒΛΗΤΗ AGE #

#Τρέχουμε το γραμμικό μοντέλο που έχει ως ανεξάρτητες μεταβλητές όλες τις μεταβλητές
# εκτός απο το AGE.

lm1=lm(AGE~.,data=OData1 )
summary(lm1)

# Για να δούμε εαν ικανοποιούνται οι υπθέσεις του μοντέλου εκτελούμε την παρακάτω εντολη η οποία προέρχεται
# απο τη συνάρτηση που δημιουργήσαμε. 
load("lmtest.rda")
lmtest(lm1)

# Δυο άλλα tests για την ανεξαρτησία
library(randtests)
runs.test(rstandard(lm1))

acf(rstandard(lm1))

#Αντικατάσταση- Αντίστροφος Μετασχηματισμός.

for(i in which(complete.cases(Data1$AGE)==F)){
  d1=data.frame(PRICE=((Data1$PRICE)^1/6)[i],SQM=sqrt(Data1$SQM)[i],
                FEATS =sqrt(Data1$FEATS)[i], TAX=Data1$TAX[i])
  Data1$AGE[i]=round(exp(predict(lm1,newdata = d1,interval  = "prediction")[1]))}



#  ΓΙΑ ΤΗ ΜΕΤΑΒΛΗΤΗ TAX #

#Τρέχουμε το γραμμικό μοντέλο που έχει ως ανεξάρτητες μεταβλητές όλες τις μεταβλητές
# εκτός απο το TAX.

lm2=lm(TAX~.,data=OData1 )
summary(lm2)

# Για να δούμε εαν ικανοποιούνται οι υπθέσεις του μοντέλου εκτελούμε την παρακάτω εντολη η οποία προέρχεται
# απο τη συνάρτηση που δημιουργήσαμε.
load("lmtest.rda")
lmtest(lm2,n=4)

#Αντικατάσταση- Αντίστροφος Μετασχηματισμός.

for(i in which(complete.cases(Data1$TAX)==F)){
  d1=data.frame(PRICE=((Data1$PRICE)^1/6)[i],SQM=sqrt(Data1$SQM)[i],
                FEATS =sqrt(Data1$FEATS)[i], AGE=log(Data1$AGE)[i])
  Data1$TAX[i]=round(predict(lm2,newdata = d1,interval  = "prediction")[1])}


#### DESCRIPTIVE STATISTICS AND VISUALIZATION####

##### ΕΡΩΤΗΜΑ 1 #####

attach(Data1)

#Για τις αριθμητικές μεταβλητές.
stats=matrix(NA,5,5)
colnames(stats)=c("Mean","Median","Standard Deviation","Min","Max")
rownames(stats)=c("PRICE","SQM","AGE","FEATS","TAX")
stats[1,1]=round(mean(PRICE),2);stats[1,2]=round(median(PRICE),2)
stats[1,3]=round(sd(PRICE),2);stats[1,4]=round(min(PRICE),2)
stats[1,5]=round(max(PRICE),2)


stats[2,1]=round(mean(SQM),2);stats[2,2]=round(median(SQM),2)
stats[2,3]=round(sd(SQM),2);stats[2,4]=round(min(SQM),2)
stats[2,5]=round(max(SQM),2)

stats[3,1]=round(mean(AGE),2);stats[3,2]=round(median(AGE),2)
stats[3,3]=round(sd(AGE),2);stats[3,4]=round(min(AGE),2)
stats[3,5]=round(max(AGE),2)

stats[4,1]=round(mean(FEATS),2);stats[4,2]=round(median(FEATS),2)
stats[4,3]=round(sd(FEATS),2);stats[4,4]=round(min(FEATS),2)
stats[4,5]=round(max(FEATS),2)

stats[5,1]=round(mean(TAX),2);stats[5,2]=round(median(TAX),2)
stats[5,3]=round(sd(TAX),2);stats[5,4]=round(min(TAX),2)
stats[5,5]=round(max(TAX),2)

#Για τις κατηγορικές μεταβλητές.
table(NE)

table(COR)
# Ο ζητούμενος πίνακας συχνοτήτων.
relta=round(table(FEATS)/length(FEATS),2)


##### ΕΡΩΤΗΜΑ 2 #####

#Χρησιμοποιούμε την εντολη για να πάρουμε τα ζητούμενα αποτελέσματα.
library(PerformanceAnalytics)
chart.Correlation(Data1[,-c(5,6)])


##### ΕΡΩΤΗΜΑ 3 #####
#Αρχικά, δημιουργούμε τους πίνακες συχνοτήτων.
tne=round(table(NE)/length(NE),2)
tcor=round(table(COR)/length(COR),2)
tfeats=round(table(FEATS)/length(FEATS),2)

#Μέσω της εντολής par δημιουργούμε το ζητούμενο πολλαπλό γράφημα.
par(mfrow=c(1,3))
barplot(tne,main = "North East",col = c("red","green"))
barplot(tcor,main = "Corner",col = c("Blue","Yellow") )
barplot(tfeats,main="Number of Feats",col=2:10)


##### ΕΡΩΤΗΜΑ 4 #####

#Χρησιμοποιούμε την εντολή par για να δημιουργήσουμε ένα πολλαπλό γράφημα.
#Έπειτα ημιουργούμε τα ζητούμενα boxplots και προσθέτουμε τον ζητούμενο τίτλο.
par(mfrow=c(1,2))
boxplot(PRICE~NE,xlab = "North East",col=c("red","green"))
boxplot(PRICE~COR,xlab="Corner House",col=c("yellow","brown"))
mtext("Boxplots of PRICE for the categorical variables",side = 3,line = - 2,
      outer = TRUE,col="blue")

##### ΕΡΩΤΗΜΑ 5 #####

# ΓΙΑ ΤΗ ΜΕΤΑΒΛΗΤΉ ΝΕ#
round(mean(Data1[which(NE=="YES"),]$PRICE),2)
round(mean(Data1[which(NE=="NO"),]$PRICE),2)

#Θα δημιουργήσουμε το παρακάτω πολλαπλό γράφημα για να δούμε
# αν η μεταβλητή PRICE ανα την ΝΕ μας δημιουργεί δείγματα που 
#ακολουθούν την κανονική κατανομή.
par(mfrow=c(1,2))
hist(Data1[which(NE=="YES"),]$PRICE,main = "North East",xlab="",cex=0.2,col = 1:12)
hist(Data1[which(NE=="NO"),]$PRICE,main = "NON-North East",xlab="",col = 1:12,cex=0.2)
mtext("Histograms of price grouped by NE",side = 3,line = - 1,outer=TRUE,cex=1.3)

#Από το παραπάνω διάγραμμα είναι φανερό ότι δεν έχουμε την υπόθεση της κανονικής κατανομής.
# Οπότε θα χρησιμοποιήσουμε το wilcox.test για να δούμε αν οι μέσες τιμές είναι στατιστικά ίσες.
wilcox.test(Data1[which(NE=="YES"),]$PRICE,Data1[which(NE=="NO"),]$PRICE)


#Άρα είναι στατιτικά ίσες. 

# ΓΙΑ ΤΗ ΜΕΤΑΒΛΗΤΉ COR#
#Ανάλογα πράτουμε και για αυτή την περίπτωση.

round(mean(Data1[which(COR=="YES"),]$PRICE),2)
round(mean(Data1[which(COR=="NO"),]$PRICE),2)

#Θα δημιουργήσουμε το παρακάτω πολλαπλό γράφημα για να δούμε
# αν η μεταβλητή PRICE ανα την COR μας δημιουργεί δείγματα που 
#ακολουθούν την κανονική κατανομή.
par(mfrow=c(1,2))
hist(Data1[which(COR=="YES"),]$PRICE,main = "Corner",xlab="",cex=0.2,col =2:13)
hist(Data1[which(COR=="NO"),]$PRICE,main = "NO Corner",xlab="",col = 1:12,cex=0.2)
mtext("Histograms of price grouped by COR",side = 3,line = - 1,outer=TRUE,cex=1.3)

#Από το παραπάνω διάγραμμα είναι φανερό ότι δεν έχουμε την υπόθεση της κανονικής κατανομής.
#Οπότε θα χρησιμοποιήσουμε το wilcox.test για να δούμε αν οι μέσες τιμές είναι στατιστικά ίσες.

wilcox.test(Data1[which(COR=="YES"),]$PRICE,Data1[which(COR=="NO"),]$PRICE)


##### ΕΡΩΤΗΜΑ 6 #####
#Αρχικά θα βρούμε το βαθμό ασυμετρίας για όλες τις ποσοτικές μεταβλητές. 
library(e1071)
M=matrix(NA,5,3)
rownames(M)=c("PRICE","SQM","AGE","FEATS","TAX")
colnames(M)=c("Skewness","Shapiro Test","  Log-Shapiro Test" )
M[1,1]=round(skewness(PRICE),3)
M[2,1]=round(skewness(SQM),3)
M[3,1]=round(skewness(AGE),3)
M[4,1]=round(skewness(FEATS),3)
M[5,1]=round(skewness(TAX),3)
M[1,2]=round(shapiro.test(PRICE)$p.value,3)
M[2,2]=round(shapiro.test(SQM)$p.value,3)
M[3,2]=round(shapiro.test(AGE)$p.value,3)
M[4,2]="-"
M[5,2]=round(shapiro.test(TAX)$p.value,3)
M[1,3]=round(shapiro.test(log(PRICE))$p.value,3)
M[2,3]=round(shapiro.test(log(SQM))$p.value,3)
M[3,3]=round(shapiro.test(log(AGE))$p.value,3)
M[4,3]="-"
M[5,3]=round(shapiro.test(log(TAX))$p.value,3)
M

#Αντικατάσταση στο dataset 

Data1$logPRICE=log(PRICE)
Data1$logSQM=log(SQM)
Data1$logAGE=log(AGE)
Data1$logTAX=log(TAX)
Data1=Data1[,-c(1:3,7)]
attach(Data1)

##### ΕΡΩΤΗΜΑ 7 #####


#Χρησιμοποιούμε την εντολη για να πάρουμε τα ζητούμενα αποτελέσματα.
library(PerformanceAnalytics)
chart.Correlation(Data1[,-c(2,3)])

#Χρησιμοποιούμε την εντολή par για να δημιουργήσουμε ένα πολλαπλό γράφημα.
#Έπειτα ημιουργούμε τα ζητούμενα boxplots και προσθέτουμε τον ζητούμενο τίτλο.
par(mfrow=c(1,2))
boxplot(logPRICE~NE,xlab = "North East",col=c("red","green"))
boxplot(logPRICE~COR,xlab="Corner House",col=c("yellow","brown"))
mtext("Boxplots of logPRICE for the categorical variables",side = 3,line = - 2,
      outer = TRUE,col="blue")


#### DATA  MINING ####
##### ΕΡΩΤΗΜΑ 1 #####
Data2=Data1[,-c(2,3)]
attach(Data1)
lm3=lm(logPRICE~.,data=Data2)
summary(lm3)

##### ΕΡΩΤΗΜΑ 2 #####
lm4=step(lm3,direction="both")
summary(lm4)

#Κάνουμε χρήση της συνάρτησης lmtest για να κάνουμε έλεγχω των υποθέσεων 
load("lmtest.rda")
lmtest(lm4)

##### ΕΡΩΤΗΜΑ 3 #####
#Δημιουργία της νέας κατηγορικής μεταβλητής.
Data1$catFEATS=ordered(cut(FEATS,breaks=c(0,3,7,11),
                           labels = c("Low","Moderate","High"),include.lowest =T))
attach(Data1)

#Μοντέλο ANOVA
aov1=aov(logPRICE~catFEATS,data=Data1)
#Εκτύπωση αποτελεσμάτων
summary(aov1)


##### ΕΡΩΤΗΜΑ 4 #####
#Μετασχηματισμός της ΝΕ σε αριθμητική.
Data3=Data1
Data3$nNE=as.numeric(Data1$NE)-1
#Αφαίρεση από το σύνολο δεδομένων για να μην υπάρχει δύο φορές.
Data3=Data3[,-2]
#Δημιουργία μοντέλου.
regmod=step(glm(nNE~.,data=Data3,family = "binomial"),direction = "both")
summary(regmod)

#Δημιουργία σύνολου δεδομένων πρόβλεψης.

new=data.frame(logPRICE=log(1200), logSQM=log(180), logAGE=log(15), 
               FEATS=5, COR="NO" ,logTAX=log(1000))
#Πρόβλεψη και μετασχηματισμός.
y=predict(regmod,new);prob=round(exp(y)/(1+exp(y)),2);prob


##### ΕΡΩΤΗΜΑ 5 #####

#Δημιουργία μοντέλου.
library(tree)

dt=tree(COR~.,data=Data1)
summary(dt)

#"Εκτύπωση" Δέντρου:
plot(dt,lwd=3,col="red")
text(dt,cex=0.6)
mtext("Decision tree for prediction of the corner",side=3,line=2,cex=0.7,co="blue")

#Πσοσοστό επιτυχίας
tab=table(Data1$COR,predict(dt,type = "class"))
perc=round((sum(diag(tab)))/(length(Data1$COR)),2)
perc
#Δημιουργία σύνολου δεδομένων πρόβλεψης.

new2=data.frame(logPRICE=log(1000), logSQM=log(150), logAGE=log(17), 
                FEATS=4, NE="YES" ,logTAX=log(800))

new2





