#1) Loading the Data Set
    titanic_or=read.csv("train.csv",na.strings=c(""))
    titanic_test = read.csv("test.csv",na.strings=c(""))

#2) Preparing the data for analysis
###2.1.1)Loading the required packages
    library(caret)
    library(ROCR)
    library(Amelia)
    library(dplyr)

###2.1.2)We form a subset of the given training set without the Survived Variable
    titanic_ori = select(titanic_or,PassengerId,Pclass ,Name, Sex, Age,SibSp,Parch,Ticket,Fare,Cabin,Embarked)

###2.1.3)We bind the new subset data set and the give test set using the rbind function
    full = rbind(titanic_ori,titanic_test)
    titanic_ori = full


### 2.1.4)Plots to understand the data
    1)
    missmap(titanic_ori, main="Entire Titanic Data - Missings Map",col = c("green","brown"),legend=FALSE,) 
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img1.png)

    2)
    barplot(table(titanic_ori$Pclass),main = "BarPlot-titanic_ori$Pclass", names.arg =        c("First","Second","Third"),col="beige")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img2.png)
  
    3)
    barplot(table(titanic_ori$Sex), main="BarPlot-titanic_ori$Sex", names.arg = c("Female",",Male"),col="grey")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img3.png)

    4)
    barplot(table(titanic_ori$Age),main="BarPlot-titanic_ori$Age",col="blue")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img4.png)

    5) 
    hist((titanic_ori$Age),main="Histogram - titanic_ori$Age",col="blue")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img5.png)

    6)
    barplot(table(titanic_ori$SibSp), main="Barplot-SibSp (siblings and spouse aboard)", 
        col="darkblue")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img6.png)

    7) 
    barplot(table(titanic_ori$Parch), main="BarPlot - Parch (parents and kids aboard)", 
        col="gray50")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img7.png)

    8) 
    hist(titanic_ori$Fare, main="Histogram - Fare (fee paid for ticket[s])", xlab = NULL, 
     col="darkgreen")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img8.png)

    9)
    barplot(table(titanic_ori$Embarked), 
    names.arg = c("Cherbourg", "Queenstown", "Southampton"),
    main="BarPlot - Embarked (port of embarkation)", col="sienna")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img9.png)          
    10)
    mosaicplot(titanic_or$Pclass ~ titanic_or$Survived, 
    main="MosaicPlot - Passenger Fate by Traveling Class", shade=FALSE, 
    color=TRUE, xlab="Pclass", ylab="Survived")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img10.png)

    11) 
    mosaicplot(titanic_or $Sex ~ titanic_or $Survived, 
    main="MosaciPlot - Passenger Fate by Gender", shade=FALSE, color=TRUE, 
    xlab="Sex", ylab="Survived")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img11.png)

    12)
    mosaicplot(titanic_or$Embarked ~ titanic_or$Survived, 
    main="MosaicPlot - Passenger Fate by Port of Embarkation",
           shade=FALSE, color=TRUE, xlab="Embarked", ylab="Survived")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img12.png)

    13)
    boxplot(titanic_or$Age ~titanic_or$Survived, 
        main="BoxPlot - Passenger Fate by Age",
        xlab="Survived", ylab="Age")
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img13.png)

##2.2)Replacing the missing Age values
    summary(titanic_ori)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img14.png)

### 2.2.1) The missing ages in 1st class are assigned median value of the ages of people in 1st class
    na_index1_1 =  which(titanic_ori$Pclass==1)
    na_index1 = which(titanic_ori$Pclass==1 & is.na(titanic_ori$Age)) 
    median_age_1=median(titanic_ori$Age[na_index1_1],na.rm=TRUE)
    titanic_replace = titanic_ori
    titanic_replace$Age[na_index1] = median_age_1
    titanic_ori = titanic_replace

###2.2.2)Similarly, missing ages in 2nd class are assigned median value of the ages of people in 2nd class
    na_index1_2 =  which(titanic_ori$Pclass==2)
    na_index2 = which(titanic_ori$Pclass==2 & is.na(titanic_ori$Age)) 
    median_age_2=median(titanic_ori$Age[na_index1_2],na.rm=TRUE)
    titanic_replace = titanic_ori
    titanic_replace$Age[na_index2] = median_age_2
    titanic_ori = titanic_replace


###2.2.3)Again, missing ages in 3rd class are assigned median value of the ages of people in 3rd class
    na_index1_3 =  which(titanic_ori$Pclass==3)
    na_index3 = which(titanic_ori$Pclass==3 & is.na(titanic_ori$Age)) 
    median_age_3=median(titanic_ori$Age[na_index1_3],na.rm=TRUE)
    titanic_replace = titanic_ori
    titanic_replace$Age[na_index3] = median_age_3
    titanic_ori = titanic_replace

##2.3) Replacing the outlier fares with the median values
    ind = which(titanic_ori$Fare<500)
    ind1 = which(titanic_ori$Fare>500)
    median=median(titanic_ori$Fare[ind],na.rm=TRUE)
    titanic_replace = titanic_ori
    titanic_replace$Fare[ind1] = median
    ind3 = which(is.na(titanic_ori$Fare)) 
    titanic_replace$Fare[ind3] = median
    titanic_ori = titanic_replace

##2.4) Embarked has two missing values. Since majority belong to Southampton (S), we assign the missing values with 'S' value
    titanic_ori$Embarked[which(is.na( titanic_ori$Embarked))] <- 'S'
    summary(titanic_ori)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img15.png)
##2.5) There are a number of different titles associated with the names listed.
    head(titanic_ori$Name,15)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img16.png)

###So we separate the titles from all the names and deduce possible information
    titanic_ori$Title <- gsub('(.*, )|(\\..*)', '', titanic_ori$Name)

    table(titanic_ori$Sex, titanic_ori$Title)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img21.png)

    rare_title <- c('Dona', 'Lady', 'the Countess','Capt', 'Col', 'Don', 
                'Dr', 'Major', 'Rev', 'Sir', 'Jonkheer')

    titanic_ori$Title[titanic_ori$Title == 'Mlle']        <- 'Miss' 
    titanic_ori$Title[titanic_ori$Title == 'Ms']          <- 'Miss'
    titanic_ori$Title[titanic_ori$Title == 'Mme']         <- 'Mrs' 
    titanic_ori$Title[titanic_ori$Title %in% rare_title]  <- 'Rare Title'

    as.factor(titanic_ori$Title)

### Remember, in the begining we combined both training set and test set to obtain a combined data set. Now, we split this combined data set back into training set and test set by the same row ratio. And we assign the Survived column which we had remove from the training set using the dplyr package, back into the training set.
    
    titanic_ori = titanic_ori[1:891,]
    titanic_test = titanic_ori[892:1309 , ]
    Survived = titanic_or$Survived   
    titanic_ori$Survived =Survived

#3)Prediction

##3.1) Splitting the training set into training set and test set
    set.seed(567)
###Now we split the training set into training set and test set in 80:20 ratio so that we can calculate the accuracy, specificity and sensitivity which are the measures used to determine how well a model is doing

    index_train=sample(1:nrow(titanic_ori),8/10* nrow(titanic_ori))
    training_set <- titanic_ori[index_train, ]
    test_set = titanic_ori[-index_train, ]

##3.2)Prediction models
###1st model
    model1 = glm(Survived ~ Sex+Pclass+SibSp+Title,data = training_set, family="binomial")
    summary(model1)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img17.png)
  
###2nd model
    model1 = glm(Survived ~ Pclass+Sex+Age+SibSp+Parch+Fare+Embarked+Title,data = training_set,   family="binomial")
    summary(model1)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img18.png)  
   
###3rd model
    model1 = glm(Survived ~ Pclass+Age+SibSp+Parch+Fare+I(Embarked=="S")+I(Title=="Mr")+I(Title=="Rare Title"),data = training_set, family="binomial")
    summary(model1)
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img19.png)

##3.3)Prediction
    testpred_model_1 = predict(model1,newdata =test_set,type="response")
    range(testpred_model_1)
[1] 0.01714922 0.97459024

###Binary classification of the predicted values using a threshold value
    pred=ifelse(testpred_model_1>0.55,1,0)

### Building the confusion matrix
    conf = table(test_set$Survived,pred)
    conf
![](https://github.com/anagar20/Titanic-Machine-Learning-from-Disaster/blob/master/Images/img20.png)

### Calculating the accuracy of the built model
    acc <- sum(diag(conf)) / nrow(test_set)
    acc
[1] 0.8156425

#4)Submission
    pred=ifelse(testpred_model_1>0.55,1,0)

    submission <- data.frame(PassengerID = titanic_test$PassengerId, Survived = pred)

    write.csv(submission, file = 'Submission', row.names = F)
   ####A csv file will be created with the predictions in the folder containing the data sets (Training/test sets)