**NASA Near-Earth Objects classification models**
To what extent can the physical and orbital characteristics of near-Earth objects predict whether they could potentially be hazardous to Earth, and how do the models covered compare in their performance?

Developed using R Studio

Data from https://www.kaggle.com/datasets/adityaramachandran27/nasa-near-earth-objects-information?resource=download
Contains 24000 observations across 18 variables.

Investigate how effectively statistical, machine learning and deep learning classification methods can predict whether a near-Earth object is classified as potentially hazardous using the features and characteristics of the object. 
Using 5 different machine learning and deep learning models: 
- Logistic Regression
- Linear Discriminant Analysis
- Support Vector Machine
- Random Forest
- Deep Learning
I have chosen to compare 5 models in this project as I wanted to see in action the predictive ability of the 5 main models covered in the course content.

The R code file in this repository is the code to run to conduct the full analysis including Exploratory Data Analysis, training the models, and testing the models on unseen data. There is also a section at the end of the code that allows users to input attributes of an asteroid and find out what the probability is of that asteroid being hazardous or not. 
All code to install and load the necessary packages is at the start of the R code.

The NASA Near-Earth Objects.csv is the downloaded file of the dataset.
