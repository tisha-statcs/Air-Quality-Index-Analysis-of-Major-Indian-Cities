# Air-Quality-Index-Analysis-of-Major-Indian-Cities
Indian Air Quality Analysis App

This Shiny application provides an interactive exploratory data analysis (EDA) of air quality data from major Indian cities. It allows users to visualize seasonal trends, daily patterns, intra-city variability, toxic compound relationships, and long-term AQI evolution.

	Requirements To run this application, 
		you will need:R and RStudio (recommended) installed on your computer.
		The following R packages:
			shiny
			ggplot2
			dplyrgg
			corrplot
		You can install any missing packages by running this command in your R console:
			install.packages(c("shiny", "ggplot2", "dplyr", "ggcorrplot"))


How to Run the App
1. File Setup

Before you can run the app, you must place all the required files in a single folder. 
Create a new folder for your project (e.g., AirQualityApp).
Save the application code as app.R inside this folder.Place the required data files into the exact same folder. 

You must include these four files:
1. city_hour_clean.csv
2. city_day_clean.csv
3. station_day_clean.csv
4. station_hour_clean.csv

Your folder structure must look like this:

AirQualityApp/
├── app.R
├── city_hour_clean.csv
└── city_day_clean.csv
├── station_hour_clean.csv
└── station_day_clean.csv


The app will not work if the CSV files are not in the same directory as app.R.

2. Launching the App

There are two common ways to launch the app:

Method 1: Using RStudio (Recommended)
	. Open the app.R file in RStudio.
	. A "Run App" button will appear at the top of the script editor. Click the Run App button. 
	. The application will launch in a new window or in the RStudio Viewer pane.

Method 2: Using the R Console
	. Open your R console (either in RStudio or a standard R terminal).
	. Set your working directory to the folder you created in Step 1.# Example (replace with your actual path): setwd("C:/Users/YourName/Documents/AirQualityApp")


Run the following command:shiny::runApp()

This command tells Shiny to look for an app.R file in the current directory and launch it.
