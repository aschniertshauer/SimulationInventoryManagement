# Simulation Inventory Management

### Introduction/Overview

This repository collects all R scripts to realize an Inventory Management Simulation with R. Addtionally it contains - as quarto documents - descriptions of the background considered, the methods applied and the results achieved.

This is the new - and hopefully - final approach that builds upon earlier thinking and development. it has been done in **November 2026.**

The repository contains the following files:

Readme.md (this file) - a markdown document explaining in brief background/ goal of the project, and the raw data used for this it. Additionally it gives a short overview about the other files (Codebook.md, run-analysis.R and tidy.txt).

LICENSE - a markdown document with the terms of the license that applies.

### Project Background/ Goals and Raw Data

The project deals with data on experiments that have been carried out with a group of 30 volunteers . Each volunteer performed six activities (WALKING, WALKING_UPSTAIRS, WALKING_DOWNSTAIRS, SITTING, STANDING, LAYING) wearing a smartphone on the waist. Using its embedded accelerometer and gyroscope, sensor signals have been captured based on which a set of variables (features) has been calculated. The researchers have the data set randomly partitioned into two sets - a training and a test data set. Task of the project is to create one R script called run_analysis.R that\
1. Merges the training and the test sets to create one data set\
2. Extracts only the measurements on the mean and standard deviation for each measurement\
3. Uses descriptive activity names to name the activities in the data set\
4. Appropriately labels the data set with descriptive variable names\
5. From the data set in step 4, creates a second, independent tidy data set with the average of each variable for each activity and each subject

**Important:** Please note that the folder "Inertial Signals" will not be used as mean or standard deviation (worked out from the column names - the features) are not included in this preliminary data and this data set can therefore go.