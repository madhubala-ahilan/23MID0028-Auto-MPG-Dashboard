# 🚗 Auto MPG Data Visualization Dashboard

## 👩‍🎓 Author

**Madhubala A**
**Reg. No:** 23MID0028

---

## 📌 Project Overview

This project presents an **interactive data visualization dashboard** built using R Shiny to analyze the Auto MPG dataset.

The dashboard enables users to explore trends, comparisons, distributions, and relationships between vehicle attributes such as mileage (MPG), horsepower, weight, and more.

---

## 🌐 Live Application

🔗 https://madhubalaahilan.shinyapps.io/23MID0028-ADVT-DA/

---

## 📊 Features

* 📈 MPG trends over model years
* 🌍 Region-wise comparisons (USA, Europe, Japan)
* 🔢 Cylinder-based analysis
* 🔍 Interactive scatter plots with trend lines
* 📦 Distribution analysis (histogram & density)
* 🔗 Correlation heatmap
* 📋 Data explorer with filtering
* 🎛️ Dynamic filters (year, region, cylinders, MPG range)

---

## 🛠️ Technologies Used

* R
* Shiny
* ggplot2
* plotly
* dplyr
* shinydashboard
* DT
* corrplot

---

## 📂 Dataset

**Auto MPG Dataset**

The dataset includes:

* MPG (Miles Per Gallon)
* Horsepower
* Weight
* Acceleration
* Cylinders
* Origin (Region: USA, Europe, Japan)

---

## ⚙️ How to Run Locally

1. Clone the repository:

   ```bash
   git clone https://github.com/your-username/your-repo-name.git
   ```

2. Open the project in RStudio

3. Install required packages:

   ```r
   install.packages(c("shiny","ggplot2","dplyr","plotly","DT","shinydashboard","corrplot"))
   ```

4. Run the application:

   ```r
   shiny::runApp()
   ```

---

## 📁 Project Structure

```
project-folder/
│── app.R
│── auto-mpg.csv
│── README.md
```

---

## 🎯 Key Insights

* Fuel efficiency improved over the years
* Japanese cars generally have higher MPG
* Higher weight and horsepower reduce fuel efficiency
* Cylinder count significantly impacts MPG

---

## 📌 Notes

* Ensure `auto-mpg.csv` is in the same directory as `app.R`
* Developed as part of **CSI 3005 - Advanced Data Visualization Techniques**

---

## ⭐ Acknowledgment

This project was developed for academic evaluation and demonstrates practical implementation of interactive data visualization using R Shiny.

---
