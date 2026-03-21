### README CREATED WITH GEMINI ###


# MLB Swing Decision Simulator ⚾️

An interactive R Shiny application that evaluates Major League Baseball swing decisions using Statcast data, Expected Value (EV), and Weighted On-Base Average (wOBA). 

This project bridges the gap between traditional "eye-test" plate discipline and modern analytics by transforming every pitch into a mathematical decision.

## 📖 Overview

In modern baseball, the result of a swing (hit or out) is secondary to the quality of the decision to swing in the first place. This simulator allows users to step into the batter's box, view a probabilistically generated pitch based on real MLB data, and decide whether to **Swing** or **Take**. 

The app calculates the Expected Value of both choices based on the count, handedness matchup, and the pitch's location within the four Statcast Attack Zones (Heart, Shadow, Chase, Waste).

You can read the full breakdown of the math and methodology in my accompanying[ blog post: ]([url](https://medium.com/@isaac.ciravolo/to-swing-or-not-to-swing-a-shiny-app-plate-discipline-simulator-f1701a136a4c?postPublishedType=repub))

## ✨ Features

* **Probabilistic Pitch Generation:** Simulates pitches (type and location) based on historical MLB distribution for specific ball-strike counts and pitcher/batter handedness.
* **Statcast Zone Visualization:** Uses `ggplot2` to dynamically map and display the generated pitch over the 39 custom-defined Statcast Attack Zones.
* **Expected Value (EV) Engine:** Calculates the mathematical value of swinging (historical wOBA of contact in that zone) versus taking (probability-weighted wOBA of the resulting count).
* **Live Discipline Scoring:** Grades each user decision as "GOOD" or "BAD" based on the EV threshold and tracks an ongoing Plate Discipline Success Rate.

## 📊 Data & Methodology

The simulator relies on historical pitch-by-pitch data (`savant_data.csv`). The core engine utilizes:
1. **Attack Zones:** Plate coordinates (`plate_x`, `plate_z`) are mapped to Heart, Shadow, Chase, and Waste regions.
2. **wOBA Lookups:** The baseline value of every count is established using historical wOBA averages.
3. **The Golden Rule of Plate Discipline:** A swing is only graded as a "GOOD DECISION" if the EV of swinging is strictly greater than the EV of taking. 

## 🛠️ Installation & Usage

To run this application locally on your machine, you will need [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/) installed.

1. **Clone the repository:**
   ```bash
   git clone [https://github.com/yourusername/swing-decision-simulator.git](https://github.com/yourusername/swing-decision-simulator.git)
