# Biodiversity monitoring course

Start with the [course outline](00_overview/00_outline.pdf). You can read the lecture PDFs on their own. To work through a practical, analyse a game or complete a class task, download the whole course and open it in RStudio.

## 1. Download the course

1.  Open the [course repository on GitHub](https://github.com/iandurbach/biodiversity-monitoring-course).
2.  Above the list of files, click the green **Code** button, then **Download ZIP**. You can download the course this way without installing Git.
3.  In your Downloads folder, find the ZIP file. On Windows, right-click it and choose **Extract All**. On a Mac, double-click it to extract it.
4.  Move the extracted folder somewhere you can find again, such as Documents. Open it and look for `biodiversity_monitoring.Rproj` beside the numbered course folders. Keep these files and folders together so the exercises can find their data.

## 2. Open the course in RStudio

1.  If you are new to R, install [R](https://cran.r-project.org/) for your operating system first, then install [RStudio Desktop](https://posit.co/download/rstudio-desktop/). R runs the calculations. RStudio is where you open scripts, run them and see the results. Both are free software.
2.  Double-click `biodiversity_monitoring.Rproj` in the extracted folder. If it asks which application to use, choose RStudio. You can also open RStudio, choose **File → Open Project**, and select that file.
3.  Find the **Files** tab, usually at the bottom right. You should see `00_overview`, `01_introduction` and the other course folders. This is the top level of the project.
4.  While connected to the internet, click `install_workshop_packages.R` in **Files**. The script opens in the editor. Click **Source** at the top of the editor to install the packages used in the course. This step can take a while. If R asks you to choose a download mirror, select one from the list.
5.  Look in the **Console** for the `>` prompt to return. If a package failed to install, keep the error message so your instructor can help. Once the packages are installed, you can start future sessions by opening the same project file.

## 3. Find a lecture or activity

Use the **Files** tab in RStudio or open the extracted folder on your computer. The folders are numbered in teaching order. Click a game or class task below to see the corresponding folder on GitHub. Open the same folder in your downloaded copy when you are ready to work.

| Folder | Topic | Game | Class task |
|----|----|----|----|
| `00_overview` | Course outline | — | — |
| `01_introduction` | Biodiversity monitoring and an introduction to R | — | [Explore penguin data in R](01_introduction/03_class_task) |
| `02_plot_sampling` | Plot sampling | [Count desert monitors in sampled plots](02_plot_sampling/03_game) | — |
| `03_occupancy` | Occupancy modelling | [Survey cups for hidden beans](03_occupancy/03_game) | [Estimate ibex occupancy](03_occupancy/04_class_task) |
| `04_sdms` | Species distribution modelling | — | [Model ibex distribution](04_sdms/03_class_task) |
| `05_distance_sampling` | Distance sampling | [Survey monitors along a transect](05_distance_sampling/03_game) | [Analyse line-transect data](05_distance_sampling/04_class_task) |
| `06_spatial_capture_recapture` | Spatial capture–recapture | [Simulate a camera-trap survey](06_spatial_capture_recapture/03_game) | [Estimate snow leopard density](06_spatial_capture_recapture/04_class_task) |
| `07_conclusion` | Course wrap-up | — | — |

**For lectures**, open the PDF in the numbered lecture folder. Modules 02–06 have a theory lecture followed by a practical. In module 01, start with `01_lecture_biodiversity`, then open `02_lecture_R`. Workshop participants can get the introductory R notes from their instructor. Where a Kyrgyz translation is available, the lecture’s `kyrgyz` subfolder contains both the slides in PDF format and their editable `.qmd` source. The English and Kyrgyz slides match in content as of 8 December 2026. When you change a slide, update both the English and Kyrgyz `.qmd` files.

**For games**, open the instructions in `03_game` first. Use the PDF if supplied. For the occupancy game, click `occupancy_game_instructions.qmd` in RStudio and scroll down to **Set up**. A `.qmd` file is an editable document that you can read directly. The game folders also contain the analysis scripts and example CSVs (tables of observations). For plot sampling, the scripts are in `03_game/code` and the completed examples are in `03_game/data`.

**For class tasks**, open the numbered `class_task` folder in the table. The `.R` file contains the exercise code and comments. Files ending in `_Rus.R` give the Russian version. In the introduction task, begin with `introduction_task.R` or `introduction_task_Rus.R`; the partial and solution scripts provide help if you get stuck.

The other module folders hold supporting materials. For example, `data` holds datasets, `code` holds additional scripts, `figures` and `images` hold illustrations, and `further_reading` holds background reading.

## 4. Run an exercise, one step at a time

1.  With the course project open, use **Files** to find the activity and click its `.R` script. For a first exercise, open `01_introduction → 03_class_task → introduction_task.R`.
2.  Read the first instruction in the editor. Lines starting with `#` are comments for you to read. The first command in the introduction task reads the penguin data into R.
3.  Some workshop scripts use older folder names in their file paths. Before running the introduction task, change `01_introduction/class_task/data/penguins.csv` to `01_introduction/03_class_task/data/penguins.csv` in the first `read.csv(...)` command. In other activities, match any `game/` or `class_task/` paths to the numbered folder shown in **Files**. Apply the change wherever that path occurs in the script.
4.  Click on a line of code and click **Run**, or press **Ctrl+Enter** on Windows or **Cmd+Enter** on a Mac. For a command that spans several lines, select the whole command and click **Run**. Work down the script in order. If an exercise asks you to write code, type your answer below the question and run it the same way.
5.  Look in the **Console** for printed answers, in **Environment** for datasets you have loaded, and in **Plots** for graphs. For example, after the penguin data load, click `penguins` in **Environment** to see the rows and columns. If R says it cannot find a file, check the project is open and compare the quoted path with the folders in **Files**.
6.  Save a script you have edited with **File → Save**. When you close RStudio, choose **Don't Save** if asked to save the *workspace image*. Your saved script will be there the next time you open the project.

------------------------------------------------------------------------

## Optional · Edit a course document and render it to PDF in RStudio

Use this section when you want to change a lecture or handout. The `.qmd` file is the editable original. **Render** runs the code in that file and builds a fresh PDF with your changes.

### Prepare RStudio for PDF output

Open the course project and install the workshop packages as described in section 2. PDF rendering also needs a LaTeX installation. If this is your first time making PDFs and your computer has no LaTeX installation, click in the RStudio **Console**, enter each line below, and press **Enter** after each one. Wait for the first command to finish before entering the second. You need an internet connection for this one-time setup.

``` r
install.packages("tinytex")
tinytex::install_tinytex()
```

When installation finishes, close RStudio and reopen `biodiversity_monitoring.Rproj`.

### Edit, render and check the PDF

1.  In **Files**, open the `.qmd` beside the PDF you want to update. For example, to edit the course outline, open `00_overview → 00_outline.qmd`. To edit a Kyrgyz lecture, open its source in the lecture’s `kyrgyz` folder.
2.  Find the heading or sentence you want to change and edit it in the document. For a wording change, leave the settings between the two `---` lines at the top and the blocks of R code as they are.
3.  Choose **File → Save**, then click **Render** at the top of the editor. If the menu offers several formats, choose **PDF** for a handout or **Beamer** for lecture slides. Some lectures fit models while rendering, so they may take several minutes.
4.  When rendering finishes, open the PDF with the same base name in the same folder (for example, `00_overview/00_outline.pdf`). Rendering replaces the previous PDF. Check the page or slide you edited, including any figures and page breaks, before sharing it.
5.  If rendering stops, look in the **Render** pane for the first error. A missing R package can be installed from **Tools → Install Packages**. If the error names a missing data file or image, check that it is still in the folder specified in the document. After correcting the issue, click **Render** again.
