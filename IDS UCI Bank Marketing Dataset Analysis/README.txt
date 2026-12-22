IDS FINAL LAB EXAM - BANK MARKETING DATASET
==========================================
Topic: Statistical Analysis of Bank Customer Behavior Using R

FILES
  main.R         : All four required methods in one R script
  bank-full.csv  : Original UCI dataset (45,211 rows, 17 columns)
  README.txt     : Run instructions and expected results

HOW TO RUN IN RSTUDIO
1. Extract the ZIP and open main.R in RStudio.
2. Select Session > Set Working Directory > To Source File Location.
3. Run the following command in the R console:
   source("main.R")
   Or click Source in the script editor.

HOW TO RUN IN AN ONLINE R COMPILER
1. Upload bank-full.csv into the compiler's working directory.
2. Paste the entire main.R code into the editor and click Run.
   If the compiler supports uploading R files, upload both files
   and execute source("main.R"). A compiler without file upload
   support cannot read the local CSV directly.

HOW TO RUN FROM TERMINAL (R installed and on PATH)
Open the extracted IDS_Bank_Marketing_R folder in a terminal:
   Rscript main.R

No additional R packages or internet connection are needed once
R and the files are available. The original dataset uses semicolons.

EXPECTED RESULTS (independent reference calculations)
1. Dataset dimensions: 45211 rows x 17 columns
2. Pearson correlation (age vs balance): 0.09778274
   Interpretation: weak positive linear relationship.
3. ANOVA (balance vs job): F = 43.00778, p about 5.71e-94.
   At least one group mean differs under the ANOVA assumptions.
   R may display the p-value as < 2e-16.
4. Pearson Chi-square (housing vs y): X-squared = 875.6937,
   df = 1, p about 1.89e-192 (R may print < 2.2e-16).
   Housing loan status and deposit subscription are associated.
5. Mutual Information (education vs y): 0.002598183 nats.
   The measured dependence is small; MI is not a p-value.

NOTES
- y indicates whether the customer subscribed to a term deposit.
- ANOVA and Chi-square use the usual test assumptions; this is a
  basic lab exercise, not a complete statistical validation study.
- No missing NA values were found. Original "unknown" category
  values are retained, and no rows or columns are removed.
- The code follows the notes' simple assignment (<-), data frame
  access ($), factor(), print(), head(), dim() and str() examples.
  See Mid-Term Notes pages 50, 77, 79 and the Factors section;
  Final-Term Notes pages 6 and 8 for correlation and method choice.
  The exact four-method R implementation is an addition for the exam.
- Reference results were checked independently using Python/SciPy;
  an R runtime was not available for a direct execution test.

DATASET SOURCE
UCI Machine Learning Repository - Bank Marketing
https://archive.ics.uci.edu/dataset/222/bank+marketing
Original bank-full.csv from the supplied archive, unchanged.
