library(data.table)

#Context:
#The data collected and cleaned in the previous step, corresponds
#to a fluorescence-based assay performed in 96-well plates. Each plate contains:
#- Blank wells (background signal)
#- Standard wells (known concentrations for calibration)
#- Sample wells (unknown concentrations to be measured)


#The theoretical volume dispensed into each well is 5 µL.
Vol_dispensed <- 5 # µL

# Load clean data from cleaning step
dt <- fread("output/tables/Clean_data.csv")

# --- Step 1: Calculate mean RFU of Standards per plate ---
standard_means <- dt[Type == "Standard" & Outlier == FALSE, .(
  Mean_Standard_RFU = mean(RFU_corrected)
), by = Barcode]

# --- Step 2: Merge standard means back to main data ---
dt <- merge(dt, standard_means, by = "Barcode", all.x = TRUE)

# --- Step 3: Calculate inaccuracy for Sample wells ---
dt[Type == "Sample", Inaccuracy_pct := round(
  ((RFU_corrected - Mean_Standard_RFU) / Mean_Standard_RFU) * 100, 2
)]

# --- Step 4: Calculate mean inaccuracy per plate (excluding outliers) ---
accuracy_samples <- dt[Type == "Sample" & Outlier == FALSE, .(
  Mean_Inaccuracy_pct = mean(Inaccuracy_pct, na.rm = TRUE)
), by = Barcode]
print(accuracy_samples)

# --- Step 5: Calculate dispensed volume based on Standard mean RFU ---
dt[Type == "Sample", Volume_uL := round(
  (RFU_corrected / Mean_Standard_RFU) * Vol_dispensed, 2
)]

# --- Step 6: Precision (CV%) per plate for Samples (excluding outliers) ---
precision_samples <- dt[Type == "Sample" & Outlier == FALSE, .(
  Mean_RFU       = mean(RFU_corrected),
  Sample_CV_pct  = round(
    sd(RFU_corrected) / mean(RFU_corrected) * 100, 2
  )
), by = Barcode]
print(precision_samples)

# --- Step 7: Precision (CV%) per plate for Standards (excluding outliers) ---
precision_references <- dt[Type == "Standard" & Outlier == FALSE, .(
  Mean_RFU          = mean(RFU_corrected),
  Reference_CV_pct  = round(
    sd(RFU_corrected) / mean(RFU_corrected) * 100, 2
  )
), by = Barcode]
print(precision_references)

# --- Step 8: Add accuracy and precision results to dt ---
dt <- merge(dt, accuracy_samples,
            by = "Barcode", all.x = TRUE)
dt <- merge(dt,
            precision_samples[, .(Barcode, Sample_CV_pct)],
            by = "Barcode", all.x = TRUE)
dt <- merge(dt,
            precision_references[, .(Barcode, Reference_CV_pct)],
            by = "Barcode", all.x = TRUE)

# --- Step 9: Export results ---
fwrite(dt, "output/tables/Analysis_results.csv")
