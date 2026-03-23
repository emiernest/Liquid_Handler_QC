library(data.table)

# Read all CSV files from Input folder and combine into a single data.table
files <- list.files("data/input", pattern = "\\.csv$", full.names = TRUE)
raw_data <- rbindlist(lapply(files, fread))

# --- Step 1: Inspect data structure ---
str(raw_data)
summary(raw_data)
raw_data[, .N, by = Type]

# --- Step 2: Parse date column ---
raw_data[, Date := as.IDate(as.character(Date), format = "%Y%m%d")]

# --- Step 3: Extract row and column from Well (e.g., "A1" -> Row="A", Col=1) ---
raw_data[, Well_Row := substr(Well, 1, 1)]
raw_data[, Well_Col := as.integer(gsub("[A-P]", "", Well))]

# Validate well positions based on Plate_Type
raw_data[Plate_Type == 96 & !(Well_Row %in% LETTERS[1:8] & Well_Col %in% 1:12),
         warning("Invalid well positions found in 96-well plates")]
raw_data[Plate_Type == 384 & !(Well_Row %in% LETTERS[1:16] & Well_Col %in% 1:24),
         warning("Invalid well positions found in 384-well plates")]

# --- Step 4: Check for missing values ---
colSums(is.na(raw_data))

# --- Step 5: Check for duplicates (same Barcode + Well) ---
dupes <- raw_data[duplicated(raw_data, by = c("Barcode", "Well"))]
if (nrow(dupes) > 0) warning(paste(nrow(dupes), "duplicate rows found"))

# --- Step 6: Subtract blank background per plate ---
blank_avg <- raw_data[Type == "Blank", .(Blank_RFU = mean(RFU)), by = Barcode]
dt <- merge(raw_data, blank_avg, by = "Barcode", all.x = TRUE)
dt[, RFU_corrected := RFU - Blank_RFU]

# --- Step 7: Flag outliers using Hampel identifier per plate and type ---
dt[, Med := median(RFU_corrected), by = .(Barcode, Type)]
dt[, MAD := mad(RFU_corrected, constant = 1.4826), by = .(Barcode, Type)]
dt[, Outlier := abs(RFU_corrected - Med) > 3 * MAD]
dt[, c("Med", "MAD") := NULL]

#Check outliers
outliers <- dt[Outlier == TRUE]
print(outliers)

# --- Step 8: Summary statistics per plate without outliers ---
plate_summary <- dt[Type == "Sample" & Outlier == FALSE, .(
  Mean_RFU  = mean(RFU_corrected),
  SD_RFU    = round(sd(RFU_corrected), 1),
  CV_pct    = round(sd(RFU_corrected) / mean(RFU_corrected) * 100, 1)
), by = Barcode]

print(plate_summary)

# --- Step 9: Export clean data ---
fwrite(dt, "output/tables/Clean_data.csv")
fwrite(plate_summary, "output/tables/Plate_summary.csv")
