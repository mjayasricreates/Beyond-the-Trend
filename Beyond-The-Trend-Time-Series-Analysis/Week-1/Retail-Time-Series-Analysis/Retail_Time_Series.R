#STEP 1: INSTALL REQUIRED PACKAGES

# These packages help us import, clean, analyse and visualise
# the retail transaction dataset.

required_packages <- c("readxl","dplyr","ggplot2","lubridate","stringr","tidyr")
install.packages(required_packages)

#STEP 2: LOAD THE PACKAGES
library(readxl)
library(dplyr)
library(ggplot2)
library(lubridate)
library(stringr)
library(tidyr)

#STEP 3: IMPORT THE DATASET
file_path <- file.choose()
excel_sheets(file_path)

#Import the first sheet.
retail_1 <- read_excel(file_path,sheet = 1)
#Import the second sheet.
retail_2 <- read_excel(file_path,sheet = 2)

# Combine both sheets into one dataset.
retail_data <- bind_rows(retail_1,retail_2)

#STEP 4: EXPLORE THE DATASET

#Display the first six records.
head(retail_data)

#Find the number of rows and columns.
dim(retail_data)

#data types of each column.
str(retail_data)

#summary of the dataset.
summary(retail_data)

# STEP 5: CLEAN THE DATASET
# Remove unwanted spaces from column names.
names(retail_data) <- trimws(names(retail_data))

if ("Invoice" %in% names(retail_data)) {
  retail_data <- retail_data %>%
    rename(InvoiceNo = Invoice)
}

if ("Price" %in% names(retail_data)) {
  retail_data <- retail_data %>%
    rename(UnitPrice = Price)
}

# Check that the required columns are available.
required_columns <- c(
  "InvoiceNo",
  "Quantity",
  "InvoiceDate",
  "UnitPrice"
)

missing_columns <- setdiff(
  required_columns,
  names(retail_data)
)

if (length(missing_columns) > 0) {
  stop(
    paste(
      "Required columns missing:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

# Convert invoice numbers into character format.
retail_data <- retail_data %>%
  mutate(
    InvoiceNo = as.character(InvoiceNo)
  )

# Convert invoice dates into Date format.
if (inherits(retail_data$InvoiceDate, "Date") ||
    inherits(retail_data$InvoiceDate, "POSIXt")) {
  retail_data <- retail_data %>%
    mutate(Date = as.Date(InvoiceDate))
} else {
  retail_data <- retail_data %>%
    mutate(
      Date = as.Date(
        parse_date_time(
          as.character(InvoiceDate),
          orders = c(
            "dmy HMS",
            "dmy HM",
            "mdy HMS",
            "mdy HM",
            "ymd HMS",
            "ymd HM"
          )
        )
      )
    )
}

# Remove records with missing or invalid essential values.
# Exclude cancelled invoices, which begin with C.
# Keep only positive quantities and prices for this sales analysis.
sales_data <- retail_data %>%
  filter(
    !is.na(Date),
    !is.na(Quantity),
    !is.na(UnitPrice),
    !is.na(InvoiceNo),
    !str_detect(
      str_to_upper(InvoiceNo),
      "^C"
    ),
    Quantity > 0,
    UnitPrice > 0
  ) %>%
  mutate(
    Revenue = Quantity * UnitPrice
  )

# Check the cleaned dataset.
head(sales_data)

# Check the cleaned dataset dimensions.
dim(sales_data)

# Check whether any missing dates remain.
sum(is.na(sales_data$Date))

#STEP 6: CONVERT TRANSACTION DATA INTO TIME SERIES DATA

# The original dataset contains individual transactions.
# We will group transactions by month and calculate
# the total recorded sales revenue for each month.

monthly_sales <- sales_data %>%
  mutate(
    Month = floor_date(Date, unit = "month")
  ) %>%
  group_by(Month) %>%
  summarise(
    Total_Revenue = sum(Revenue),
    .groups = "drop"
  ) %>%
  arrange(Month)

# Display the monthly time series data.
head(monthly_sales)
tail(monthly_sales)

# Check the number of monthly observations.
nrow(monthly_sales)

# STEP 7: VISUALISE THE MONTHLY SALES PATTERN
# Create a line graph to observe changes in revenue over time.
ggplot(monthly_sales,
       aes(x = Month,y = Total_Revenue))+
  geom_line(linewidth = 1,color = "pink") +
  geom_point(color = "steelblue") +
  labs(title = "Monthly Retail Revenue",subtitle = "Online Retail II Dataset",x = "Month",y = "Total Revenue") +
  theme_minimal()

# STEP 9: IDENTIFY HIGH AND LOW SALES MONTHS
# Find the month with the highest recorded revenue.
highest_sales <- monthly_sales %>%
  slice_max(Total_Revenue,n = 1,with_ties = TRUE)
print(highest_sales)

# Find the month with the lowest recorded revenue.
lowest_sales <- monthly_sales %>%
  slice_min(Total_Revenue,n = 1,with_ties = TRUE)
print(lowest_sales)

# STEP 10: FINAL DATASET SUMMARY
# Summarise the monthly revenue values.
summary(monthly_sales$Total_Revenue)