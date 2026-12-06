
# H&M GROUP SUPPLIER LIST - MARCH 2025
# Bachelor's thesis - Supplier-level disclosure analysis

# 1. Load packages
library(dplyr)
library(tidyr)
library(stringr)

# 2. Use the dataset already imported into RStudio
library(readxl)

suppliers_raw <- read_excel(
  "850148107-HM-Group-Supplier-List-March-2025.xlsx",
  sheet = "SUPPLIER LIST"
)

# 3. Check the dataset
dim(suppliers_raw)
names(suppliers_raw)
head(suppliers_raw, 5)

# 4. Check whether factory names are repeated
suppliers_raw %>%
  count(`Factory Name`, sort = TRUE) %>%
  head(15)

names(suppliers_raw)

library(dplyr)
library(stringr)

# Standardize missing values
is_available <- function(x) {
  x <- str_to_lower(str_trim(as.character(x)))
  !is.na(x) & !x %in% c(
    "", "data not available", "not available",
    "n/a", "na", "unknown"
  )
}

# Create standardized factory identifiers
suppliers_clean <- suppliers_raw %>%
  mutate(
    factory_name_clean = str_squish(
      str_to_upper(`Factory Name`)
    ),
    factory_address_clean = str_squish(
      str_to_upper(`Factory Address`)
    ),
    country_clean = str_squish(
      str_to_upper(Country)
    ),
    supplier_name_clean = str_squish(
      str_to_upper(`Supplier Name`)
    )
  )

# Factory ID based on country, name and address
suppliers_clean <- suppliers_clean %>%
  mutate(
    factory_id = paste(
      country_clean,
      factory_name_clean,
      factory_address_clean,
      sep = " | "
    )
  )

# Count repeated records
factory_repetitions <- suppliers_clean %>%
  count(factory_id, name = "records", sort = TRUE)

# Create one record per factory
# Preserve the original records separately.
factories_unique <- suppliers_clean %>%
  group_by(factory_id) %>%
  summarise(
    Country = first(Country),
    `Factory Name` = first(`Factory Name`),
    `Factory Address` = first(`Factory Address`),
    `Factory Type` = first(`Factory Type`),
    `Product Type` = first(`Product Type`),
    `Material Certifications` =
      first(`Material Certifications`),
    .groups = "drop"
  )

# Inspect results
cat("Original records:", nrow(suppliers_raw), "\n")
cat("Unique factories:", nrow(factories_unique), "\n")
cat(
  "Factories appearing more than once:",
  sum(factory_repetitions$records > 1), "\n"
)

head(factory_repetitions, 10)

# STEP 3 - SUPPLIER-FACTORY RELATIONSHIPS

relationships <- suppliers_clean %>%
  distinct(
    factory_id,
    supplier_name_clean,
    .keep_all = TRUE
  )

# Number of distinct suppliers connected to each factory
supplier_connections <- relationships %>%
  group_by(factory_id) %>%
  summarise(
    number_of_suppliers = n_distinct(
      supplier_name_clean
    ),
    .groups = "drop"
  )

# Summary statistics
supplier_connections %>%
  summarise(
    factories = n(),
    average_suppliers = mean(number_of_suppliers),
    median_suppliers = median(number_of_suppliers),
    maximum_suppliers = max(number_of_suppliers)
  )

# Distribution of supplier connections
supplier_connections %>%
  count(number_of_suppliers, sort = TRUE)


# STEP 4 - CHECK INCONSISTENT FACTORY INFORMATION

factory_conflicts <- suppliers_clean %>%
  group_by(factory_id) %>%
  summarise(
    factory_type_versions =
      n_distinct(`Factory Type`, na.rm = TRUE),
    product_type_versions =
      n_distinct(`Product Type`, na.rm = TRUE),
    certification_versions =
      n_distinct(`Material Certifications`,
                 na.rm = TRUE),
    .groups = "drop"
  )

factory_conflicts %>%
  summarise(
    factories_with_multiple_factory_types =
      sum(factory_type_versions > 1),
    factories_with_multiple_product_types =
      sum(product_type_versions > 1),
    factories_with_multiple_certification_entries =
      sum(certification_versions > 1)
  )


# STEP 5 - SUPPLY-CHAIN STRUCTURE

# Number of unique factories by country
factories_by_country <- factories_unique %>%
  count(Country, name = "Factories", sort = TRUE) %>%
  mutate(
    Percentage = round(
      Factories / sum(Factories) * 100, 2
    )
  )

print(factories_by_country)

# Factory activity categories
# Activities can overlap within the same factory.

factory_activities <- factories_unique %>%
  summarise(
    Component = sum(str_detect(
      `Factory Type`, fixed("Component unit")
    ), na.rm = TRUE),
    Manufacturing = sum(str_detect(
      `Factory Type`, fixed("Manufacturing unit")
    ), na.rm = TRUE),
    Processing = sum(str_detect(
      `Factory Type`, fixed("Processing unit")
    ), na.rm = TRUE)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Activity",
    values_to = "Factories"
  ) %>%
  mutate(
    Percentage = round(
      Factories / nrow(factories_unique) * 100, 2
    )
  )

print(factory_activities)

# STEP 6 - SUPPLIER RELATIONSHIPS

relationship_summary <- supplier_connections %>%
  summarise(
    Factories = n(),
    Average_suppliers = round(
      mean(number_of_suppliers), 2
    ),
    Median_suppliers = median(number_of_suppliers),
    Maximum_suppliers = max(number_of_suppliers),
    Factories_with_multiple_suppliers =
      sum(number_of_suppliers > 1)
  )

print(relationship_summary)

# STEP 7 - EXPORT TABLES

write.csv(
  factories_by_country,
  "factories_by_country_2025.csv",
  row.names = FALSE
)

write.csv(
  factory_activities,
  "factory_activities_2025.csv",
  row.names = FALSE
)

write.csv(
  relationship_summary,
  "supplier_relationship_summary_2025.csv",
  row.names = FALSE
)




# STEP 8 - FACTORY-LEVEL INFORMATION AVAILABILITY

# Fields to assess
fields_to_check <- c(
  "Factory Type",
  "Product Type",
  "Material Certifications",
  "Number Of Workers",
  "Female Worker %",
  "Number Of Democratically Elected Worker Representatives",
  "Trade Unions Exists"
)

# Use the original records and assess availability
# at the factory level (not the repeated-row level).

factory_availability <- suppliers_clean %>%
  group_by(factory_id) %>%
  summarise(
    across(
      all_of(fields_to_check),
      ~ any(is_available(.x))
    ),
    .groups = "drop"
  )

# Calculate completeness
completeness_summary <- data.frame(
  Field = fields_to_check,
  Factories_with_information =
    sapply(fields_to_check, function(x) {
      sum(factory_availability[[x]])
    }),
  Total_factories = nrow(factory_availability)
)

completeness_summary$Percentage <- round(
  completeness_summary$Factories_with_information /
    completeness_summary$Total_factories * 100,
  2
)

print(completeness_summary)

# Export results
write.csv(
  completeness_summary,
  "factory_information_availability_2025.csv",
  row.names = FALSE
)


library(dplyr)
library(tidyr)
library(stringr)

# GEOGRAPHICAL DISTRIBUTION OF FACTORIES

factories_by_country <- suppliers_clean %>%
  distinct(factory_id, country_clean) %>%
  count(
    country_clean,
    name = "Factories",
    sort = TRUE
  ) %>%
  mutate(
    Percentage = round(
      Factories / sum(Factories) * 100, 2
    )
  )

# Display all countries
print(factories_by_country, n = Inf)

# Open the complete table in RStudio
View(factories_by_country)

# Export to CSV
write.csv(
  factories_by_country,
  "factories_by_country_2025.csv",
  row.names = FALSE
)



# STEP 9 - MATERIAL CERTIFICATIONS BY FACTORY ACTIVITY
# H&M Group Public Supplier List - March 2025

library(dplyr)
library(stringr)
library(tidyr)

# Create one observation per factory
# A factory may belong to several activity categories.

certification_by_factory <- suppliers_clean %>%
  group_by(factory_id) %>%
  summarise(
    manufacturing = any(
      str_detect(
        str_to_lower(coalesce(`Factory Type`, "")),
        "manufacturing unit"
      )
    ),
    component = any(
      str_detect(
        str_to_lower(coalesce(`Factory Type`, "")),
        "component unit"
      )
    ),
    processing = any(
      str_detect(
        str_to_lower(coalesce(`Factory Type`, "")),
        "processing unit"
      )
    ),
    certification_listed = any(
      is_available(`Material Certifications`)
    ),
    .groups = "drop"
  )

# Convert activity categories into separate rows
activity_certification <- certification_by_factory %>%
  pivot_longer(
    cols = c(manufacturing, component, processing),
    names_to = "Activity",
    values_to = "Has_activity"
  ) %>%
  filter(Has_activity) %>%
  group_by(Activity) %>%
  summarise(
    Total_factories = n(),
    Factories_with_certification =
      sum(certification_listed),
    Factories_without_listed_certification =
      sum(!certification_listed),
    Percentage_with_certification = round(
      100 * mean(certification_listed), 2
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(Percentage_with_certification))

# Display final table
print(activity_certification)

# Check against previously calculated totals
stopifnot(
  nrow(certification_by_factory) == 1585,
  sum(certification_by_factory$certification_listed) == 669
)

# Export to Excel-compatible CSV
write.csv(
  activity_certification,
  "certification_by_factory_activity_2025.csv",
  row.names = FALSE
)


# PRODUCTION ACTIVITIES BY COUNTRY

activities_by_country <- certification_by_factory %>%
  left_join(
    suppliers_clean %>%
      distinct(factory_id, country_clean),
    by = "factory_id"
  ) %>%
  group_by(country_clean) %>%
  summarise(
    Total_factories = n(),
    Manufacturing = sum(manufacturing),
    Component = sum(component),
    Processing = sum(processing),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_factories))

print(activities_by_country, n = Inf)

View(activities_by_country)

write.csv(
  activities_by_country,
  "factory_activities_by_country_2025.csv",
  row.names = FALSE
)



install.packages("writexl")
library(writexl)


write_xlsx(
  list(
    "Factories by country" = factories_by_country,
    "Activities by country" = activities_by_country
  ),
  path = "HM_Geographical_Analysis_2025.xlsx"
)
