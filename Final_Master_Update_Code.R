
#### Set your working directory ####
setwd()

#### Install and load necessary libraries ####
install.packages("tidyverse")
library(tidyverse)

install.packages("dplyr")
library(dplyr)

#### Load data ####
old_master <- read.csv(   ,
  stringsAsFactors = TRUE, header = TRUE, na.strings = "NA") # stringAsFactors means text columns are treated as categories

new_data <- read.csv(    ,
  stringsAsFactors = TRUE, header = TRUE, na.strings = "NA")

#### Ensure Fish.ID is a character ####
old_master <- old_master %>%
  mutate(Fish.ID = as.character(Fish.ID))

new_data <- new_data %>%
  mutate(Fish.ID = as.character(Fish.ID))

#### Clean NA - Ensure that existing NAs are not treated as data ####
clean_NA <- function(df) {       # cleans leading trails, spaces, and strings
  df %>%
    mutate(across(everything(), ~na_if(trimws(.), ""))) %>% # blanks turn to NA
    mutate(across(everything(), ~na_if(., "NA")))   # "NA" are true NA
}

old_master <- clean_NA(old_master)
new_data <- clean_NA(new_data)

#### Merge data - replace only missing values in master ####
updated_master <- old_master %>%
  left_join(new_data, by = "Fish.ID", suffix = c("", ".new")) %>%
  mutate(
    across(ends_with(".new"),
           ~coalesce(
             get(sub(".new", "", cur_column())),  # existing value
             .                                    # new value
           ),
           .names = "{sub('.new','',col)}"
    )
  ) %>%
  select(-ends_with(".new"))

#### GSI and HSI Calculations if applicable ####
# Handle data as numeric values so calculations can be done
updated_master <- updated_master %>%
  mutate(
    Eggs.Wt   = as.numeric(Eggs.Wt),
    Testes.Wt = as.numeric(Testes.Wt),
    Liver.Wt  = as.numeric(Liver.Wt),
    Wt        = as.numeric(Wt),
    GSI       = as.numeric(GSI),
    HSI       = as.numeric(HSI)
  )

# Ensure that the weights and values are treated as numbers
str(clean_master[, c("Eggs.Wt", "Testes.Wt", "Liver.Wt", "Wt", "HSI", "GSI")])

# Calculate GSI and HSI
final_master <- updated_master %>%
  mutate(
    # GSI Gonads calculation: (eggs OR testes weight/body weight) * 100
    GSI = case_when(
      !is.na(GSI) ~ GSI,
      !is.na(Wt) & Wt > 0 & !is.na(Eggs.Wt) ~ Eggs.Wt / Wt * 100,
      !is.na(Wt) & Wt > 0 & is.na(Eggs.Wt) & !is.na(Testes.Wt) ~ Testes.Wt / Wt * 100,
      TRUE ~ NA_real_
    ),
    # HSI Liver calculation: (liver weight/body weight) * 100 
    HSI = case_when( 
      !is.na(HSI) ~ HSI,
      !is.na(Wt) & Wt > 0 & !is.na(Liver.Wt) ~ Liver.Wt / Wt * 100,
      TRUE ~ NA_real_
    )
  )

# QA/QC Check - how many values were added
sum(is.na(old_master$GSI) & !is.na(final_master$GSI)) # check calculation
sum(is.na(old_master$HSI) & !is.na(final_master$HSI))

#### Re-order and save newest update ####
updated_master_database <- final_master %>%  # re-order new database to match old database format if needed
  select(c(                                  # can change column order to rearrange if needed
    "Fish.ID",
    "Catch.Date",
    "Year",
    "Month",
    "Yearday",
    "Catch.Region",
    "Catch.Location.Broad",
    "Catch.Location",
    "Community",
    "Lon",
    "Lat",
    "Species",
    "TL",
    "Wt",
    "FW.age",
    "OC.age",
    "Age.Comment",
    "Spawning.State",
    "Appearance.Comment",
    "Maturity.Code",
    "Maturity.Comment",
    "Sex",
    "Fisher.Name",
    "Fisher.Comment",
    "Fisher.Phone",
    "Scars.Markings.Parasites",
    "Sampler",
    "Sampler2",
    "Sampler3",
    "FRL",
    "STL",
    "Calc.MEF",
    "MEF",
    "POL",
    "EYE",
    "OOL",
    "PSL",
    "TTL",
    "DOL",
    "LUL",
    "ANL",
    "CPL",
    "HDD",
    "BDD",
    "CPD",
    "IOW",
    "MXL",
    "MXW",
    "PCL",
    "PVL",
    "ADL",
    "GRL",
    "UAL",
    "LAL",
    "LLS",
    "SPS",
    "ULS",
    "DRC",
    "ARC",
    "PRC",
    "VRC",
    "BRC",
    "UGR",
    "LGR",
    "PYL.Collected",
    "PYL",
    "GSI",
    "HSI",
    "Stomach.Fullness",
    "Stomach.Contents.Preserved",
    "Stomach.Contents.Date.Sent",
    "Scales.Taken",
    "Scales.Comment",
    "Scale.Book",
    "Scale.Archive",
    "Testes.Wt",
    "Eggs",
    "Eggs.Wt",
    "Eggs.Wt.Comment",
    "Otolith",
    "Otolith.Comment",
    "Otolith.Archive",
    "Genetics.Sample",
    "Genetics.Archive",
    "Dorsal.Fin",
    "Pectoral.Fin",
    "Adipose.Archive",
    "FA.Muscle",
    "Stable.Isotope.Muscle",
    "Mean.Delta.C13",
    "MassFrac.C13",
    "Mean.Delta.N15",
    "MassFrac.N15",
    "CN.Ratio",
    "Date.Sent.SIA",
    "Head.Mean.Delta.C13",
    "Head.MassFrac.C13",
    "Head.Mean.Delta.N15",
    "Head.MassFrac.N15",
    "Head.CN.Ratio",
    "Head.Date.Sent.SIA",
    "Dorsal.Mean.Delta.C13",
    "Dorsal.MassFrac.C13",
    "Dorsal.Mean.Delta.N15",
    "Dorsal.MassFrac.N15",
    "Dorsal.CN.Ratio",
    "Dorsal.Date.Sent.SIA",
    "Contaminants.Muscle",
    "Red.Muscle",
    "Muscle.Archive",
    "Head.Dorsal.Comparison",
    "Head.Tissue.Archive",
    "Tissue.Archive",
    "Heart",
    "Heart.Wt.Whole",
    "Heart.Wt.Ventricle",
    "Liver.Whirlpak.and.Cryovial",
    "Liver.Wt",
    "HBI.Wt",
    "Date.Sent.HBI",
    "IP25",
    "Di",
    "Tri",
    "H.Print",
    "Stable.Isotope.Liver",
    "Liver.Mean.Delta.C13",
    "Liver.MassFrac.C13",
    "Liver.Mean.Delta.N15",
    "Liver.MassFrac.N15",
    "Liver.CN.Ratio",
    "Date.Sent.SIA.Liver",
    "Gill.Arch",
    "Spleen",
    "Kidney",
    "Kidney.Pathogen.Bag",
    "Kidney.Pathogen.Vial",
    "Pathogen.Vial.Number",
    "Brain.Pathogen.Cryovial",
    "Tail",
    "Photo.Details",
    "Photo.File",
    "Photo.Archive",
    "General.Comments"))

write.csv(final_master, "Master_Database_DATE.csv",  # save updated master as new csv
          row.names = FALSE)

# New updated database!!!! 
# Then QA/QC 
