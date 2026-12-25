# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The tables cannot be linked, because the farmer identifiers do not match between them.
# Conventional maize yields depend on the depth of the soil sample in the same row, which is impossible:
# 2500-2750 kg/ha in all 90 rows with 0-10 cm, and 1800-2150 kg/ha in all 90 rows with 10-20 cm.
# It could be used if the authors can provide the correct identifiers and yields.

## NEW VARIABLES
# yield_10_years_ago: yield (kg/ha) ten years before the survey, as remembered by the farmer

carob_script <- function(path) {

"
Data supporting: Conservation Agriculture effects on soil biological functioning and crop productivity in smallholder maize-bean systems of central Mozambique

Dataset and reproducible analysis files supporting the study on Conservation Agriculture, soil organic carbon, microbial biomass carbon, and crop productivity in smallholder farming systems of central Mozambique. The repository contains the datasets, statistical results, R scripts, and documentation used to generate the tables reported in the associated research manuscript. The analyses examine socioeconomic characteristics, soil properties, crop yield changes, maize and bean productivity, microbial biomass carbon, and the relationship between conservation-intensity management and maize yield. The dataset includes information from 360 smallholder farmers from central Mozambique, including farmers practicing Conservation Agriculture and conventional agriculture. Soil variables include soil organic carbon stock and microbial biomass carbon, together with crop productivity measurements. The repository is organized by analytical table. Each table folder contains the relevant data, results, scripts, and README documentation where applicable. The R scripts provide reproducible workflows for the statistical analyses and generation of the reported results. The repository is intended to support transparency, reproducibility, and reuse of the research findings.
"

issues <- "
	The farmer identifiers do not match between the tables, so soil and yield cannot be linked.
	In Table 3, conventional maize yields are 2500-2750 kg/ha in all 90 rows with a 0-10 cm sample.
	They are 1800-2150 kg/ha in all 90 rows with a 10-20 cm sample. Sampling depth cannot affect yield.
	The 360 soil samples appear to be from 180 sites with two depths, not from 360 farmers.
	The survey year, fertilizer use and planting dates are not reported.
"

notes <- "
	Yields (Table 4) and soil samples (Tables 3, 5 and 7) are separate records that are not linked.
	The authors joined these by row order. The previous script joined them by an unrelated number.
	The district is only known for the soil samples.
	Yields of ten years ago are a new variable; these were records with CA_years=10 before.
	N is total N in %, and was stored as extractable N in mg/kg before.
	Bean yields were in t/ha and were converted to kg/ha.
	Four negative clay contents were set to NA, as was the sand content in these samples.
	NOT PROCESSED: Table 2 (age, household, farm size), it cannot be linked to the other tables.
	NOT PROCESSED: Table 8, it combines soil samples and yields of different management groups.
"

	uri <- "doi:10.5281/zenodo.22214339"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=NA,
		data_organization = "HARAU;UGRE;EMU;IIAM;PMAS-AAUR", # EMU: Eduardo Mondlane University, Mozambique
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;soil_C_stock;soil_N_total;soil_MBC",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-09-22",
		carob_completion = 80
	)

	f3 <- ff[basename(ff) == "Table_3_Analysis_Dataset.csv"]
	f4 <- ff[basename(ff) == "Table_4_Analysis_Dataset.csv"]
	f5 <- ff[basename(ff) == "Table_5_Analysis_Dataset.csv"]
	f7 <- ff[basename(ff) == "Table_7_Analysis_Dataset.csv"]

	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r7 <- read.csv(f7)

	d1 <- data.frame(
		hhid = as.character(r4$Farmer_ID),
		management = r4$Management,
		crop = "maize",
		yield = r4$Maize_Harvest_Ha,
		yield_10_years_ago = r4$Maize_Harvest10_Ha,
		yield_part = "grain",
		yield_isfresh = TRUE
	)

	d2 <- data.frame(
		hhid = as.character(r4$Farmer_ID),
		management = r4$Management,
		crop = "common bean",
		yield = r4$BeanYield_Campaign_Ha * 1000,
		yield_10_years_ago = r4$BeanYield_Campaign10_Ha * 1000,
		yield_part = "seed",
		yield_isfresh = TRUE
	)

	# Tables 5 and 7 have the soil samples of Table 3 in the same order. Each table lacks one of the 360 samples
	r5$ID <- r3$ID[-306]
	r7$ID <- r3$ID[-287]
	r5 <- merge(r3, r5, by=c("ID", "SOC_stock", "MBC_mgC_kg", "Bulk_Density", "N"), all.x=TRUE)
	r <- merge(r5, r7[, c("ID", "pH_H2O")], by="ID", all.x=TRUE)

	d3 <- data.frame(
		management = r$Management,
		location = r$District,
		depth_top = as.numeric(gsub("-.*", "", r$Depth_factor)),
		depth_bottom = as.numeric(gsub(".*-", "", r$Depth_factor)),
		soil_C_stock = r$SOC_stock * 100, # t/ha -> g/m2
		soil_N_total = r$N * 10000, # % -> mg/kg
		soil_MBC = r$MBC_mgC_kg,
		soil_bd = r$Bulk_Density,
		soil_pH = r$pH_H2O,
		soil_P = r$POlsen,
		soil_clay = r$Clay,
		soil_sand = r$Sand
	)
	i <- which(d3$soil_clay < 0)
	d3$soil_clay[i] <- NA
	d3$soil_sand[i] <- NA

	d <- carobiner::bindr(d1, d2, d3)
	d$land_prep_method <- ifelse(d$management == "CA", "minimum tillage", "conventional")
	d$management <- NULL

	d$country <- "Mozambique"
	d$adm1 <- "Manica"
	d$is_survey <- TRUE
	d$on_farm <- TRUE

	# For farmers the district is not known; the point is the center of the three districts
	d$location[is.na(d$location)] <- "Gondola, Sussundenga or Vanduzi"
	geo <- data.frame(
		location = c("Gondola", "Sussundenga", "Vanduzi", "Gondola, Sussundenga or Vanduzi"),
		longitude = c(33.6608, 33.2628, 33.3921, 33.4386),
		latitude = c(-19.1505, -19.6709, -18.9457, -19.2557),
		geo_uncertainty = c(57936, 69543, 50000, 100000),
		geo_source = c("GADM 4.1, adm2", "GADM 4.1, adm2", "Google Maps", "mean of the three districts"),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	soilmeta <- data.frame(variable = "soil_P", method = "Olsen")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
