# R script for "carob"
# license: GPL (>=3)

## NOTES
# All three files merged by Site + Rep + Treatment No. (one farmer per site; anonymized farmer IDs differ across files).
# Grain Yield (Kg/ha) matches plot yield adjusted to 10% moisture (yield_moisture = 10); available for Golomoti and Nsipe, NA for Linthipe (BNF & nodulation only).
# p0 is the treatment without phosphorus. The phosphorus rate for p1 is not in the file, so P_fertilizer is 0 for p0 and NA for p1.
# Country Malawi is the geographic coverage; Golomoti (-14.433, 34.600, Dedza), Linthipe (-14.183, 34.117, Dedza), and Nsipe (-14.883, 34.733, Ntcheu) georeferenced with geo_from_source = FALSE.

## ISSUES
# The phosphorus rate for p1 is not in the file.
# No planting date or harvest date; Linthipe has BNF and nodulation data but no grain yield rows in file 003.

## NEW VARIABLES
# P_level_: phosphorus fertilizer treatment level ("p0" = no P, "p1" = with P at unstated rate)
# bnf_: biological nitrogen fixation (kg N/ha)
# bnf_tissue_: biological nitrogen fixation in plant tissue (kg N/ha)
# plant_N_: pigeon pea shoot N concentration at BNF sampling (%)
# effective_nodules_: percentage of effective root nodules (%)

## NOT PROCESSED
# None (all three files merged; intermediate plot sample weights omitted).


carob_script <- function(path) {

"
On-farm pigeon pea, sole and intercropped with inoculated soybean, with and without phosphorus fertilizer. Sites are Golomoti and Nsipe in Malawi. Africa RISING.
"

	uri <- "doi:10.7910/DVN/TROBCF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "LUANAR",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "experiment",
		treatment_vars = "intercrops;P_level_",
		response_vars = "yield;nodule_plant;bnf_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	r1 <- read.csv(ff[basename(ff) == "001_pigeonpeaProductivityParameters_PPBNF.csv"], check.names=FALSE)
	r2 <- read.csv(ff[basename(ff) == "002_pigeonpeaProductivityParameters_Nodulation.csv"], check.names=FALSE)
	r3 <- read.csv(ff[basename(ff) == "003_pigeonpeaProductivityParameters_PPgrainYield.csv"], check.names=FALSE)

	r1 <- r1[r1$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]
	r2 <- r2[r2$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]
	r3 <- r3[r3$Site %in% c("Golomoti", "Linthipe", "Nsipe"), ]

	d1 <- data.frame(
		Site = r1$Site,
		Rep = as.integer(r1$Rep),
		trt_no = as.integer(r1[["Treatment No."]]),
		Csystem = trimws(r1$Csystem),
		P_level_ = tolower(trimws(r1$plevel)),
		treatment = trimws(r1[["Treatment Description"]]),
		variety = trimws(r1$Variety),
		plant_N_ = as.numeric(r1[["plant N concentration (%)"]]),
		bnf_tissue_ = as.numeric(r1[["BNF plant tissue (kgha-1)"]]),
		bnf_ = as.numeric(r1[["BNF (kgha-1)"]])
	)
	d2 <- data.frame(
		Site = r2$Site,
		Rep = as.integer(r2$Rep),
		trt_no = as.integer(r2[["Treatment No."]]),
		nodule_plant = as.numeric(r2[["ave no. nod per plant"]]),
		effective_nodules_ = as.numeric(r2[["% effective nodules"]])
	)
	d3 <- data.frame(
		Site = r3$Site,
		Rep = as.integer(r3$Rep),
		trt_no = as.integer(r3[["Treatment No."]]),
		yield = as.numeric(r3[["Grain Yield (Kg/ha)"]]),
		dmy_residue = as.numeric(r3[["dry biomass (kgha-1)"]]),
		dmy_total = as.numeric(r3[["total dry matter yield (kgha-1"]]),
		harvest_index = as.numeric(r3[["Harvest Index"]]) * 100
	)

	m <- merge(d1, d2, by=c("Site", "Rep", "trt_no"), all=TRUE)
	m <- merge(m, d3, by=c("Site", "Rep", "trt_no"), all=TRUE)

	geo <- data.frame(
		Site = c("Golomoti", "Linthipe", "Nsipe"),
		adm1 = c("Dedza", "Dedza", "Ntcheu"),
		latitude = c(-14.433, -14.183, -14.883),
		longitude = c(34.600, 34.117, 34.733)
	)
	m <- merge(m, geo, by="Site", all.x=TRUE)

	inter <- m$Csystem == "pigeonpea/soybean"

	d <- data.frame(
		country = "Malawi",
		adm1 = m$adm1,
		trial_id = m$Site,
		location = m$Site,
		latitude = m$latitude,
		longitude = m$longitude,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		plot_id = paste(m$Site, m$Rep, m$trt_no, sep="_"),
		rep = m$Rep,
		crop = "pigeon pea",
		variety = m$variety,
		yield_part = "seed",
		treatment = m$treatment,
		P_level_ = m$P_level_,
		intercropped = inter,
		intercrops = ifelse(inter, "soybean", "none"),
		P_fertilizer = ifelse(m$P_level_ == "p0", 0, NA_real_),
		yield = m$yield,
		yield_moisture = ifelse(!is.na(m$yield), 10, NA_real_),
		dmy_residue = m$dmy_residue,
		dmy_total = m$dmy_total,
		harvest_index = m$harvest_index,
		nodule_plant = m$nodule_plant,
		effective_nodules_ = m$effective_nodules_,
		plant_N_ = m$plant_N_,
		bnf_tissue_ = m$bnf_tissue_,
		bnf_ = m$bnf_,
		on_farm = TRUE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d)
}
