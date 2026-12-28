# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"
Replication Data for: Management of maize‑legume conservation agriculture systems rather than varietal choice fosters human nutrition in Malawi
  
This study evaluated the impact of cropping systems (conventional ploughing, no-tillage, and conservation agriculture) and maize varieties on agricultural productivity and nutritional outcomes across multiple districts in Malawi.
Results indicated that conservation agriculture significantly enhanced crop yields and nutritional outputs compared to conventional methods, suggesting its potential to improve food security and climate resilience for smallholder farmers.
"
  
issues <- "
	99 records (including all 6 CA + Maize/Cp rows) have missing maize variety in the source workbook.
	Blanket fertilizer rates (N=67, P=9.17, S=4) are from the publication protocol; verify whether all sites/years received identical rates.
	Some treatment and land preparation labels differ from those of the same plots in hdl:11529/10549178.
	Two locations have another name in hdl:11529/10829: Lemu is Balaka, and Matandika is Machinga.
"

notes <- "
	All records measure maize grain and stalk yields (crop = \"maize\", yield_part = \"grain\", yield_moisture = 12.5); intercropped treatments are recorded in intercrops (\"legume\" or \"cowpea\").
	Village coordinates are estimated offline (geo_from_source = FALSE); fixed district spelling typos (Nkhotakota, Machinga) and variety typo MH3 30 -> MH 30.
	MISSING: K_fertilizer and exact planting/harvest dates (planting_date estimated as Harvest Year - 1).
	duplicate_in: 5280 records (harvests of 2014 to 2019) are also in hdl:11529/10549178, with the same yields.
	duplicate_in: 3222 of the records harvested before 2016 are also in hdl:11529/10829. The others are from Herbert (2009) and Malula (2010).
"

	uri <- "doi:10.71682/10549314"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "SLU;CIMMYT",
		publication = "doi:10.1007/s12571-024-01479-4",
		related_to = "overlaps:hdl_11529_10549178;overlaps:hdl_11529_10829",
		project = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;variety;intercrops",
		response_vars = "yield;y_residue",
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-10-30",
		design = "Randomized Complete Block"
	)

	f <- ff[basename(ff) == "Data_Muoni et al. 20250410.xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Malawi",
		harvest_date = as.character(r$`Harvest Year`),
		planting_date = as.character(as.integer(r$`Harvest Year`) - 1L),
		adm2 = r$District,
		location = r$Village,
		hhid = as.character(r$Farmer),
		plot_id = as.character(r$`Plot code`),
		treatment = r$Treatment,
		variety = ifelse(r$Variety == "MH3 30", "MH 30", r$Variety),
		y_residue = r$`Stalk yield (kg/ha)`,
		yield = r$`Grain yield (kg/ha)`,
		CA_years = r$`Years of CA`,
		sole_intercrop = r$`sole/intercrop`
	)
	# Fixing misspelt adm2 locations
	d$adm2 <- gsub("Nkhotkota|Nkotakhota", "Nkhotakota", d$adm2)
	d$adm2 <- gsub("Mchinga", "Machinga", d$adm2)

	loc <- data.frame(
		location = c("Malula","Enyezini","Chisepo","Chipeni","Zidyana","Mwansambo","Lemu",
			"Matandika","Linga","Herbert","Songani","Chinguluwe","Champhira","Kaluluma"),
		latitude = c(-14.8333,-11.4645,-13.6255,-13.8139,-14.0082,-12.9317,-13.8833,-13.2462,-11.45,-13.5396,-15.3849,-15.91667,-12.3326,-12.5811),
		longitude = c(35,33.8647,33.4669,33.3786,34.6025,34.2811,33.3167,34.2953,34.2,33.02705,35.3184,35.05,33.6092,33.5186)
	)
	d <- merge(d, loc, by = "location", all.x = TRUE)
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$crop <- "maize"
	d$crop_rotation <- ifelse(d$treatment %in% c("Check", "CA+Mz"), "maize",
		ifelse(d$treatment == "CA + Maize/Cp", "maize;cowpea", "maize;legume"))
	d$intercrops <- ifelse(d$sole_intercrop == 0, "none",
		ifelse(d$treatment == "CA + Maize/Cp", "cowpea", "legume"))
	d$sole_intercrop <- NULL
	d$geo_from_source <- FALSE
	d$P_fertilizer <- 9.17
	d$N_fertilizer <- 67
	d$S_fertilizer <- 4
	d$inoculated <- FALSE
	d$yield_part <- "grain"
	d$yield_moisture <- 12.5
	d$trial_id <- paste(d$location, d$planting_date, sep = "_")
	d$land_prep_method <- ifelse(d$treatment == "Check", "conventional",
		ifelse(d$treatment == "CA+Mz", "none", "minimum tillage"))

	# the harvests up to 2015, except for Herbert in 2009, are also in 10829, and those since 2014, except for two trials of 2013, in 10549178
	in10829 <- (d$harvest_date <= "2015") & !(d$trial_id %in% "Herbert_2008")
	in10549178 <- (d$harvest_date >= "2014") & !(d$trial_id %in% c("Champhira_2013", "Kaluluma_2013"))
	d$duplicate_in <- NA
	d$duplicate_in[in10829] <- "hdl_11529_10829"
	d$duplicate_in[in10549178] <- "hdl_11529_10549178"
	d$duplicate_in[in10829 & in10549178] <- "hdl_11529_10829;hdl_11529_10549178"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
