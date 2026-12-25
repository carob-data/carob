# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: 100 promising diploid clones from biofortification cycle III selected and assessed in Rwanda

Summary of mineral content for Iron, Zinc and yield parameters over 3 sites in Rwanda, 2015.
"

issues <- "
	Four clones (CIP311389.543, CIP311389.553, CIP311622.501, CIP311622.506) have identical values for Kinigi and Rwerere, probably copied.
	Dry matter at Rwerere is very low (many clones below 15%); kept as reported.
	The coordinates in the Kinigi 2016 file fall at Rwerere; they were used for Rwerere.
"

notes <- "
	The records are means by clone and site (sheet \"Summary 3 sites 2015\"; 77 of the 79 clones have data).
	Coordinates and elevation for Rwerere and Sigira are from the planting lists for 2016 (4030_Kinigi_2016_.xlsx and 4030_Sigira_2016.xlsx); the parents are also from these files.
	MISSING: yield, fertilizer, irrigation, exact planting and harvest dates.

	NOT PROCESSED
	4030_Data.xlsx, sheet \"Summary 3 sites 2015\": TTWPL (g per plant) and NMTP (tubers per plot), as the plant density and plot size in 2015 are not given.
	4030_Data.xlsx, other sheet: means over the three sites.
	4030_Kinigi_2016_.xlsx, 4030_Sigira_2016.xlsx: planting lists for 2016 without observations.
"

	uri <- "doi:10.21223/MBBV5A"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "tuber_Fe;tuber_Zn;yield_moisture",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "4030_Data.xlsx"]
	f2 <- ff[basename(ff) == "4030_Kinigi_2016_.xlsx"]
	f3 <- ff[basename(ff) == "4030_Sigira_2016.xlsx"]

	# clone means by site (the 79 rows of the main table). The same variable names are repeated for each site;
	# col_names = FALSE gives unique names: 1-2 clone; 3-7 Kinigi; 8-12 Rwerere; 13-17 Sigira
	r1 <- as.data.frame(carobiner::read.excel(f1, sheet="Summary 3 sites 2015", skip=2, n_max=79, col_names=FALSE))
	names(r1)[1:17] <- c("Orden", "Accession_Number", paste0(c("TTWPL", "NMTP", "DM", "FeDW", "ZnDW"), rep(c("_Kinigi", "_Rwerere", "_Sigira"), each=5)))
	# parents
	r2 <- carobiner::read.excel(f2, sheet="Material_list")
	r3 <- carobiner::read.excel(f3, sheet="Material_list")

	d1 <- data.frame(
		location = rep(c("Kinigi", "Rwerere", "Sigira"), each=nrow(r1)),
		variety = rep(r1$Accession_Number, 3),
		yield_moisture = 100 - c(r1$DM_Kinigi, r1$DM_Rwerere, r1$DM_Sigira),
		tuber_Fe = c(r1$FeDW_Kinigi, r1$FeDW_Rwerere, r1$FeDW_Sigira) / 1000,
		tuber_Zn = c(r1$ZnDW_Kinigi, r1$ZnDW_Rwerere, r1$ZnDW_Sigira) / 1000
	)
	# remove clones that were not analyzed at a site
	d1 <- d1[!(is.na(d1$yield_moisture) & is.na(d1$tuber_Fe) & is.na(d1$tuber_Zn)), ]

	d2 <- rbind(r2[, c("Accession_Number", "Female_AcceNumb", "Male_AcceNumb", "Population")],
				r3[, c("Accession_Number", "Female_AcceNumb", "Male_AcceNumb", "Population")])
	d2 <- unique(d2)
	names(d2) <- c("variety", "female_parent", "male_parent", "variety_population")
	d <- merge(d1, d2, by="variety", all.x=TRUE)

	geo <- data.frame(
		location = c("Kinigi", "Rwerere", "Sigira"),
		adm1 = c("Amajyaruguru", "Amajyaruguru", "Amajyepfo"),
		adm2 = c("Musanze", "Burera", "Nyamagabe"),
		adm3 = c("Kinigi", "Rwerere", "Uwinkingi"),
		# Rwerere: S 1 30.40, E 29 52.22; Sigira: S 2 30.12, E 29 23.30 (degrees and decimal minutes)
		latitude = c(-1.4466, -1.5067, -2.502),
		longitude = c(29.5875, 29.8703, 29.3883),
		elevation = c(NA, 2365, 2336),
		geo_from_source = c(FALSE, TRUE, TRUE),
		geo_uncertainty = c(2000, 100, 100),
		geo_source = c("LLM memory", NA, NA)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$treatment <- d$variety
	d$variety_type <- "diploid clone"
	d$country <- "Rwanda"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$planting_date <- "2015"
	d$trial_id <- paste0(d$location, "_2015")
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
