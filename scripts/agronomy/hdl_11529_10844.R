# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The present data is from a long-term trial set at Msekera Research Station in Zambia to monitor and evaluate the the longer term effects of conservation agriculture practices on soil quality, soil water dynamics, weeds, pests/diseases and crop yield. The treatments set to investigate this are: T1: Control plot 1 (CPM1); traditional farmers practice mouldboard plough on the flat, maize as a sole crop, no residue retention, stubble incorporated into the row for the following season. T2: Control plot 2 (CPM2); ridge and furrow system dug by hand, maize as a sole crop, no residue retention, stubble incorporated into the row for the following season T3: Basins (BAM), residue retention on the surface, maize as a sole crop T4: Dibble stick (DISM), residue retention on the surface, maize as a sole crop T5: Direct seeder (DSM), residue retention on the surface, maize as a sole crop T6: Direct seeding maize/cowpea intercropping (DS-M/C), 90cm rows, residue retention on the surface T7: Direct seeding cowpea (Cowpea-maize rotation) (DS-MC), residue retention on the surface T8:Direct seeding maize (Maize-cowpea rotation) (DS-CM), residue retention on the surface T9:Direct seeding soya (Soybean-maize r otation) (DS-MS), residue retention on the surface T10: Direct seeding maize (Maize-soybean rotation) (DS-SM), residue retention on the surface. The present data set is from 2012 to 2016. (2016)"

issues <- "
	Rows with missing yield are dropped.
	One seed_density (44444) is applied uniformly to all treatments, including legumes.
	The legume yields of 2013, and four cowpea yields of 2015, differ from those in doi:10.7910/DVN/Z7M0AV.
"

notes <- "
	Fixed crop assignment: both rotation phases of DS-MC and DS-MS are grown each year, with maize recorded in 'All maize yield Msekera' and legumes in 'All legume yield Msekera'; kept each sheet's actual crop rather than overwriting by year.
	Set on_farm = FALSE and data_type = 'experiment' (Msekera Research Station).
	Completed land_prep_method, planting_method, intercrops, and crop_rotation for all 10 treatments (replacing NAs on CA and sole-crop treatments with 'none'/'direct seeding').
	Fertilizer rates and planting/harvest dates taken from the associated publication (doi:10.1016/j.agee.2021.107812).
	The variable Year is the harvest year: the data were deposited in December 2016 and have 2016, and the yields are those of the same harvest years in hdl:11529/10548832.
	Not reported in source: yield_moisture.
	duplicate_of: the 160 records of maize are also in hdl:11529/10548832, with the same yields. That dataset has more sites.
	duplicate_in: 191 records are also in doi:10.7910/DVN/Z7M0AV, that has nine seasons.
"

	uri <- "hdl:11529/10844"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization="CIMMYT",
		publication="doi:10.1016/j.agee.2021.107812",
		related_to = "overlaps:hdl_11529_10548832;overlaps:doi_10.7910_DVN_Z7M0AV",
		project=NA,
		data_type="experiment",
		carob_contributor="Blessing Dzuda",
		treatment_vars="land_prep_method;intercrops;residue_prevcrop_used;planting_method;crop_rotation",
		response_vars="yield;dmy_total",
		carob_effort=NA,
		carob_date="2024-05-03",
		carob_last_modified="2024-07-31"
	)

	f <- ff[basename(ff) == "Msekera 2012.2016.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="All maize yield Msekera")
	r2 <- carobiner::read.excel(f, sheet="All legume yield Msekera")

	### MAIZE SHEET
	d1 <- data.frame(
		plot_id=as.character(r1$Plot),
		label=trimws(r1$Label),
		crop="maize",
		rep=as.integer(r1$Replicate),
		dmy_total=as.numeric(r1$Biomass),
		yield=as.numeric(r1$Grain),
		year=as.integer(r1$Year)
	)

	### LEGUME SHEET
	d2 <- data.frame(
		plot_id=as.character(r2$`Plot No.`),
		label=trimws(r2$Label),
		crop=tolower(r2$Crop),
		rep=as.integer(r2$Rep),
		dmy_total=as.numeric(r2$`Biomass yield (kg/ha)`),
		yield=as.numeric(r2$`Grain/cotton yield (kg/ha)`),
		year=as.integer(r2$Year)
	)
	d2$crop <- gsub("soyabeans|soyabean", "soybean", d2$crop)

	d <- rbind(d1, d2)

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")

	# Management across all 10 treatments
	d$land_prep_method <- ifelse(d$label %in% c("CPM", "CPM1", "CRFM"), "ploughing",
		ifelse(d$label == "CPM2", "ridge tillage",
		ifelse(d$label == "BAM", "basins", "none")))
	d$land_prep_implement <- ifelse(d$label %in% c("CPM", "CPM1", "CRFM"), "mouldboard plough", "none")
	d$intercrops <- ifelse(d$label == "DS-M/C", ifelse(d$crop == "maize", "cowpea", "maize"), "none")
	d$residue_prevcrop_used <- !(d$label %in% c("CPM", "CPM1", "CRFM", "CPM2"))
	d$planting_method <- ifelse(d$label %in% c("CPM", "CPM1", "CRFM", "CPM2"), "unknown",
		ifelse(d$label == "BAM", "manual",
		ifelse(d$label %in% c("DiSM", "DISM"), "dibbling", "direct seeding")))
	d$crop_rotation <- ifelse(d$label == "DS-MC", "maize;cowpea",
		ifelse(d$label == "DS-MS", "maize;soybean", "none"))
	d$previous_crop <- ifelse(d$label == "DS-MC" & d$crop == "maize", "cowpea",
		ifelse(d$label == "DS-MS" & d$crop == "maize", "soybean", "maize"))
	d$row_spacing <- ifelse(d$label == "DS-M/C", 90, NA_real_)
	d$seed_density <- 44444

	d$country <- "Zambia"
	d$location <- "Msekera Research Station"
	d$adm1 <- "Eastern Province"
	d$adm2 <- "Chipata"
	d$elevation <- 1018
	d$longitude <- 32.5585
	d$latitude <- -13.645
	d$geo_from_source <- FALSE

	# As per publication (supplementary material)
	d$N_fertilizer <- 17 + 92
	d$N_splits <- 2L
	d$P_fertilizer <- 33 / 2.29
	d$K_fertilizer <- 17 / 1.2051

	d$trial_id <- paste0("Msekera_", d$year)

	dates <- data.frame(
		year=2012:2016, # of harvest
		planting_date=c("2011-11-30", "2012-12-13", "2013-12-24", "2015-01-02", "2015-12-21"),
		harvest_date=c("2012-05-23", "2013-05-01", "2014-05-09", "2015-06-02", "2016-05-08")
	)
	d <- merge(d, dates, by="year", all.x=TRUE)

	trt_map <- c(
		"CPM"="Control plot 1 (CP); mouldboard plough, sole maize, no residue retention",
		"CPM1"="Control plot 1 (CP); mouldboard plough, sole maize, no residue retention",
		"CRFM"="Control plot 1 (CP); mouldboard plough, sole maize, no residue retention",
		"CPM2"="Control plot 2 (CP2); hand ridge and furrow, sole maize, no residue retention",
		"BAM"="Basins (BAM), sole maize, residue retention",
		"DiSM"="Dibble stick (DiS), sole maize, residue retention",
		"DISM"="Dibble stick (DiS), sole maize, residue retention",
		"DSM"="Direct seeder (DS), sole maize, residue retention",
		"DS-M/C"="Direct seeding maize/cowpea intercropping (DS-M+C), residue retention",
		"DS-MC"="Direct seeding maize-cowpea rotation (DS-MC), residue retention",
		"DS-MS"="Direct seeding maize-soybean rotation (DS-MS), residue retention"
	)
	d$treatment <- unname(trt_map[d$label])
	d$label <- d$year <- NULL
	d <- d[!is.na(d$yield), ]

	# the maize is also in 10548832; found by season, treatment, replicate and yield
	d$duplicate_of <- ifelse(d$crop %in% "maize", "hdl_11529_10548832", NA)
	# also in Z7M0AV, except for the legumes of 2013, that have other yields there
	d$duplicate_in <- ifelse((d$crop %in% "maize") | (d$trial_id != "Msekera_2013"), "doi_10.7910_DVN_Z7M0AV", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

