# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"This data set is from a long-term (2010-2016) trial set in sandy soils. The study seeks to monitor and evaluate the effects over time of conservation agriculture (CA) practices on crop yield, soil quality, weeds, pests and diseases. The trial was set as a randomised complete block design with the following treatments:

T1: Check plot (CP); traditional farmers practice using the mouldboard plough, maize as a sole crop, no residue retention, stubbles incorporated 
T2: Direct seeding with animal drawn seeder (DSM), maize as a sole crop, residue retention (at a rate of 2.5-3 t ha-1 in the first year, thereafter all crop residues retained) 
T3: Basin (BAM), maize as a sole crop, residue retention 
T4: Jab planter (JPM), maize as a sole crop, residue retention 
T5: Direct seeding with animal drawn seeder (DSMB), biochar incorporated, maize as a sole crop, residue retention 
T6: Direct seeding with animal drawn seeder (DSMP), maize-pigeon pea (Cajanus cajan) intercropping, residue retention 
T7: Crop rotation A1 (A1M): direct seeding with animal drawn seeder, maize-groundnut rotation (Phase 1), residue retention; Maize-Groundnut 
T8: Crop rotation A2(A2G): direct seeding with animal drawn seeder, maize-groundnuts rotation (Phase 2), residue retention; Groundnuts-Maize 
T9: Crop rotation B1 (B1M): direct seeding with animal drawn seeder, maize-sunflower rotation (Phase 1), residue retention; Maize-Sunflower 
T10: Crop rotation B2 (B2S): direct seeding with animal drawn seeder, maize-sunflower rotation (Phase 2), residue retention; Sunflower-Maize. (2016)]
"

issues <- "
	In sheet 'All legumes DTC', 2014 and 2015 intercropped cowpea rows are labeled Tmnt. = 5 (Labels DSMP/MDSS, Plot Nos. 5, 19, 26, 32) whereas the maize-legume intercrop is T6 (Plot Nos. 5, 13, 27, 39) in all years and in 2016 cowpea; these rows are treated as intercropped with maize (not biochar) while retaining raw treatment = '5'.
	Verify whether 'Biomass yield (kg/ha)' is fresh or dry stover biomass (median Biomass - Grain is -90 kg/ha, indicating stover rather than total above-ground biomass; mapped to fwy_residue).
	Verify whether groundnut yield is shelled seed or unshelled pods.
"

notes <- "
	Design (RCBD, 4 replications) and plot area (24 m x 18 m = 432 m2) are taken from the bundled Protocol LT Trial at DTC 2015.doc.
	Treatment factors mapped for all 10 treatments: T1 conventional mouldboard plough (0% residue retained); T2-T10 conservation agriculture (100% residue retained; T3 basins, T4 jab planter/dibbling, T5 biochar, T6 maize intercropped with pigeon pea in 2010-2013 and cowpea in 2014-2016, T7-T8 maize-groundnut rotation, T9-T10 maize-sunflower rotation).
	The variable year is the harvest year: the data were deposited in December 2016 and have 2016, and the yields are those of the same harvest years in hdl:11529/10548832. The dates for maize are from the supplement of doi:10.1016/j.agee.2021.107812; for the other crops only the years are known.
	Not reported in source: N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture.
	duplicate_of: the 224 records of maize are also in hdl:11529/10548832, with the same yields. That dataset has more sites.
"

	uri <- "hdl:11529/10842"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization="CIMMYT",
		publication=NA,
		related_to = "overlaps:hdl_11529_10548832",
		project=NA,
		design="RCBD",
		data_type="experiment",
		carob_contributor="Blessing Dzuda",
		carob_effort=NA,
		carob_date="2024-04-12",
		treatment_vars="land_prep_method;planting_method;crop_rotation;intercrops;OM_used;previous_crop_residue_perc",
		response_vars="yield;fwy_residue"
	)

	f <- ff[basename(ff) == "Domboshawa 2010.2016.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="All Maize yields Domboshawa")
	r2 <- carobiner::read.excel(f, sheet="All legumes DTC")

	#### Maize
	d1 <- data.frame(
		year=as.integer(r1$year), # of harvest
		country=r1$Country,
		location=r1$Location,
		site="Domboshawa Training Centre",
		plot_id=as.character(r1$`Plot No.`),
		tmnt=as.integer(r1$Tmnt.),
		crop="maize",
		intercrops=ifelse(r1$Tmnt. == 6, ifelse(r1$year <= 2013, "pigeon pea", "cowpea"), "none"),
		rep=as.integer(r1$Rep),
		yield_part="grain",
		yield=r1$`Grain/cotton yield (kg/ha)`,
		fwy_residue=r1$`Biomass yield (kg/ha)`,
		latitude=-17.60527,
		longitude=31.13669
	)

	#### Legumes & sunflower
	d2 <- data.frame(
		year=as.integer(r2$Year), # of harvest
		country=r2$Country,
		location=r2$Location,
		site="Domboshawa Training Centre",
		plot_id=as.character(r2$`Plot No.`),
		tmnt=as.integer(r2$Tmnt.),
		crop=tolower(r2$Crop),
		intercrops=ifelse(tolower(r2$Strategy) == "intercropped", "maize", "none"),
		rep=as.integer(r2$Rep),
		yield_part="seed",
		yield=r2$`Grain yield (kg/ha)`,
		fwy_residue=r2$`Biomass yield (kg/ha)`,
		latitude=-17.60527,
		longitude=31.13669
	)
	d2$crop <- gsub("groundnuts|grountnuts", "groundnut", d2$crop)

	d <- rbind(d1, d2)
	d$trial_id <- paste0("DTC_", d$year)
	# maize sowing and harvest dates at Domboshawa, Table S3 of doi:10.1016/j.agee.2021.107812
	dates <- data.frame(
		year = 2010:2016,
		planting_date = c("2009-11-30", "2010-11-12", "2011-11-06", "2012-12-06", "2013-12-03", "2014-12-10", "2015-12-13"),
		harvest_date = c("2010-04-20", "2011-03-11", "2012-03-23", "2013-04-25", "2014-04-07", "2015-04-14", "2016-05-03")
	)
	i <- match(d$year, dates$year)
	d$planting_date <- ifelse(d$crop == "maize", dates$planting_date[i], as.character(d$year - 1))
	d$harvest_date <- ifelse(d$crop == "maize", dates$harvest_date[i], as.character(d$year))
	d$year <- NULL
	d$plot_area <- 24 * 18 # 432 m2 from Protocol LT Trial at DTC 2015.doc
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$soil_type <- "sandy"
	d$geo_from_source <- FALSE

	d$previous_crop_residue_perc <- ifelse(d$tmnt == 1, 0, 100)
	d$land_prep_method <- c("ploughing", "none", "basins", rep("none", 7))[d$tmnt]
	d$land_prep_implement <- ifelse(d$tmnt == 1, "mouldboard plough", "none")
	d$planting_method <- c("unknown", "direct seeding", "manual", "dibbling", rep("direct seeding", 6))[d$tmnt]
	d$crop_rotation <- c(rep("none", 6), "maize;groundnut", "maize;groundnut", "maize;sunflower", "maize;sunflower")[d$tmnt]
	d$OM_used <- d$tmnt == 5 & d$intercrops == "none"
	d$OM_type <- ifelse(d$OM_used, "biochar", "none")
	d$treatment <- as.character(d$tmnt)
	d$tmnt <- NULL

	# the maize; found by season, treatment, replicate and yield
	d$duplicate_of <- ifelse(d$crop %in% "maize", "hdl_11529_10548832", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


