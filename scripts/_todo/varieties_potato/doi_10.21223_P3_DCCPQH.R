# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_id_: individual plant identifier within block (1-10).
# leaf_area_: canopy leaf area per plant from drone imagery (m2).
# photosynthesis_: net photosynthesis rate A (umol CO2 m-2 s-1, LI-6400XT).
# stomatal_conductance_: light-saturated maximum stomatal conductance gs_max (mol H2O m-2 s-1, LI-6400XT).
# PRI_: photochemical reflectance index.

carob_script <- function(path) {

"
Dataset for: Ecophysiological and remotely sensed measurements taken in a trial testing potential growth of the potato minicore (2017)

Field experiment to assess physiological performance of 24 different genotypes, using ecophysiologial traits (net photosynthesis, stomatal conductance, carbon isotope discrimination, fluorescence), yield and remotely sensed variables (leaf area, canopy cover, NDVI) taken by octocopter (drone - 14 multiespectral aerial images were adquired) along the growing season of the first trial of potato minicore carried out under an Augmented design during July-November 2017 at La Molina CIP experimental station (Lima-Peru)
"

	issues <- "
	No area-basis yield (kg/ha), fertilizer, irrigation, or exact calendar planting/harvest dates.
	Sheet D13 has incremented INSTN codes (e.g. CIP704501, CIP704502, CIP704503 for CODE 39) so only 59/360 rows match YIELD; omitted from long rather than force-joining.
	get_data warns that Images_v2.rar fails extraction (archive entry marked as directory).
	"

	notes <- "
	FTW and DTW are per-plant tuber weights (g) mapped to fw_tubers and dw_tubers; no spacing/plot area is given to convert to kg/ha.
	DM is recorded as a proportion (0.16-0.294, matching DTW/FTW) and converted to yield_moisture (%).
	Repeated in-season ecophysiology and drone remote sensing sheets (CC: canopy cover 0-1 -> ground_cover % and leaf area m2/plant; NDVI; A & gs_max: net photosynthesis and max stomatal conductance; PRI) are merged into long by (record_id, DAP) with 100% key match.
	Not processed: Minicore_2017_v2.xlsx sheet D13 (carbon isotope discrimination, mismatched INSTN codes) and NDVI standard error (SE).
	Not processed: Image_description_v2.xlsx: drone flight/image metadata.
	Not processed: MINICORE 2017 DATA SET.xls (v1), MINICORE 2017 NOTES.pdf, Data_dictionary.xls, Data_dictionary_v2.xlsx.
	Not processed: Images/Minicore_NIRRG_*.tif (14 multispectral drone images) and Images_v2.rar.
	"

	uri <- "doi:10.21223/P3/DCCPQH"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "augmented",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "fw_tubers;dw_tubers;yield_moisture;ground_cover;NDVI;photosynthesis_;stomatal_conductance_;PRI_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Minicore_2017_v2.xlsx"]
	r <- carobiner::read.excel(f, sheet="YIELD")
	num <- function(x) {
		y <- trimws(as.character(x))
		y[y %in% c("", "NA", ".")] <- NA_character_
		as.numeric(y)
	}
	d <- data.frame(
		crop = "potato",
		variety_code = trimws(as.character(r$INSTN)),
		variety = trimws(as.character(r$CODE)),
		block_id = trimws(as.character(r$BLOCK)),
		plant_id_ = trimws(as.character(r$PLANT)),
		harvest_days = as.integer(round(num(r$DAP))),
		fw_tubers = num(r$FTW),
		dw_tubers = num(r$DTW),
		yield_moisture = 100 - num(r$DM) * 100,
		planting_date = "2017-07",
		harvest_date = "2017-11",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		latitude = -12.076289,
		longitude = -76.948417,
		geo_from_source = TRUE,
		trial_id = "Minicore_2017",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d$variety[is.na(d$variety) | !nzchar(d$variety)] <- d$variety_code[is.na(d$variety) | !nzchar(d$variety)]
	d$treatment <- d$variety
	d$plot_id <- paste(d$block_id, d$variety_code, d$plant_id_, sep="_")
	d$record_id <- seq_len(nrow(d))

	# Integrate repeated in-season remote sensing and ecophysiology sheets into long
	key_map <- d[, c("plot_id", "record_id")]
	mk_long <- function(sheet) {
		x <- carobiner::read.excel(f, sheet=sheet, na=c("", "NA", "."))
		x$plot_id <- paste(trimws(as.character(x$BLOCK)), trimws(as.character(x$INSTN)), trimws(as.character(x$PLANT)), sep="_")
		x$DAP <- as.integer(round(num(x$DAP)))
		merge(x, key_map, by="plot_id", all.x=FALSE)
	}
	rcc <- mk_long("CC")
	lcc <- data.frame(
		record_id = rcc$record_id,
		DAP = rcc$DAP,
		leaf_area_ = num(rcc$LA),
		ground_cover = num(rcc$CC) * 100
	)
	rndvi <- mk_long("NDVI")
	lndvi <- data.frame(
		record_id = rndvi$record_id,
		DAP = rndvi$DAP,
		NDVI = num(rndvi$NDVI)
	)
	ra <- mk_long("A & gs_max")
	la <- data.frame(
		record_id = ra$record_id,
		DAP = ra$DAP,
		photosynthesis_ = num(ra$A),
		stomatal_conductance_ = num(ra$gs_max)
	)
	rpri <- mk_long("PRI")
	lpri <- data.frame(
		record_id = rpri$record_id,
		DAP = rpri$DAP,
		PRI_ = num(rpri$PRI)
	)
	dlong <- merge(lcc, lndvi, by=c("record_id", "DAP"), all=TRUE)
	dlong <- merge(dlong, la, by=c("record_id", "DAP"), all=TRUE)
	dlong <- merge(dlong, lpri, by=c("record_id", "DAP"), all=TRUE)
	mcols <- c("leaf_area_", "ground_cover", "NDVI", "photosynthesis_", "stomatal_conductance_", "PRI_")
	dlong <- dlong[rowSums(!is.na(dlong[, mcols])) > 0, ]
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
