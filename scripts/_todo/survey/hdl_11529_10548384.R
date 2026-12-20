# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
10.1-Socioeconomic survey data-SRFSI Project-ACIAR-CIMMYT

Under SRFSI project objective 1, various socio-economic surveys to understand farmers’ socio-cultural settings, gender roles, issues and constraints, constraints to surface and groundwater availability, market structure and dynamics, constraints to machinery availability, existence and role of local and regional government and non-government organization partners in technology generation and dissemination, etc. were conducted using focus group discussions (FGDs); literature review, and formal and informal interviews and questionnaire.
"

	issues <- "
	Bangladesh crop-area unit is inferred from the plot-size header (decimals), not repeated on crop-area headers.
	Pulse crops are not identified to species; terminag \"pulse\" is used.
	One Bangladesh summer-paddy plot reaches about 75,000 kg/ha on a tiny area; kept as reported.
	District centroids are used for georeferencing (no household GPS).
	Survey year is not stated on the plot sheets; planting_date is omitted.
	"

	notes <- "
	SRFSI socioeconomic household plot surveys for Bangladesh, Bihar, West Bengal, and Nepal.
	Country is taken from the workbook (Bangladesh, Nepal) or set to India for Bihar and West Bengal.
	Bangladesh plot size and crop areas are in decimals (1 decimal = 0.004046863 ha); yield kg is divided by area.
	Bihar/West Bengal/Nepal per-hectare yield columns are used where labeled kg/ha; unlabeled low medians are treated as t/ha (*1000).
	Monsoon rice = kharif, wheat = rabi, winter paddy = boro, summer paddy = early wet.
	Not processed: Household roster, migration, asset, and decision-making modules (HHs sheets and questionnaire/PDF).
	Not processed: Coded variety columns storing only 1/2/3 without a species/variety name.
	Not processed: Landlord cost-share percentages, pump hours, and vegetables/jute/spices/fallow areas without clear kg/ha yields.
	Not processed: Bangladesh HHs sheet has multi-row headers that are not machine-readable without a codebook rebuild.
	Not processed: Mixed irrigation text values without a single source term.
	"

	uri <- "hdl:11529/10548384"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT;IWMI;CURTIN",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 40,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "1-SRFSI-HH survey-Bangladesh-IWMI.xlsm"]
	f2 <- ff[basename(ff) == "2-SRFSI-HH survey-Bihar -IWMI.xlsx"]
	f3 <- ff[basename(ff) == "3-SRFSI HH survey-Westbengal-IWMI.xls"]
	f4 <- ff[basename(ff) == "4-SRFSI-HH survey-Nepal-IWMI.xls"]

	# r1: Bangladesh plot-crop yields (decimals)
	r1 <- carobiner::read.excel(f1, sheet="Plots", col_types="text")
	# r2: Bihar plot yields
	r2 <- carobiner::read.excel(f2, sheet="plot", col_types="text")
	# r3: West Bengal plot yields
	r3 <- carobiner::read.excel(f3, sheet="plot", col_types="text")
	# r4: Nepal plot yields
	r4 <- carobiner::read.excel(f4, sheet="plot", col_types="text")

	# Explicit non-numeric sentinels before as.numeric (no suppressWarnings)
	to_num <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "-", "NA", "n/a", "N/A", "1-1.5", "(Plot 2)", "(Plot 4)", "Flood")] <- NA_character_
		as.numeric(x)
	}
	blank <- function(x) {
		x <- trimws(as.character(x))
		x[is.na(x) | !nzchar(x) | x %in% c("NA", "0")] <- NA_character_
		x
	}
	yield_part_of <- function(crop) {
		part <- rep("seed", length(crop))
		part[crop %in% c("rice", "wheat", "maize")] <- "grain"
		part[crop == "tobacco"] <- "leaves"
		part
	}
	# Bangladesh binary irrigation flags
	irr_src <- function(tw, pond, canal, none) {
		tw <- to_num(tw); pond <- to_num(pond); canal <- to_num(canal); none <- to_num(none)
		out <- rep(NA_character_, length(tw))
		out[!is.na(none) & none == 1] <- "none"
		out[!is.na(tw) & tw == 1] <- "groundwater"
		out[!is.na(pond) & pond == 1] <- "surface water"
		out[!is.na(canal) & canal == 1] <- "canal"
		out
	}
	# Text irrigation labels used in Bihar / West Bengal / Nepal plot sheets
	map_irr <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[x %in% c("tubewell", "tube", "tube well")] <- "groundwater"
		out[x %in% c("pond")] <- "surface water"
		out[x %in% c("canal")] <- "canal"
		out[x %in% c("none", "no irrigation")] <- "none"
		out
	}

	dec_ha <- 0.4046863 / 100
	# Bangladesh: yield kg / (area decimals * dec_ha)
	bang_crop <- function(area, yld, crop, season, tw, pond, canal, none) {
		a <- to_num(r1[[area]])
		y <- to_num(r1[[yld]])
		ha <- a * dec_ha
		data.frame(
			hhid = blank(r1$Respondent),
			adm2 = blank(r1$District),
			location = blank(r1$Village),
			plot_id = blank(r1[["plot no"]]),
			country = "Bangladesh",
			adm1 = NA_character_,
			crop = crop,
			season = season,
			yield = ifelse(!is.na(y) & !is.na(ha) & ha > 0, y / ha, NA_real_),
			field_size = ha,
			irrigation_source = irr_src(r1[[tw]], r1[[pond]], r1[[canal]], r1[[none]]),
			variety = NA_character_,
			as_kg = TRUE,
			stringsAsFactors = FALSE
		)
	}
	# Column names with embedded newlines
	nm1 <- names(r1)
	maize_yld <- nm1[grepl("Maize yield of maize", nm1)]
	tob_yld <- nm1[grepl("Tobacco yield of Tobacco", nm1)]
	d1 <- rbind(
		bang_crop("Monsoon Rice area cultivated monsoon rice", "Monsoon Rice yield of rice (kg)", "rice", "kharif",
			"Monsoon Rice irrigation for rice (1=tubewell)", "Monsoon Rice irrigation for rice (2=pond)",
			"Monsoon Rice irrigation for rice (3=canal)", "Monsoon Rice irrigation for rice (4=none)"),
		bang_crop("Wheat area cultivated wheat", "Wheat yield of wheat", "wheat", "rabi",
			"Wheat irrigation for wheat (1=tubewell)", "Wheat irrigation for wheat (2=pond)",
			"Wheat irrigation for wheat (3=canal)", "Wheat irrigation for wheat (4=none)"),
		bang_crop("Maize area cultivated maize", maize_yld[1], "maize", NA_character_,
			"Maize irrigation for maize (1=tubewell)", "Maize irrigation for maize (2=pond)",
			"Maize irrigation for maize (3=canal)", "Maize irrigation for maize (4=none)"),
		bang_crop("Pulses area cultivated pulses", "Pulses yield of pulses", "pulse", NA_character_,
			"Pulses irrigation for pulses (1=tubewell)", "Pulses irrigation for pulses (2=pond)",
			"Pulses irrigation for pulses (3=canal)", "Pulses irrigation for pulses (4=none)"),
		bang_crop("Tobacco area cultivated Tobacco", tob_yld[1], "tobacco", NA_character_,
			"Tobacco irrigation for Tobacco (1=tubewell)", "Tobacco irrigation for Tobacco (2=pond)",
			"Tobacco irrigation for Tobacco (3=canal)", "Tobacco irrigation for Tobacco (4=none)"),
		bang_crop("Winter Paddy area cultivated winter paddy", "Winter Paddy yield of winter  paddy", "rice", "boro",
			"Winter Paddy irrigation for Winter Paddy (1=tubewell)", "Winter Paddy irrigation for Winter Paddy (2=pond)",
			"Winter Paddy irrigation for Winter Paddy (3=canal)", "Winter Paddy irrigation for Winter Paddy (4=none)"),
		bang_crop("Summer paddy area cultivated summer paddy", "Summer paddy yield of summer paddy", "rice", "early wet",
			"Summer paddy irrigation for Summer Paddy (1=tubewell)", "Summer paddy irrigation for Summer Paddy (2=pond)",
			"Summer paddy irrigation for Summer Paddy (3=canal)", "Summer paddy irrigation for Summer Paddy (4=none)")
	)

	bih <- function(yld, crop, season, irr_col, variety=NULL, as_kg=TRUE) {
		data.frame(
			hhid = blank(r2$respondentno),
			adm2 = blank(r2$Nameofdistricts),
			location = blank(r2$Nodes),
			plot_id = NA_character_,
			country = "India",
			adm1 = "Bihar",
			crop = crop,
			season = season,
			yield = to_num(r2[[yld]]),
			field_size = to_num(r2$sizeofplothectares),
			irrigation_source = map_irr(r2[[irr_col]]),
			variety = if (is.null(variety)) NA_character_ else blank(r2[[variety]]),
			as_kg = as_kg,
			stringsAsFactors = FALSE
		)
	}
	d2 <- rbind(
		bih("Yieldkgperhectare_MonsoonRice", "rice", "kharif", "irrigationforrice", "varietyofrice", TRUE),
		bih("YieldKgperHectare_Wheat", "wheat", "rabi", "irrigationforwheat", "varietyofwheat", TRUE),
		bih("yieldofmaizeperhectare", "maize", NA_character_, "irrigationforMaize", NULL, FALSE),
		bih("yieldofpulsesperhectare", "pulse", NA_character_, "irrigationforpulses", "varietyofpulses", FALSE),
		bih("yieldofsummerpaddyperhectare", "rice", "early wet", "irrigation_SummerPaddy", "varietyofsummmerpaddy", FALSE)
	)

	wb <- function(yld, crop, season, irr_col, variety=NULL, as_kg=TRUE) {
		data.frame(
			hhid = blank(r3$respondentno),
			adm2 = blank(r3$Nameofdistricts),
			location = blank(r3$Nodes),
			plot_id = blank(r3$plotno),
			country = "India",
			adm1 = "West Bengal",
			crop = crop,
			season = season,
			yield = to_num(r3[[yld]]),
			field_size = to_num(r3$SixeofPlot),
			irrigation_source = map_irr(r3[[irr_col]]),
			variety = if (is.null(variety)) NA_character_ else blank(r3[[variety]]),
			as_kg = as_kg,
			stringsAsFactors = FALSE
		)
	}
	d3 <- rbind(
		wb("yieldofmonsoonriceperhectarekg", "rice", "kharif", "irrigationfoMonsoonrrice", "varietyofrice1kanchimansulirada1", TRUE),
		wb("yieldofwheatperhectare", "wheat", "rabi", "irrigationforwheat", "varietyofwheat", FALSE),
		wb("yieldofmaizeperhectare", "maize", NA_character_, "irrigationforMaize", NULL, FALSE),
		wb("yieldofpulsesperhectare", "pulse", NA_character_, "irrigationforpulses", "varietyofpulses", FALSE),
		wb("yieldofsummerpaddyperhectare", "rice", "early wet", "irrigationforSummerPaddy", "varietyofsummmerpaddy", FALSE)
	)

	nep <- function(yld, crop, season, irr_col, as_kg) {
		data.frame(
			hhid = blank(r4$form_no),
			adm2 = blank(r4$Districts),
			location = blank(r4$Nodes),
			plot_id = NA_character_,
			country = "Nepal",
			adm1 = NA_character_,
			crop = crop,
			season = season,
			yield = to_num(r4[[yld]]),
			field_size = to_num(r4$size_of_plot),
			irrigation_source = map_irr(r4[[irr_col]]),
			variety = NA_character_,
			as_kg = as_kg,
			stringsAsFactors = FALSE
		)
	}
	d4 <- rbind(
		nep("yieldofricekgperha", "rice", "kharif", "irrigationforrice", TRUE),
		nep("Yieldofwheatkgperha", "wheat", "rabi", "irrigation_for_wheat", TRUE),
		nep("yield_pulses_ha", "pulse", "rabi", "irrig_for_pulses", FALSE)
	)

	d <- rbind(d1, d2, d3, d4)
	d <- d[!is.na(d$yield) & !is.na(d$hhid), ]

	# Unlabeled yield columns with median < 40 are t/ha
	unk <- !d$as_kg & !is.na(d$yield) & d$yield > 0
	if (any(unk) && median(d$yield[unk]) < 40) {
		d$yield[!d$as_kg] <- d$yield[!d$as_kg] * 1000
	}
	d$as_kg <- NULL

	d$yield_part <- yield_part_of(d$crop)
	d$yield_isfresh <- FALSE
	d$irrigated <- ifelse(is.na(d$irrigation_source), NA,
		ifelse(d$irrigation_source == "none", FALSE, TRUE))
	d$irrigation_source[d$irrigation_source == "none"] <- NA_character_
	d$trial_id <- paste(d$country, d$hhid, d$crop, d$season, d$plot_id, sep="_")
	d$trial_id <- make.unique(d$trial_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$adm1 <- carobiner::fix_name(d$adm1, "title")
	d$adm2 <- carobiner::fix_name(d$adm2, "title")
	d$adm2[d$adm2 == "Chapai Nawabgonj"] <- "Chapai Nawabganj"
	d$adm1[d$adm2 %in% c("Chapai Nawabganj", "Rajshahi")] <- "Rajshahi"
	d$adm1[d$adm2 %in% c("Dinajpur", "Rangpur")] <- "Rangpur"
	d$adm1[d$adm2 == "Dhanusha"] <- "Madhesh"
	d$adm1[d$adm2 == "Sunsari"] <- "Koshi"
	d$location <- carobiner::fix_name(d$location, "title")
	d$variety <- carobiner::fix_name(d$variety, "title")

	geo <- data.frame(
		adm2 = c("Chapai Nawabganj", "Dinajpur", "Rajshahi", "Rangpur", "Madhubani", "Purnea",
			"Cooch Behar", "Malda", "Dhanusha", "Sunsari"),
		latitude = c(24.596, 25.622, 24.374, 25.744, 26.353, 25.777, 26.324, 25.011, 26.727, 26.627),
		longitude = c(88.277, 88.633, 88.604, 89.275, 86.071, 87.475, 89.446, 88.141, 85.925, 87.176),
		geo_uncertainty = 35000,
		geo_source = "district centroid",
		geo_from_source = FALSE,
		stringsAsFactors = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE, sort=FALSE)
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
