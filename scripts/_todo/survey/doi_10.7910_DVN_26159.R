# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_type_: lowland or upland parcel
# establishment_method_: rice crop establishment code (TPR = transplanted, DSR = dry direct seeded, WSR = wet direct seeded)

carob_script <- function(path) {

"
CPWF-IFAD baseline survey in Vietnam

This farm household survey is an activity under the socio-economic component of the project entitled 'Managing Rice Landscapes in Marginal Uplands for Household Food Security and Environmental Sustainability'. The objective of the project is to improve food security of farming households in the marginal highlands through more efficient production over the rice landscape. The socio-economic component focuses on analyzing how various component technologies contribute to improving farmers' livelihoods. Specific objectives are a) to describe and understand existing farm practices and livelihoods in the marginal uplands; b) to identify possible points of intervention for improving productivity and food security and initiating income growth; and c) to serve as a baseline for future impact assessment studies. Results of the survey were used in another project entitled 'Rice Landscape Management for Raising Water Productivity, Conserving Resources, and Improving Livelihoods in Upper Catchments of the Mekong and Red River Basins'.
"

	issues <- "
	No coordinates. Georeference villages Suoi Giang and Nam Bung (Van Chan district, Yen Bai province) manually.
	The code-table grades (P 22, NPK 3-10-5, K 51) are assumed to be oxide grades; verify. NPK 3-10-5 may be a mis-ordered 5-10-3.
	Lowland plot area = parcel area; when a parcel has several plots in a season, yield may be underestimated. Verify.
	Upland use covers 2001-2005; fertilizer data are only merged to 2005 records (Rice inputs refers to the reference year). Check that this is right.
	Mixed cropping (Cropping = 2): the code description gives area shares used to \"estimate area for mixed crops\"; unclear if Area already reflects this split.
	Crop code 20 \"Keo (glue tree)\" (Acacia) mapped to \"acacia\", which is not a terminag crop. Crop code 33 \"Rong\" mapped to taro (code description: \"Rong (Taro)\").
	yield_part for tea (leaves), cinnamon (bark? set to \"stems\"), and acacia (\"wood\") needs checking.
	Upland \"Plot\" contains \"1&2\" in one row (read as NA by read.excel: \"Expecting numeric\" warning).
	Not processed: Assets, Consumption-Food security, Crop disposal, Family info (head age/sex/education), Income, Nonrice inputs (costs), Others (credit, practices, irrigation), Rice inputs Labor, seed/organic/pesticide costs.
	write_files: missing coordinates; crop \"acacia\" invalid; yield out of bounds and \"high crop yield\" (cassava/maize/taro up to 900000 kg/ha) on very small upland plots (0.002-0.05 ha) - check area units/typos; seed_rate up to 24000 kg/ha for the same reason; 5 exact duplicate records (e.g. hh 1-26 tea) in Upland use; NA yield where Prod is empty.
	"

	notes <- "
	Household-head characteristics are from the household module matched by survey household ID.
	CPWF-IFAD baseline household survey (2006), Van Chan district, North Vietnam; 2 villages (code description: 1 = Suoi Giang, 2 = Nam Bung), ~200 farmers.
	Sheets are \"Excel forms\": several descriptive header rows, short variable names in the last header row (skip=8 or 7). Some leading helper columns (UpLow, x, Sort) are ignored.
	Main records: Landhold-Landuse.xls \"Lowland use\" (crops grown in the lowland in 2005) and \"Upland use\" (crops grown on upland parcels 2001-2005, column Year).
	One row per household x land type x parcel x plot x season x year x crop. yield = Prod (kg) / Area (ha). Rice production is rough rice (paddy) per the code description.
	Lowland \"Area\" in the plot columns is empty; the parcel area from the land resource sheet (helper column 2) is used instead.
	Crop, variety, establishment codes decoded from \"Code description.xls\".
	Fertilizer from \"Rice inputs.xls\" Input sheet (rice only, 2005), merged by village, farmer, parcel, plot, season and land type; kg product / Area (ha).
	Nutrient contents from the code description: urea 46-0-0; \"Phosphorus\" 0-22-0; mixed NPK 3-10-5; potassium 0-0-51. These are treated as N-P2O5-K2O grades and converted to elemental P (/2.29) and K (/1.2051).
	Missing: Unreported: irrigated.
	Not processed: Project details.xlsx: not read. sheet PROJECT: Title of the Study, ...2, CPWF-IFAD baseline survey in Vietnam. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.7910/DVN/26159"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "CPWF-IFAD",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6",
		carob_completion = 35,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Landhold-Landuse.xls"]
	f2 <- ff[basename(ff) == "Rice inputs.xls"]
	fHh <- ff[basename(ff) == "Family info.xls"]
	r1 <- carobiner::read.excel(f1, sheet="Lowland use", skip=8)
	r2 <- carobiner::read.excel(f1, sheet="Upland use", skip=8, col_types="text")
	r3 <- carobiner::read.excel(f2, sheet="Input", skip=7)
	rHh <- carobiner::read.excel(fHh, sheet="Family info", skip=6, col_types="text")

	# Crop code 20 ("Keo"/acacia) is not in terminag values_crop; set crop to NA and retain crop_label_
	crops <- c("1"="rice", "3"="maize", "5"="groundnut", "14"="cassava", "15"="soybean", "16"="tea",
		"19"="cinnamon", "24"="cabbage", "25"="pumpkin", "26"="ginger", "28"="longan", "33"="taro")
	varieties <- c("1"="Nhi Uu 838", "2"="Red non-glutinous", "3"="Striped non-glutinous", "4"="White non-glutinous",
		"5"="White sticky", "6"="Loc rice", "7"="Local sticky", "8"="Tien Uu 63", "9"="Non-glutinous")
	cem <- c("1"="TPR", "2"="DSR", "3"="WSR")

	d1 <- data.frame(
		village = r1$Village,
		farmer = r1$Farmer,
		field_id = as.character(r1$Parcel),
		plot_id = as.character(r1$Plot),
		season = c("wet", "dry")[r1$Season],
		planting_date = "2005",
		crop_code = r1$Crop,
		intercropped = r1$Cropping == 2,
		field_size = r1[["Area...2"]],
		production = r1$Prod,
		variety = varieties[as.character(r1$Variety)],
		variety_type = c("modern", "traditional")[r1$MVTV],
		variety_traits = c("glutinous", "non-glutinous")[r1$Glut],
		establishment_method_ = cem[as.character(r1$CEMethod)],
		land_type_ = "lowland"
	)

	d2 <- data.frame(
		village = as.numeric(r2$Village),
		farmer = as.numeric(r2$Farmer),
		field_id = trimws(r2$Parcel),
		plot_id = trimws(r2$Plot),
		season = c("wet", "dry")[as.integer(r2$Season)],
		planting_date = trimws(r2$Year),
		crop_code = as.numeric(r2$Crop),
		intercropped = as.numeric(r2$Cropping) == 2,
		field_size = as.numeric(r2$Area),
		production = as.numeric(r2$Prod),
		seed_rate = as.numeric(r2$Seed) / as.numeric(r2$Area),
		variety = varieties[trimws(r2$Variety)],
		variety_type = c("modern", "traditional")[as.integer(r2$MVTV)],
		variety_traits = c("glutinous", "non-glutinous")[as.integer(r2$Glut)],
		establishment_method_ = cem[trimws(r2$CEMethod)],
		land_type_ = "upland"
	)

	d <- carobiner::bindr(d1, d2)
	d <- d[!is.na(d$crop_code), ]
	d$crop <- unname(crops[as.character(d$crop_code)])
	d$crop_label_ <- ifelse(d$crop_code == 20, "acacia", NA_character_)
	d$yield <- d$production / d$field_size
	d$planting_method <- ifelse(d$establishment_method_ == "TPR", "transplanting", "direct seeding")
	d$location <- c("Suoi Giang", "Nam Bung")[d$village]
	d$hhid <- paste(d$village, d$farmer, sep="-")

	# fertilizer on rice, kg product per plot -> kg/ha
	fert <- data.frame(
		land_type_ = tolower(r3$Landtype),
		key = paste(r3$Village, r3$Farmer, r3$Parcel, r3$Plot, r3$Season),
		OM_amount = r3$OrgQty / r3$Area
	)
	# empty quantity cells in the input form are taken to mean the product was not used
	for (v in c("FertQty1", "FertQty2", "FertQty3", "FertQty4")) {
		r3[[v]][is.na(r3[[v]])] <- 0
	}
	fert$N_fertilizer <- (0.46 * r3$FertQty1 + 0.03 * r3$FertQty3) / r3$Area
	fert$P_fertilizer <- (0.22 * r3$FertQty2 + 0.10 * r3$FertQty3) / 2.29 / r3$Area
	fert$K_fertilizer <- (0.05 * r3$FertQty3 + 0.51 * r3$FertQty4) / 1.2051 / r3$Area
	fert$fertilizer_type <- apply(r3[, c("FertQty1", "FertQty2", "FertQty3", "FertQty4")] > 0, 1,
		function(i) paste(c("urea", "SSP", "NPK", "KCl")[i], collapse="; "))
	fert$fertilizer_type[fert$fertilizer_type == ""] <- "none"

	d$key <- paste(d$village, d$farmer, d$field_id, d$plot_id, c(wet=1, dry=2)[d$season])
	d$key[d$crop != "rice" | d$planting_date != "2005"] <- NA
	d <- merge(d, fert, by=c("land_type_", "key"), all.x=TRUE)

	d$village <- d$farmer <- d$crop_code <- d$production <- d$key <- NULL

	d$country <- "Vietnam"
	d$adm1 <- "Yen Bai"   # Van Chan district is in Yen Bai province
	d$adm2 <- "Van Chan"
	geo <- data.frame(
		location = c("Suoi Giang", "Nam Bung"),
		latitude = c(21.595, 21.685),
		longitude = c(104.555, 104.535)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- "grain"
	d$yield_part[is.na(d$crop)] <- NA
	d$yield_part[d$crop == "cassava"] <- "roots"
	d$yield_part[d$crop == "taro"] <- "tubers"
	d$yield_part[d$crop == "ginger"] <- "rhizome"
	d$yield_part[d$crop %in% c("tea", "cabbage")] <- "leaves"
	d$yield_part[d$crop %in% c("pumpkin", "longan")] <- "fruit"
	d$yield_part[d$crop == "groundnut"] <- "pod"
	d$yield_part[d$crop == "cinnamon"] <- "stems"
	d <- unique(d)

	# Retain a household-level value only when the source has one distinct head record.
	dHh <- data.frame(
		hhid = paste(rHh$Village, rHh$Farmer, sep="-"),
		age = as.numeric(rHh$HdAge),
		sex = unname(c("1"="male", "2"="female")[trimws(rHh$HdGender)]),
		education_years = as.numeric(rHh$HdEducYrs)
	)
	dHh <- unique(dHh[!is.na(dHh$hhid), ])
	repeated <- duplicated(dHh$hhid) | duplicated(dHh$hhid, fromLast=TRUE)
	dHh <- dHh[!repeated, ]
	d <- merge(d, dHh, by="hhid", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
