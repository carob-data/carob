# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fungicide_class_: fungicide management class ("control", "conventional", or "phosphonate").

carob_script <- function(path) {

"
Dataset for: Integrated management of late blight data

The integrated management of late blight was assessed in 3 sites: Njabini, Limuru and University of Nairobi in Kenya. The experiment consisted of 3 repetitions, 8 treatments and 1 control with 9 varieties, where the yield and late blight resistance were calculated
"

	issues <- "
	No planting/harvest dates, fertilizer rates, irrigation, or yield moisture; Kenya site coordinates from gazetteer (geo_from_source = FALSE).
	"

	notes <- "
	AUDPC (%-days, 0-3030) is divided by 100 to match terminag fraction-days.
	RLB (Resistant / Moderately Resistant / Susceptible) is stored in disease_severity.
	Fungicide treatments are unpacked into fungicide_used, fungicide_product (active ingredients: Ridomil+Mancozeb -> metalaxyl; mancozeb, Oshothane+Mistress -> mancozeb; cymoxanil, Agrifos/Agriphite -> phosphonate), and fungicide_class_ (from CLASS); original product/rate label stays in treatment.
	Not processed: Material_List Accession_Code.
	Not processed: 12582_DataDictionary_ElementDescription.xlsx, 17582_DataDictionary_UniqueIdentifier.xls: codebooks.
	"

	uri <- "doi:10.21223/R694DO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;fungicide_used;fungicide_product;fungicide_class_",
		response_vars = "yield;AUDPC;rAUDPC;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "12582_Data.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	r1 <- carobiner::read.excel(f, sheet="Material_List")
	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	variety <- chr(r$ACCENAME)
	vcode <- chr(r$INSTN)
	variety[is.na(variety)] <- vcode[is.na(variety)]

	trt <- gsub("\\s*\\+\\s*", " + ", chr(r$TREATMENT))
	fclass <- tolower(chr(r$CLASS))
	fused <- fclass != "control"
	fprod <- rep(NA_character_, length(trt))
	fprod[fclass == "control"] <- "none"
	fprod[fclass == "phosphonate"] <- "phosphonate"
	fprod[grepl("Ridomil", trt, ignore.case=TRUE)] <- "metalaxyl; mancozeb"
	fprod[grepl("Oshothane", trt, ignore.case=TRUE)] <- "mancozeb; cymoxanil"

	d <- data.frame(
		crop = "potato",
		plot_id = as.character(r$PLOT),
		rep = as.integer(r$REP),
		treatment = trt,
		fungicide_used = fused,
		fungicide_product = fprod,
		fungicide_class_ = fclass,
		variety_code = vcode,
		variety = variety,
		yield = as.numeric(r$TTYA) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		AUDPC = as.numeric(r$AUDPC) / 100,
		rAUDPC = as.numeric(r$rAUDPC),
		disease = "potato late blight",
		pathogen = "Phytophthora infestans",
		disease_severity = chr(r$RLB),
		stress = "disease",
		location = chr(r$SITE),
		country = "Kenya",
		trial_id = chr(r$SITE),
		on_farm = NA,
		is_survey = FALSE
	)
	# Gazetteer coordinates for Kenyan study sites
	geo <- data.frame(
		location = c("Njabini", "Limuru", "UoN"),
		latitude = c(-0.717, -1.107, -1.253),
		longitude = c(36.667, 36.643, 36.743),
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE, sort=FALSE)
	mat <- data.frame(
		variety_code = chr(r1$INSTN),
		female_parent = chr(r1$FEMALE),
		male_parent = chr(r1$MALE),
		variety_population = chr(r1$Population)
	)
	mat <- mat[!is.na(mat$variety_code) & !duplicated(mat$variety_code), ]
	d <- merge(d, mat, by="variety_code", all.x=TRUE, sort=FALSE)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
