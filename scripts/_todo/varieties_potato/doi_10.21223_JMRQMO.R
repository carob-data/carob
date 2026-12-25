# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tuber_phenolics: total phenolic compounds in tubers, expressed as chlorogenic acid (mg/100 g dry weight).

carob_script <- function(path) {

"
Dataset for: Field Evaluation and Nutritional Analysis of Phureja Collection Native Potatoes in Comas - Junin, 2006

An evaluation was carried out on 192 varieties from the Phureja potato collection. The assessment took place in the Comas locality in Junin during the 2006 growing season. Additionally, nutritional analyses were conducted for micronutrients, vitamin C, carotenoids, polyphenols, and a morphological characterization.
"

issues <- "
	The abstract mentions carotenoids, but there are no carotenoid data in the files.
	The polyphenol workbook gives 2006-10-25 as harvest date; the other files give 2006-09-21 (used).
"

notes <- "
	Missing: yield, fertilizer, irrigation, on_farm.
	Records of the three workbooks are matched by laboratory code (all vitamin C and polyphenol samples match).
	rep is the last digit of the laboratory code; the Block column disagrees with it for a few samples.
	Accession names are not unique (many are Unknown), so treatment is the CIP number.
	The planting date of two workbooks (April 2005) is wrong; 2006-05-09 from the other two is used.
	Concentrations below the detection limit are set to 0; Cr, Se and Pb were never detected and are omitted.
	NOT PROCESSED: fresh-weight concentrations, which follow from the dry-weight values and dry matter.
	NOT PROCESSED: morphological descriptor scores (no key to the codes) and solar radiation (no unit).
"

	uri <- "doi:10.21223/JMRQMO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn;vitamin_C;tuber_phenolics",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	fmin <- ff[basename(ff) == "TMIN200605_COMAS_Phureja_Collection_Field.xls"]
	fvit <- ff[basename(ff) == "TVIT200605_COMAS_Phureja_Collection_Field.xls"]
	fphe <- ff[basename(ff) == "TPHEN200605_COMAS_Phureja_Collection_Field.xls"]
	fmor <- ff[basename(ff) == "TMORP200605_COMAS_Phureja_Collection.xls"]

	r1 <- carobiner::read.excel(fmin, sheet="Minerals", skip=5)
	r2 <- carobiner::read.excel(fvit, sheet="VitaminC", skip=5)
	r3 <- carobiner::read.excel(fphe, sheet="Polyphenols", skip=5)
	r4 <- carobiner::read.excel(fmor, sheet="Weather_data")

	code <- gsub(" ", "", r1$Identification)

	d <- data.frame(
		# used to join the three workbooks
		lab_code = round(as.numeric(r1[["Code laboratory"]]), 1),
		variety = ifelse(r1[["Accession name"]] == "Unknown", code, r1[["Accession name"]]),
		variety_code = code,
		treatment = code,
		yield_moisture = 100 - as.numeric(r1[["Percentage Dry matter(%)"]])
	)
	d$rep <- as.integer(round(10 * (d$lab_code %% 1)))

	# mg/kg to mg/g; "< x" is below the detection limit
	for (el in c("Fe", "Mn", "B", "Cu", "Zn", "Ca", "Mg", "K", "P", "S", "Na", "Al", "Ti", "Cd", "Mo", "Co", "Ni")) {
		x <- r1[[grep(paste0("^", el, " \\(mg/kg,DW"), names(r1))]]
		d[[paste0("tuber_", el)]] <- as.numeric(sub("^<.*", "0", x)) / 1000
	}

	vit <- data.frame(
		lab_code = round(as.numeric(r2[["Code laboratory"]]), 1),
		vitamin_C = as.numeric(r2[["Ascorbic acid (mg/100g,FW)"]])
	)
	phe <- data.frame(
		lab_code = round(as.numeric(r3[["Code laboratory"]]), 1),
		tuber_phenolics = as.numeric(r3[[grep("mg/100g,DW", names(r3))]])
	)
	d <- merge(d, vit, by="lab_code", all.x=TRUE)
	d <- merge(d, phe, by="lab_code", all.x=TRUE)
	d$lab_code <- NULL

	# site description and layout from the Minimal, Identification and Installation sheets
	site <- data.frame(
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Concepción",
		adm3 = "Comas",
		location = "Comas",
		latitude = -11.7178,
		longitude = -75.0814,
		elevation = 3081,
		geo_from_source = TRUE
	)
	d <- data.frame(site, d,
		trial_id = "Comas_phureja_2006",
		is_survey = FALSE,
		crop = "potato",
		yield_part = "tubers",
		planting_date = "2006-05-09",
		harvest_date = "2006-09-21",
		plot_area = 2.16,
		plant_spacing = 30,
		row_spacing = 90,
		seed_density = 37037
	)

	wth <- data.frame(site,
		date = as.character(as.Date(r4$DATE)),
		tmax = r4$TMAX,
		tmin = r4$TMIN,
		rhmn = r4$RHMIN,
		prec = r4$RAIN
	)

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
