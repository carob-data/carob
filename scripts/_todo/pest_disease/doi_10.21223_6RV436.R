# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Integrated management of late blight on potato

Integrated management of late blight on potato
"

	issues <- "
	The planting and harvest dates, fertilizer, irrigation, and the fungicide products, rates and application dates are not reported.
	108 of the 189 records of dataset R694DO are also in this dataset: all 45 of Njabini and 63 of the 84 of Limuru.
	SEASON is 'LR2' for the second 2011 trial at the University of Nairobi. The data dictionary does not explain it, and it was treated as long rains.
	"

	notes <- "
	Split-plot trials with varieties and fungicide treatments, at four sites in Kenya between 2010 and 2014.
	Three replicates, except in the 2012 University of Nairobi and the 2014 Limuru trials, which had four.
	Only the marketable tuber yield, adjusted (MTYA) is reported. It is stored in both yield and yield_marketable. There is no total tuber yield (unlike TTYA in R694DO).
	The records of Koibatek (63), of Limuru 2014 (24) and of the University of Nairobi (114) are not in R694DO.
	AUDPC in percent-days was divided by 100.
	Plot size is from the publication: 3 x 3 m with four rows of ten tubers.
	Phosphonate, and metalaxyl alternated with mancozeb, were the fungicide treatments.
	The resistance to late blight (RLB) is a characteristic of the variety and not an observation.
	Asante, Tigoni and Desiree are also known as Victoria, IDIAP 92 and CIP800048.
	The coordinates of Limuru, Njabini and Koibatek are from the GeoNames links in 4296_Localities.xlsx.
	'UoN' is the University of Nairobi field station at Kabete. The GeoNames link in 4296_Localities.xlsx is to the main campus in central Nairobi, which is not a field site.
	NOT PROCESSED
	Disease_Pressure, Pressure, Disease_reduction, Relative_to_Asante and Yield_increase_relative_to_control in the Data sheet. They are classifications and ratios derived from AUDPC and MTYA.
	The Calculate_Efficacy and results sheets. They hold the same data in a wider layout, and summaries of the fungicide efficacy.
	"

	uri <- "doi:10.21223/6RV436"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=2,
		data_organization = "CIP",
		publication = "https://www.tropentag.de/2012/abstracts/links/Atieno_qsvus9Kp.pdf",
		project = NA,
		related_to = "overlaps:doi_10.21223_R694DO",
		design = "Split-plot with 3 or 4 replicates",
		data_type = "experiment",
		treatment_vars = "variety;fungicide_product",
		response_vars = "yield;yield_marketable;AUDPC;rAUDPC",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "4296_Data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Data")

	d <- data.frame(
		trial_id = paste(r1$SITE, r1$YEAR, sep="_"),
		country = "Kenya",
		location = r1$SITE,
		planting_date = substr(r1$YEAR, 1, 4),
		season = "long rains",
		crop = "potato",
		variety = r1$ACCENAME,
		variety_code = r1$ACCENUMB,
		variety_traits = paste(tolower(r1$RLB), "to late blight"),
		treatment = r1$TREATMENT,
		rep = as.integer(r1$REP),
		plot_area = 9,
		row_spacing = 75,
		plant_spacing = 30,
		plant_density = 44444,
		on_farm = FALSE,
		is_survey = FALSE,
		stress = "disease",
		# MTYA is the marketable tuber yield, adjusted (t/ha)
		yield = as.numeric(r1$MTYA) * 1000,
		yield_marketable = as.numeric(r1$MTYA) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		disease = "potato late blight",
		pathogen = "Phytophthora infestans",
		AUDPC = as.numeric(r1$AUDPC) / 100,
		rAUDPC = as.numeric(r1$rAUDPC)
	)

	fungicides <- data.frame(
		treatment = c("Control", "Metalaxyl + Mancozeb", "Phosphonate"),
		fungicide_product = c("none", "metalaxyl;mancozeb", "phosphonate")
	)
	d <- merge(d, fungicides, by="treatment", all.x=TRUE)
	d$fungicide_used <- d$fungicide_product != "none"

	# Coordinates are from the GeoNames links in 4296_Localities.xlsx, except for the
	# University of Nairobi field station at Kabete, which is at 1 16 S, 36 43 E, 1826 m
	# according to Atieno et al. "Evaluation of field resistance stability of potato cultivars to late blight"
	geo <- data.frame(
		location = c("UoN", "Koibatek", "Njabini", "Limuru"),
		adm1 = c("Nairobi", "Baringo", "Nyandarua", "Kiambu"),
		adm2 = c(NA, "Koibatek", NA, "Limuru"),
		longitude = c(36.7167, 35.8600, 36.6667, 36.6421),
		latitude = c(-1.2667, 0.1300, -0.7167, -1.1136),
		elevation = c(1826, NA, NA, NA),
		geo_uncertainty = c(2000, 20000, 5000, 5000),
		geo_from_source = FALSE,
		geo_source = c("publication", "GeoNames", "GeoNames", "GeoNames")
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$location <- carobiner::replace_values(d$location, "UoN", "University of Nairobi")

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
