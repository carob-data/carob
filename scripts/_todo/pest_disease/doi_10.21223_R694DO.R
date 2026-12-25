# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Dataset for: Integrated management of late blight data

The integrated management of late blight was assessed in 3 sites: Njabini, Limuru and University of Nairobi in Kenya. The experiment consisted of 3 repetitions, 8 treatments and 1 control with 9 varieties, where the yield and late blight resistance were calculated"

	issues <- "
	The planting and harvest dates, fertilizer and irrigation are not reported.
	108 of the 189 records are also in dataset 6RV436: all 45 of Njabini and 63 of the 84 of Limuru.
	The units of the fungicide amounts in the treatment names are not all given.
	"

	notes <- "
	The University of Nairobi records are from its field station at Kabete, not the campus.
	The records of Limuru with 'Agrifos 65 ml' (21) and of the University of Nairobi (60) are not in 6RV436.
	The planting years of Njabini (2010) and Limuru (2011) are from 6RV436.
	Split-plot trials with varieties and fungicide treatments, and three replicates.
	AUDPC in percent-days was divided by 100.
	Yield is the total tuber yield, adjusted (TTYA).
	Agrifos and Agriphite are phosphonates, Ridomil is metalaxyl and mancozeb, Oshothane is mancozeb, Mistress is cymoxanil and mancozeb.
	Plot size is from the publication: 3 x 3 m with four rows of ten tubers.
	Plot numbers are not included because they are not unique within a site.
	The resistance to late blight is a characteristic of the variety and not an observation.
	Asante, Tigoni and Desiree are also known as Victoria, IDIAP 92 and CIP800048.
	"

	uri <- "doi:10.21223/R694DO"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = "https://www.tropentag.de/2012/abstracts/links/Atieno_qsvus9Kp.pdf",
		project = NA,
		related_to = "overlaps:doi_10.21223_6RV436",
		design = "Split-plot with 3 replicates",
		data_type = "experiment",
		treatment_vars = "variety;fungicide_product",
		response_vars = "yield;AUDPC;rAUDPC",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 4
	)

	f <- ff[basename(ff) == "12582_Data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Data")
	r2 <- carobiner::read.excel(f, sheet="Material_List", na=c("", "NA"))

	d <- data.frame(
		trial_id = r1$SITE,
		country = "Kenya",
		location = r1$SITE,
		crop = "potato",
		variety = r1$ACCENAME,
		variety_code = ifelse(grepl("^CIP", r1$INSTN), r1$INSTN, NA),
		variety_traits = paste(tolower(r1$RLB), "to late blight"),
		treatment = r1$TREATMENT,
		rep = as.integer(r1$REP),
		plot_area = 9,
		row_spacing = 75,
		plant_spacing = 30,
		plant_density = 44444,
		on_farm = FALSE,
		is_survey = FALSE,
		yield = as.numeric(r1$TTYA) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		disease = "potato late blight",
		pathogen = "Phytophthora infestans",
		AUDPC = as.numeric(r1$AUDPC) / 100,
		rAUDPC = as.numeric(r1$rAUDPC),
		harvest_date = as.character(NA),
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA)
	)

	fungicides <- data.frame(
		treatment = c("Control", "Agrifos", "Agrifos 110 ml", "Agrifos 65 ml", "Agrifos 400", "Agriphite 600", "Ridomil+Mancozeb", "Ridomil + Mancozeb", "Oshothane +Mistress"),
		fungicide_product = c("none", rep("phosphonate", 5), rep("metalaxyl;mancozeb", 2), "mancozeb;cymoxanil")
	)
	d <- merge(d, fungicides, by="treatment", all.x=TRUE)
	d$fungicide_used <- d$fungicide_product != "none"

	pedigree <- data.frame(
		variety_code = r2$INSTN,
		variety_pedigree = paste(r2$FEMALE, r2$MALE, sep=" x ")
	)
	pedigree <- pedigree[!is.na(r2$FEMALE), ]
	d <- merge(d, pedigree, by="variety_code", all.x=TRUE)

	# Njabini and Limuru are from GeoNames; the links are in dataset 6RV436.
	# The GeoNames link for the University of Nairobi is the main campus, which is not a
	# field site. Atieno et al., "Evaluation of field resistance stability of potato
	# cultivars to late blight", place the field station at Kabete, 1d16'S 36d43'E, 1826 m.
	geo <- data.frame(
		location = c("Njabini", "Limuru", "UoN"),
		adm1 = c("Nyandarua", "Kiambu", "Nairobi"),
		longitude = c(36.6667, 36.6421, 36.7167),
		latitude = c(-0.7167, -1.1136, -1.2667),
		elevation = c(NA, NA, 1826),
		geo_uncertainty = c(5000, 5000, 2000),
		geo_from_source = FALSE,
		geo_source = c("GeoNames", "GeoNames", "publication"),
		planting_date = c("2010", "2011", NA)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$location <- carobiner::replace_values(d$location, "UoN", "University of Nairobi")

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
