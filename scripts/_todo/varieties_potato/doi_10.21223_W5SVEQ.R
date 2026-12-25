# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: National Performance Trials and Durability, Uniformity and Stability data collected to support release of 2 LB resistant  varieties in Kenya

The results of National Performance trials in Kenya. It holds the average of 2 seasons: April-August 2015 and October 2015 to February 2016.
"

issues <- "
	NMTP and TNTP have no stated unit; assumed to be 1000 tubers per ha.
	The scale of the blight (BLT) and bacterial wilt (BWLT) scores is not stated.
	Three candidates have no accession number in the source data.
	The Word file lists CIP398190.200 as susceptible to PVX; the data sheet has the same virus score (1) for all.
"

notes <- "
	Each record is the mean of two seasons (April-August 2015 and October 2015-February 2016) and an unknown number of sites. The planting date is therefore set to 2015, and no harvest date is given.
	TTWP and MTWP (17-31 and 12-23) are in t/ha. The tuber numbers match these weights if they are in 1000 per ha (62 to 98 g per tuber).
	Variety traits are from the table in the Word file.
	MISSING: number and location of the sites, fertilizer, irrigation, tuber moisture.

	NOT PROCESSED
	4415_Data.xlsx: PRLV, PVX, PVY (score is 1 for all varieties); THINN and HARV (not explained); trial administration and percentages above the checks (derived).
"

	uri <- "doi:10.21223/W5SVEQ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;tuber_density;tuber_density_marketable;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "4415_Data.xlsx"]
	f2 <- ff[basename(ff) == "4415_Material_List.xlsx"]

	# variety means
	r1 <- carobiner::read.excel(f1)
	# accessions and parents
	r2 <- carobiner::read.excel(f2)

	d1 <- data.frame(
		record_id = 1:nrow(r1),
		variety = r1$ACCENUMB,
		yield = r1$TTWP * 1000,
		yield_marketable = r1$MTWP * 1000,
		# assumed to be in 1000 per ha
		tuber_density = r1$TNTP * 1000,
		tuber_density_marketable = r1$NMTP * 1000
	)
	i <- is.na(d1$variety)
	d1$variety[i] <- paste("unlabeled candidate", 1:sum(i))
	d1$variety <- carobiner::replace_values(d1$variety, c("TIGONI", "SHANGI", "ASANTE"), c("Tigoni", "Shangi", "Asante"))

	d2 <- data.frame(
		variety = r2$Accession_Number,
		variety_code = r2$Accession_Number,
		variety_alt = r2$Accession_Name,
		variety_population = r2$Population,
		female_parent = r2$Female_AcceNumb,
		male_parent = r2$Male_AcceNumb
	)
	# "A" is not a variety name
	d2$variety_alt[d2$variety_alt == "A"] <- NA
	# the checks have names in the data sheet and accession numbers in the material list
	d2$variety <- carobiner::replace_values(d2$variety, c("CIP381381.13", "CIP381381.20"), c("Tigoni", "Asante"))
	d2$variety_code[d2$variety == "Shangi"] <- NA

	# from the Word file. LB: late blight, BW: bacterial wilt
	d3 <- data.frame(
		variety = c("CIP398190.200", "CIP393079.4", "CIP392797.22", "CIP393371.157", "Tigoni", "Shangi", "Asante"),
		variety_traits = c(
			"table; heat tolerant; LB resistant; PVX susceptible; PVY extremely resistant; PLRV susceptible; BW susceptible",
			"LB resistant; PVX resistant; PVY susceptible; PLRV resistant; BW susceptible",
			"LB moderately resistant; PVX resistant; PVY extremely resistant; PLRV resistant; BW moderately susceptible",
			"LB resistant; PVX resistant; PVY extremely resistant; PLRV susceptible; BW susceptible",
			"check", "check", "check"
		)
	)

	d <- merge(d1, d2, by="variety", all.x=TRUE)
	d <- merge(d, d3, by="variety", all.x=TRUE)

	d$treatment <- d$variety
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$country <- "Kenya"
	d$planting_date <- "2015"
	d$trial_id <- "Kenya_NPT_2015"
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	dlong <- data.frame(
		record_id = rep(1:nrow(r1), 2),
		disease = rep(c("potato late blight", "bacterial wilt"), each=nrow(r1)),
		disease_severity = as.character(c(r1$BLT, r1$BWLT)),
		severity_scale = "not stated"
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
