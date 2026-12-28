# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sett_portion: part of the seed tuber that the sett was cut from ("head", "middle" or "bottom")
# plant_number: number of the plant in the plot

carob_script <- function(path) {

"
2015 Elite clones Head, Middle, Bottom

Enhanced breeding for increased productivity and improved quality in West Africa
"

issues <- "
	Sett portions cannot be compared directly; most are in different fields, and the heads of D. rotundata were planted 81 days later.
	There is one plot for each clone and sett portion (no replicates).
	The file names of three D. alata trials have 'ikenne', but the location in the files is Ibadan.
	The severity scale is not described; it is assumed to be 1 (no symptoms) to 5.
	Clone TDa1100507 has two plots (17 and 18) in one trial; one of the two may be another clone.
"

notes <- "
	Missing: yield, plant density, plot size, fertilizer and irrigated are not reported. There are only disease scores.
	There is one record per plot (252). The scores of the 4986 plants, for three months, are in the long table.
	Sett portions are in separate files, and there are two sets of 20 D. alata clones; each file is a separate trial.
	germination_rate is the percentage of the setts that had grown (not 'NG', no growth) in at least one of the months.
	There is no severity for plants that did not grow (NG), were just growing (JG) or were dead.
	Two plants of TDa0300093 in plot 19 are in the middle of a plot with TDa0300092, and were changed to that clone.
	The planting date is month/day/year (8/21/2015).
	Coordinates are those of the IITA campus in Ibadan, from doi:10.25502/g4vs-5z61/d.
	Not processed: Mean_virus_sev and Mean_Anthrc_sev (the means of the three months).
"

	uri <- "doi:10.25502/rq3j-c772/d"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "AfricaYam",
		design = "unreplicated plots",
		data_type = "experiment",
		treatment_vars = "variety;sett_portion",
		response_vars = "disease_severity;germination_rate",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 90
	)

	trials <- data.frame(
		file = c("d.-alata-head.csv", "d.-alata-middle-.csv", "d.-alata-bottom.csv",
			"d.-alata-head-ikenne-.csv", "d.-alata-middle-ikenne.csv", "d-alata-bottom-ikenne.csv",
			"d.-rotundata-head-.csv", "d.-rotundata-middle.csv", "d.-rotundata-bottom-.csv"),
		trial_id = c("alata_1_head", "alata_1_middle", "alata_1_bottom", "alata_2_head", "alata_2_middle", "alata_2_bottom",
			"rotundata_head", "rotundata_middle", "rotundata_bottom")
	)

	r <- list()
	for (i in 1:nrow(trials)) {
		f <- ff[basename(ff) == trials$file[i]]
		x <- read.csv(f, na.strings=c("", " ", "NA"), strip.white=TRUE)
		# the name is not the same in all files
		names(x)[names(x) == "Anthrc_Sev_Sept"] <- "Anthrc_Sev_Sep"
		x$trial_id <- trials$trial_id[i]
		r[[i]] <- x
	}
	r <- do.call(carobiner::bindr, r)
	r <- r[!is.na(r$AccessionNo), ]

	variety <- gsub(" ", "", r$AccessionNo)
	variety[r$trial_id == "alata_2_middle" & r$PEG_NO == 19] <- "TDa0300092"
	plot_id <- paste0(r$trial_id, "_", r$PEG_NO)

	d <- data.frame(
		trial_id = r$trial_id,
		plot_id = plot_id,
		country = "Nigeria",
		adm1 = "Oyo",
		location = "Ibadan",
		site = gsub("Ibadan_", "IITA, field ", r$Loc),
		latitude = 7.4918,
		longitude = 3.9087,
		geo_from_source = FALSE,
		geo_source = "doi:10.25502/g4vs-5z61/d",
		geo_uncertainty = 2000,
		crop = ifelse(grepl("alata", r$Specie), "purple yam", "yam"),
		variety = variety,
		sett_portion = tolower(r$Portion),
		planting_date = as.character(as.Date(r$planting_date, "%m/%d/%Y")),
		yield_part = "tubers",
		on_farm = FALSE,
		is_survey = FALSE
	)
	# one record per plot
	d <- unique(d)
	d$record_id <- 1:nrow(d)

	v <- c("Virus_Sev_Sep", "Virus_Sev_Oct", "Virus_Sev_Nov", "Anthrc_Sev_Sep", "Anthrc_Sev_Oct", "Anthrc_Sev_Nov")
	grown <- rowSums(r[, v[1:3]] != "NG") > 0
	d$germination_rate <- round(100 * as.numeric(tapply(grown, plot_id, mean)[d$plot_id]), 1)

	dlong <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		plant_number = as.integer(gsub("plt", "", tolower(r$Plant_NO))),
		date = rep(c("2015-09", "2015-10", "2015-11"), each=nrow(r)),
		disease = rep(c("virus", "anthracnose"), each=3 * nrow(r)),
		disease_severity = unlist(r[, v]),
		severity_scale = "1-5"
	)
	# not NG (no growth), JG (just growing), or dead
	dlong <- dlong[dlong$disease_severity %in% as.character(1:5), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
