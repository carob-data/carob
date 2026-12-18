# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Screening of rice Genebank germplasm for yield and selection of new drought tolerance donors.

N/A
"

	issues <- "
	Associated paper (Torres et al. 2013, doi:10.1016/j.fcr.2013.03.016) is paywalled; verify site, 08DS/09DS hydrology, 08DS \"r\" (assumed drought), and 06DS_U treatment.
	06DS_U has negative TDMY and HI for 4 entries (kept as recorded); 06DS_Lc entry 134 lacks variety name.
"

	notes <- "
	Entry means from five dry-season IRRI Genebank rice drought-screening trials (2006-2009 DS, GBank_Data.xlsx).
	Units from Parameter_definition: GY14 and TDMY kg/ha (14% MC), HI %, Ht cm, DTF days; 0 yields (failed to flower by 150 DAS) and \"Unnamed\" entries kept.
	Georeferenced to IRRI experimental station, Los Banos, Laguna (14.1675, 121.2536; geo_from_source = FALSE).
	MISSING
	Exact planting/harvest dates, fertilizer rates, experimental design, and IRGC accession numbers not reported.
	NOT PROCESSED
	Standard error (SE) columns per entry and 09DS yield frequency summary table.
"

	uri <- "doi:10.7910/DVN/29135"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1016/j.fcr.2013.03.016",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_total;harvest_index;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "GBank_Data.xlsx"]

	get_block <- function(sheet, skip, cols, trial, trt) {
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, na=c("", "no data"))
		r <- r[-(1:skip), ]
		r <- r[!is.na(r[[cols["entry"]]]), ]
		v <- function(x) if (is.na(cols[x])) NA else as.numeric(r[[cols[x]]])
		data.frame(
			trial_id = trial,
			treatment = if (is.na(cols["trt"])) trt else r[[cols["trt"]]],
			variety_code = as.character(r[[cols["entry"]]]),
			variety = trimws(r[[cols["name"]]]),
			flowering_days = v("DTF"),
			plant_height = v("Ht"),
			yield = v("GY"),
			dmy_total = v("TDMY"),
			harvest_index = v("HI")
		)
	}

	d1 <- get_block("06DS_Lc", 2, c(entry=1, name=2, DTF=3, Ht=4, GY=5, TDMY=6, HI=7, trt=NA), "2006DS_lowland", "control")
	d2 <- get_block("06DS_U", 7, c(entry=1, name=2, DTF=4, Ht=5, GY=6, TDMY=7, HI=8, trt=NA), "2006DS_upland", NA)
	d3 <- get_block("07_DSU", 3, c(entry=1, name=2, trt=3, DTF=4, Ht=NA, GY=5, TDMY=6, HI=7), "2007DS_upland")
	d4 <- get_block("07_DSU", 3, c(entry=14, name=15, trt=16, DTF=17, Ht=NA, GY=18, TDMY=19, HI=20), "2007DS_upland")
	d5 <- get_block("08DS", 2, c(trt=1, entry=2, name=3, DTF=4, Ht=5, GY=6, TDMY=7, HI=8), "2008DS")
	d6 <- get_block("09DS", 3, c(entry=1, name=2, Ht=3, DTF=4, TDMY=5, GY=6, HI=NA, trt=NA), "2009DS", "control")
	d7 <- get_block("09DS", 3, c(entry=1, name=2, Ht=13, DTF=14, TDMY=15, GY=16, HI=NA, trt=NA), "2009DS", "stress")
	d <- rbind(d1, d2, d3, d4, d5, d6, d7)

	# 08DS uses "c" and "r"; "r" assumed to be (reproductive-stage) drought stress
	d$treatment[d$treatment == "c"] <- "control"
	d$treatment[d$treatment == "r"] <- "stress"
	d$stress <- ifelse(d$treatment == "stress", "drought", ifelse(d$treatment == "control", "none", NA))
	d$trial_id <- paste0(d$trial_id, "_", d$treatment)

	d$season <- "dry"
	d$planting_date <- substr(d$trial_id, 1, 4)
	d$flooded <- ifelse(grepl("upland", d$trial_id), FALSE, ifelse(grepl("lowland", d$trial_id), TRUE, NA))
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
