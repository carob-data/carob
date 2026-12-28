# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The harvest of each farmer is given in kg or bunches without a plot size or number of plants, so there is no yield.

## NEW VARIABLES
# seedling_type: tray seedling (HS) or ground seedling (FP).
# harvest_weight: weekly harvest in kg where the column says Kg.
# harvest_bunches: weekly harvest in bunches where the column says Bunches.
# harvest_week: 1 or 3, the week within the month.


carob_script <- function(path) {

"
RCI veg seedling trial data.Murange, Kenya season 1 2022

WP1 of RCI to improve UPU crop productivity; assessment of tray vegetable seedling benefits
"

issues <- "
	No plot area or bunch weight reported, so weekly harvests cannot be converted to kg/ha.
"

notes <- "
	On-farm vegetable seedling trial (HS tray vs FP ground seedling) in Murang'a, Kenya, season 1 2022 (Githiga nightshade/managu, Jijenge kale, Njothi amaranth).
	Weekly harvests (weeks 1 and 3 of Dec 2022 and Jan-Mar 2023) stored in long; dictionary \"1kg, ksh.35\" not applied as bunch weight or price.
	Murang'a County centroid (-0.7210, 37.1526; geo_from_source = FALSE, geo_uncertainty = 15000 m) assigned (village GPS absent).
	Missing: plot_area, N/P/K fertilizer, irrigated, and exact planting/harvest dates are not reported.
	Not processed: Farmers_name (empty in every row); dictionary.csv.
"

	uri <- "doi:10.25502/0f69-g553/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "RCI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "seedling_type",
		response_vars = "harvest_weight;harvest_bunches",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55
	)

	files <- data.frame(
		file = c("githiga-group-nightsahde.csv", "jijenge-group-kales.csv", "njothi-group-amaranth.csv"),
		location = c("Githiga", "Jijenge", "Njothi"),
		crop = c("managu", "kale", "amaranth")
	)
	month_date <- c(Dec="2022-12", Jan="2023-01", Feb="2023-02", Mar="2023-03")

	pieces <- list()
	longs <- list()
	k <- 0
	for (i in seq_len(nrow(files))) {
		f <- ff[basename(ff) == files$file[i]]
		r <- read.csv(f, check.names=FALSE)
		r <- r[, names(r) != ""]
		for (j in seq_len(nrow(r))) {
			k <- k + 1
			for (seed in c("HS", "FP")) {
				rid <- paste(files$location[i], r$ID[j], seed, sep="_")
				pieces[[length(pieces) + 1]] <- data.frame(
					record_id = rid,
					location = files$location[i],
					crop = files$crop[i],
					rep = as.integer(r$ID[j]),
					seedling_type = c(HS="tray seedling", FP="ground seedling")[seed],
					treatment = c(HS="tray seedling", FP="ground seedling")[seed]
				)
				cn <- grep(paste0("^", seed, "_Week"), names(r), value=TRUE)
				for (nm in cn) {
					parts <- strsplit(nm, "_")[[1]]
					week <- as.integer(sub("Week", "", parts[2]))
					mon <- parts[length(parts)]
					val <- r[[nm]][j]
					longs[[length(longs) + 1]] <- data.frame(
						record_id = rid,
						date = unname(month_date[mon]),
						harvest_week = week,
						harvest_weight = if (grepl("_Kg_", nm)) val else NA_real_,
						harvest_bunches = if (grepl("_Bunches_", nm)) val else NA_real_
					)
				}
			}
		}
	}

	d <- do.call(rbind, pieces)
	long <- do.call(rbind, longs)
	d <- d[!duplicated(d$record_id), ]
	ids <- unique(d$record_id)
	d$record_id <- match(d$record_id, ids)
	long$record_id <- match(long$record_id, ids)
	d$country <- "Kenya"
	d$adm1 <- "Murang'a"
	d$latitude <- -0.7210
	d$longitude <- 37.1526
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$trial_id <- paste(d$location, "2022", sep="_")
	d$planting_date <- "2022"
	d$yield_part <- "leaves"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
