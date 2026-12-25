# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# environment: agro-ecological zone of the trial; "lowland tropic" or "highland tropic"
# reducing_sugar: reducing sugar content of the tubers (mg/dL)
# oil_absorption: oil absorption rate of the chips (%); 100 - 100 * final weight / initial weight

## NEW VALUES
# variety_traits: "good" and "other" are the two classes of the control varieties
#   (good or other chipping quality) used in the control block of the trial

carob_script <- function(path) {

"
Dataset for: Standard evaluation trial for chipping quality documentation of CIP advanced breeding clones

The primary objective of evaluating post-harvest traits is obtain information about the potential or aptitude of advanced clones for diverse end-uses, ranging from fresh consumption to processed products. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses. Procedures for determining chipping quality, reducing sugar content, and percentage of oil content have been standardized to document processing quality of advanced clones.
"

issues <- "
	Reducing sugar is in mg/dL, so it is not the terminag score tuber_reducing_sugars (1-5); kept as reducing_sugar.
	Oil absorption rate (%) is not the terminag oil_content (g/kg, dry matter); kept as oil_absorption.
"

notes <- "
	chipping_color is the SES 5-point scale of the dictionary: 1 = light, 2 = moderately light, 3 = moderately dark, 4 = dark, 5 = very dark.
	Header rows 2-3 give the zone (environment) and the season of each trait column; one row per clone and season.
	The workbook names the zones but not the sites. The description of the dataset names one lowland site (La Molina, Lima) and one highland site (Huancayo), and these are assigned to the lowland and highland columns; their coordinates are of the CIP stations.
	The control block at the bottom has its own three header rows; its chipping color columns are one to the right (it has no Pigment column).
	Control rows of sets 1 and 2 have no CIP number or cultivar name; their control class is used as variety.
	Set 6 was evaluated in the highland rain season only, sets 3-5 in the highland dry and rain seasons.
	Pigment (purple, violet, red) is the pigmentation of the tuber flesh, recorded for 11 clones; mapped to flesh_color.
	MISSING
	yield, yield_part, planting and harvest dates, fertilizer and irrigation are not reported.
	NOT PROCESSED
	The AVG columns of both blocks (6, 9, 11, 14, 15, 18, 21 and 22 in the main block), averages of the columns processed here.
	In the main block the oil AVG columns 21 and 22 repeat columns 18 and 19 for sets 1 and 2 instead of averaging them.
	Standard Evaluation Trial for chipping quality Dictionary.xls: codebook.
"

	uri <- "doi:10.21223/P3/CURJUF"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "chipping_color;reducing_sugar;oil_absorption",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for chipping quality Data.xls"]
	## three header rows (trait group, zone, season), so the sheet is read without names
	r <- carobiner::read.excel(f, sheet="Chips", col_names=FALSE, col_types="text", na=c("", "-", "Pend"))

	## the four zone x season combinations of the header rows, in the order of the trait columns;
	## chip, sugar and oil give the column number of each combination (NA = not evaluated)
	stack_block <- function(x, id, chip, sugar, oil) {
		zone <- c("lowland tropic", "lowland tropic", "highland tropic", "highland tropic")
		site <- c("La Molina", "La Molina", "Huancayo", "Huancayo")
		season <- c("winter", "spring", "dry", "wet")
		col <- function(j) if (is.na(j)) NA_real_ else as.numeric(x[[j]])
		parts <- lapply(1:4, function(k) {
			data.frame(id,
				trial_id = paste0("set", id$set, "_", sub(" tropic", "", zone[k]), "_", season[k]),
				environment = zone[k],
				location = site[k],
				season = season[k],
				chipping_color = col(chip[k]),
				reducing_sugar = col(sugar[k]),
				oil_absorption = col(oil[k])
			)
		})
		do.call(rbind, parts)
	}

	## the main block (one row per clone) ends before the header of the control block
	ictrl <- which(grepl("Control", r[[2]]))
	imain <- which(grepl("^CIP", r[[2]]) & (seq_len(nrow(r)) < ictrl))
	m <- r[imain, ]
	d1 <- stack_block(m,
		data.frame(set=m[[1]], variety=m[[2]], variety_code=m[[2]],
			variety_population=m[[3]], variety_traits=NA_character_,
			flesh_color=tolower(m[[10]])),
		chip = c(4, 5, 7, 8), sugar = c(NA, NA, 12, 13), oil = c(16, 17, 19, 20))

	## control block: set, control class, CIP number, cultivar name; sets 1 and 2 have neither
	## a CIP number nor a cultivar name, so the control class is their only identity
	ct <- r[(ictrl + 3L):nrow(r), ]
	idc <- data.frame(set=ct[[1]], variety=ifelse(is.na(ct[[4]]), ct[[2]], ct[[4]]),
			variety_code=ct[[3]], variety_population=NA_character_,
			variety_traits=tolower(ct[[2]]), flesh_color=NA_character_)
	## the chipping color of the set 6 control rows is in the columns of the main block
	## (a single highland rain value in column 8, with the averages in columns 9 and 11,
	## as in the main block, and not the dry/rain pair in columns 8 and 9 of the control header)
	i6 <- ct[[1]] == "6"
	d2 <- stack_block(ct[!i6, ], idc[!i6, ],
		chip = c(5, 6, 8, 9), sugar = c(NA, NA, 12, 13), oil = c(16, 17, 19, 20))
	d3 <- stack_block(ct[i6, ], idc[i6, ],
		chip = c(NA, NA, NA, 8), sugar = c(NA, NA, 12, 13), oil = c(16, 17, 19, 20))

	d <- rbind(d1, d2, d3)
	d$set <- NULL
	## seasons that were not evaluated for a clone leave rows without any measurement
	d <- d[!(is.na(d$chipping_color) & is.na(d$reducing_sugar) & is.na(d$oil_absorption)), ]
	rownames(d) <- NULL
	d$crop <- "potato"
	d$country <- "Peru"
	d$treatment <- d$variety
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	## the lowland and highland sites of the description of the dataset; the CIP campus in
	## La Molina (Lima) and the CIP Santa Ana station near Huancayo (Junín)
	geo <- data.frame(
		location = c("La Molina", "Huancayo"),
		adm1 = c("Lima", "Junín"),
		adm2 = c("Lima", "Huancayo"),
		latitude = c(-12.0782, -12.0111),
		longitude = c(-76.9400, -75.2235),
		geo_uncertainty = c(2000, 10000),
		geo_source = c("https://www.cgiar.org/locations/peru-cip-lima-campus",
				"https://www.cgiar.org/locations/peru-cip-station-santa-ana")
	)
	stopifnot(all(d$location %in% geo$location))
	nd <- nrow(d)
	d <- merge(d, geo, by="location", all.x=TRUE)
	stopifnot(nrow(d) == nd)
	rownames(d) <- NULL
	d$geo_from_source <- FALSE

	stopifnot(!anyDuplicated(d[, c("trial_id", "variety")]))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
