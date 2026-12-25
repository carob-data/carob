# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# environment: agro-ecological zone of the trial; "lowland tropic" or "highland tropic"

## NEW VALUES
# variety_traits: "high" and "low" are the two classes of the control varieties
#   (high or low solid content) used in the control block of the trial

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial  to Assessing solid content of tuber

The primary objective of evaluating post-harvest traits is to obtain information about the potential or aptitude of intermediate and advanced clones for diverse end-uses, ranging from fresh consumption to processed products. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses. Therefore, CIP has adopted standard procedures for determining: specific gravity and dry matter content.
These procedures serve for the evaluation of advanced clonal selections and may be adapted for the determination of parental value for post-harvest parameters. The experimental design is an RCBD with at least two replications. Each plot consists of 2 rows with 10 plants/row. Cultural management of the experimental area should be like that practiced locally for commercial potato production and/or as required for each experimental site. Assessing the solid content of tuber were conducted for 319 clones in 6 sets. The dry matter content and specific gravity were evaluated in 2 different environments: Lowland tropic (winter or spring) and highland tropic (dry or rain).
"

issues <- "
"

notes <- "
	Header rows 2-3 give the zone (environment) and the season of each trait column; one row per clone and season.
	The workbook names the zones but not the sites. The description of the dataset names one lowland site (La Molina, Lima) and one highland site (Huancayo), and these are assigned to the lowland and highland columns; their coordinates are of the CIP stations.
	yield_moisture is 100 - the tuber dry matter content (%) of the dictionary; no yield is reported.
	The control block at the bottom has its own three header rows and all its trait columns are one to the right.
	Control rows of sets 1 and 2 have no CIP number or cultivar name; their control class is used as variety.
	Two control rows of set 6 (Amarilis, Yungay) have no control class, so their variety_traits is NA.
	Dry matter is \"Pend\" (pending) for 13 clone x season combinations of sets 3, 5 and 6; those rows have no other measurement and are dropped.
	Specific gravity was measured for sets 1 and 2 only; sets 3-6 were evaluated in the highland seasons only.
	MISSING
	yield, yield_part, planting and harvest dates, fertilizer and irrigation are not reported.
	NOT PROCESSED
	The AVG columns (6, 9, 10, 13, 16, 17 of the main block) and \"Dry Matter %\" (column 18), the rounded average dry matter.
	The empty \"Classification\" column of the control block.
	Data_Dictionary.xls: codebook.
"

	uri <- "doi:10.21223/P3/H3BHDR"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD with at least two replications",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;specific_gravity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Solid.xls"]
	## three header rows (trait group, zone, season), so the sheet is read without names
	r <- carobiner::read.excel(f, sheet="Solid", col_names=FALSE, col_types="text", na=c("", "-", "Pend"))

	## the four zone x season combinations of the header rows, in the order of the trait columns;
	## dm and sg give the column number of each combination
	stack_block <- function(x, id, dm, sg) {
		zone <- c("lowland tropic", "lowland tropic", "highland tropic", "highland tropic")
		site <- c("La Molina", "La Molina", "Huancayo", "Huancayo")
		season <- c("winter", "spring", "dry", "wet")
		parts <- lapply(1:4, function(k) {
			data.frame(id,
				trial_id = paste0("set", id$set, "_", sub(" tropic", "", zone[k]), "_", season[k]),
				environment = zone[k],
				location = site[k],
				season = season[k],
				yield_moisture = 100 - as.numeric(x[[dm[k]]]),
				specific_gravity = as.numeric(x[[sg[k]]])
			)
		})
		do.call(rbind, parts)
	}

	## the main block (one row per clone) ends before the header of the control block
	ictrl <- which(r[[2]] == "Control")
	imain <- which(grepl("^CIP", r[[2]]) & (seq_len(nrow(r)) < ictrl))
	m <- r[imain, ]
	d1 <- stack_block(m,
		data.frame(set=m[[1]], variety=m[[2]], variety_code=m[[2]],
			variety_population=m[[3]], variety_traits=NA_character_),
		dm = c(4, 5, 7, 8), sg = c(11, 12, 14, 15))

	## control block: set, control class, CIP number, cultivar name; sets 1 and 2 have neither
	## a CIP number nor a cultivar name, so the control class is their only identity
	ct <- r[(ictrl + 3L):nrow(r), ]
	d2 <- stack_block(ct,
		data.frame(set=ct[[1]], variety=ifelse(is.na(ct[[4]]), ct[[2]], ct[[4]]),
			variety_code=ct[[3]], variety_population=NA_character_,
			variety_traits=tolower(ct[[2]])),
		dm = c(5, 6, 8, 9), sg = c(12, 13, 15, 16))

	d <- rbind(d1, d2)
	d$set <- NULL
	## seasons that were not evaluated for a clone leave rows without any measurement
	d <- d[!(is.na(d$yield_moisture) & is.na(d$specific_gravity)), ]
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
