# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# disease_susceptibility: predicted susceptibility scale of a genotype, computed from AUDPC relative
#	to a standard cultivar (1 = most resistant standard cultivar, 9 = most susceptible); printed as
#	"sAUDPC" in the workbook, but it is not terminag's sAUDPC (AUDPC per day, 0-1)

carob_script <- function(path) {

"
Dataset for: Standard evaluation trial for late blight  resistance documentation of CIP advanced breeding clones

One of the most notorious and economically devastating  disease of potatoes is late blight caused by Phytophthora infestans (Pi). Pi  is a hemibiotroph that can affect most parts of the potato plant, leaves  stems flowers fruits stolons and tubers.  Late blight is a polycyclic disease, having several cycles of infection and inoculum production during one growing season. Infection may increase proportionally to both the initial amount of inoculum and the amount of new inoculum produced during the growing season. The disease appears as water-soaked irregular pale green lesions mostly near tips and margins of leaves that rapidly grow into large brown to purplish black necrotic spots. When stems are attacked light and dark brown lesions appear  that elongate and stems become brittle at lesion areas and break.  Infected tuber show irregular reddish-brown to purplish slightly depressed areas that extend deep into internal tissue of the tubers.  Standard evaluation trial (SET)  for assessment late blight resistance in  advanced clones are conducted  in experimental trials under field conditions in endemic locations of the subtropical highlands. The percentage of leaf area affected by late blight infection is recorded by plot throughout the season to subsequently compute the area under the disease progress curve (AUDPC). Since AUDPC is subject to variation from factors that are experiment specific it is not appropriate for use as a measure to determine the level of resistance of a genotype across trials. However, AUDPC values are used to compute the predicted susceptibility scale value of any candidate genotype within a scale where increasing numbers represent increasing susceptibility. The predicted susceptibility scale value of any candidate genotype is calculated as the scale value of the standard cultivar (1 =for the most resistance standard cultivar -9 = for the most susceptible one) multiplied by the observed disease measure (AUDPC)  of the candidate genotype divided by the disease measure (AUDPC) of the standard genotype.  This predicted susceptibility scale (sAUDPC) is a  disease measure used by SET for  classifying potato genotypes for susceptibility to P. infestans with the advantage that its calculation  is not affected by the  inoculum, location, season,  and host susceptibility variation. Thus  sAUDPC allows to compare the level of resistance of a genotype under different environments and determine its overall performance
"

issues <- "
	Four negative percentages of leaf area affected (-0.25 to -0.11) are impossible; kept as reported.
	disease_susceptibility reaches 13.9, above the 1-9 scale described in the abstract.
	The evaluation year is not recorded for the Set 1 and Set 2 trials.
"

notes <- "
	One record per clone and site trial; site trials are named in the column headers (OXA-1 to MONO-1).
	AUDPC is reported in %-days and divided by 100 for terminag's fraction-days AUDPC.
	trial_id uses the evaluation year, or the Set number where the year is not recorded (Sets 1 and 2).
	Resistance classes of the unnamed Set 1 and Set 2 checks are also used as variety, to keep the rows.
	CIP393371.157 is labelled with the breeding population B3C1 in Sets 3-5 and \"Landeo\" elsewhere.
	Six control rows of Sets 1 and 2 state a resistance class but hold no measurement; they are dropped.
	MISSING
	Yield, yield_part, planting and harvest dates (evaluation year only), fertilizer and irrigation.
	NOT PROCESSED
	ENV 1 / ENV 2 AVG columns (82-87): averages of the site trials already in d.
	The Reaction columns, one resistance class (HR to HS, or \"Rpi gene?\" for a suspected major R gene) per clone and site trial; the AUDPC and the severity readings it summarizes are in d and in long.
	Standard Evaluation Trial for Late Blight Resistance_Dictionary.xls: a codebook, not data.
"

	uri <- "doi:10.21223/P3/ZYYGPX"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "AUDPC;disease_susceptibility",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for Late Blight Resistance_Data.xls"]
	r <- as.data.frame(carobiner::read.excel(f, sheet="Late Blight", col_names=FALSE, col_types="text"))

	## three header rows. Row 1 names the site trial, row 3 the reading number ("1st" to "10th") or the
	## summary variable (YEAR, AUDPC, sAUDPC), and rows 3-4 together the site trial of the "Reaction"
	## columns 76-81 ("OXA" + "-1"). Data start at row 5.
	h1 <- trimws(as.character(unlist(r[1, ], use.names=FALSE)))
	h3 <- trimws(as.character(unlist(r[3, ], use.names=FALSE)))
	h4 <- trimws(as.character(unlist(r[4, ], use.names=FALSE)))
	## row 1 only labels the first column of each merged block
	for (i in 2:length(h1)) if (is.na(h1[i])) h1[i] <- h1[i-1]

	## the six site trials, as labelled in header row 1 (readings) and in the summary columns
	blocks <- data.frame(
		label = c("OXAPAMPA First Trial", "OXAPAMPA Second Trial", "OXAPAMPA Third Trial",
				"COMAS First Trial", "COMAS Second Trial", "MONOBAMBA First Trial"),
		code = c("OXA-1", "OXA-2", "OXA-3", "COM-1", "COM-2", "MONO-1"),
		location = c("Oxapampa", "Oxapampa", "Oxapampa", "Comas", "Comas", "Monobamba")
	)
	b <- r[5:nrow(r), ]
	set <- trimws(as.character(b[[1]]))
	clone <- trimws(as.character(b[[2]]))
	## column 3 is the Primary Trait in the main block and the Cultivar Name in the control block
	cname <- trimws(as.character(b[[3]]))
	## the control block starts below its own header row ("CIP Number" in the Clone column, sheet row
	## 395); its data columns are not shifted (row 396 repeats the main reading labels)
	ctrl <- seq_along(clone) > which(clone == "CIP Number")
	## drop the two empty rows above and the one below that header row, and the header row itself
	keep <- !is.na(set) & !is.na(clone) & clone != "CIP Number"
	b <- b[keep, ]
	set <- set[keep]
	clone <- clone[keep]
	cname <- cname[keep]
	ctrl <- ctrl[keep]
	## the Set 1 and Set 2 checks have no CIP number ("-") and are identified by their class only
	cls <- c("Highly resistant", "Moderately resistant", "Moderately susceptible", "Resistant", "Susceptible")
	isclass <- ctrl & cname %in% cls
	## B3C1 is a breeding population, not a cultivar name
	ispop <- ctrl & cname == "B3C1"

	i_row <- seq_along(clone)
	geno <- data.frame(
		variety = ifelse(isclass, tolower(cname), clone),
		variety_code = ifelse(isclass, NA_character_, clone),
		variety_alt = ifelse(ctrl & !isclass & !ispop, cname, NA_character_),
		variety_traits = ifelse(ctrl, ifelse(isclass, tolower(cname), "check"), NA_character_),
		variety_population = ifelse(ctrl, ifelse(ispop, cname, NA_character_), cname)
	)

	## one record per clone and site trial
	dd <- lapply(seq_len(nrow(blocks)), function(i) {
		code <- blocks$code[i]
		## the YEAR, AUDPC and sAUDPC columns of this site trial
		jy <- which(h1 == code & h3 == "YEAR")
		ja <- which(h1 == code & h3 == "AUDPC")
		js <- which(h1 == code & h3 == "sAUDPC")
		## percentage of leaf area affected, 8 to 10 readings per site trial
		j <- which(h1 == blocks$label[i] & grepl("^[0-9]+(st|nd|rd|th|rh)$", h3))
		sev <- sapply(j, function(k) as.numeric(b[[k]]))
		year <- trimws(as.character(b[[jy]]))
		x <- data.frame(
			key = paste0(code, "_", i_row),
			## the year of evaluation is not recorded for the Set 1 and Set 2 trials
			trial_id = ifelse(is.na(year), paste0(code, "_Set", set), paste0(code, "_", year)),
			location = blocks$location[i],
			planting_date = year,
			geno,
			AUDPC = as.numeric(b[[ja]]) / 100,
			disease_susceptibility = as.numeric(b[[js]])
		)
		y <- data.frame(
			key = rep(x$key, ncol(sev)),
			order = rep(as.integer(sub("[a-z]+$", "", h3[j])), each=nrow(sev)),
			disease_severity = as.character(as.vector(sev))
		)
		x$nobs <- rowSums(!is.na(sev))
		list(d=x, long=y)
	})
	d <- do.call(rbind, lapply(dd, "[[", "d"))
	dlong <- do.call(rbind, lapply(dd, "[[", "long"))

	## keep the clone x site trial combinations that were evaluated
	d <- d[!is.na(d$AUDPC) | !is.na(d$disease_susceptibility) | d$nobs > 0, ]
	d$nobs <- NULL
	d$record_id <- seq_len(nrow(d))

	## Oxapampa (Pasco), Comas (Concepcion) and Monobamba (Jauja) are the trial sites named in the
	## column headers; the dataset reports no coordinates
	geo <- data.frame(
		location = c("Oxapampa", "Comas", "Monobamba"),
		adm1 = c("Pasco", "Junín", "Junín"),
		adm2 = c("Oxapampa", "Concepción", "Jauja"),
		adm3 = c("Chontabamba", "Comas", "Monobamba"),
		latitude = c(-10.5775, -11.7100, -11.3570),
		longitude = c(-75.4022, -75.1300, -75.3180),
		geo_uncertainty = 5000,
		geo_source = "LLM memory"
	)
	d <- merge(d, geo, by="location")
	d$country <- "Peru"
	d$crop <- "potato"
	d$treatment <- d$variety
	d$disease <- "potato late blight"
	d$pathogen <- "Phytophthora infestans"
	d$stress <- "disease"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	dlong <- merge(dlong, d[, c("key", "record_id")], by="key")
	dlong <- dlong[!is.na(dlong$disease_severity), ]
	dlong$severity_scale <- "0-100"
	dlong$key <- NULL
	d$key <- NULL
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
