# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# survey_group: group of the kebele in the project that started after this baseline: "full", "partial" or "control"
# variety_count: number of varieties on the plot

carob_script <- function(path) {

"
Dataset for: Baseline Survey: The Sustained Diet Quality Improvement by Fortification with Climate-smart, Nutrition-smart Orange-fleshed Sweetpotato in Southern Nations, Nationalities and Peoples’ Region (SNNPR), Ethiopia

The QDBH project is being implemented by the International Potato Center (CIP) and partners in the Southern Nations, Nationalities and Peoples’ Region (SNNPR) in Southern Ethiopia. The project tests new OFSP varieties and nutrition training approaches using three treatments: full (Healthy Baby Toolkit, training, and OFSP planting stock), partial (training and OFSP planting stock), and control. Treatments are organized by kebeles.
"

issues <- "
	Yield is not available: harvests are in loads, buckets, sacks and 'wosila' of unknown weight, per harvest event.
	If a source for these weights is found, also the months with harvest are needed to compute the total harvest.
	Kebeles could not be georeferenced; coordinates are those of the woreda town.
"

notes <- "
	One record per sweetpotato plot (maximum of 3 per household). The 901 households without a sweetpotato plot are not included.
	This is a baseline: no treatments had been applied. survey_group is the planned treatment of the kebele.
	The dates of the interviews are in the Ethiopian calendar (year 2010) and were converted to the Gregorian calendar.
	Interview dates before 25 November 2017 (date of the questionnaire) or after January 2018 are typing errors and NA.
	The months of planting and harvest are from a cropping calendar (September to August) without years.
	The year is from the season in which the household last grew sweetpotato; it is the year in which most of the season falls.
	harvest_date is the first month with the main harvest after planting; for long rains 2017 it is partly expected.
	Area units: Timad G is 1250 m2 and Timad S is 2500 m2 (questionnaire).
	variety_type is OFSP or not; flesh_color can have several values per plot.
	seed_source is for all plots of the household. 'Other' intercrops are 'unknown'.
	NOT PROCESSED
	Amounts harvested and sold per plot (no weights) and sales of roots and vines in Birr per household (Module 4A, 4B).
	Changes in sweetpotato farming, new varieties, and vine conservation (Module 3).
	Coffee, khat, enset and maize, and livestock: only yes or no per household (Module 2).
	Training, food security, diets, nutrition, assets and WASH (Module 5 to 12).
"

	uri <- "doi:10.21223/P3/HBCVUN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "QDBH",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "Module 1 - Household Information.dta"]
	f2 <- ff[basename(ff) == "Module 2 - Household Composition and Assets.dta"]
	f3 <- ff[basename(ff) == "Module 3 - Changes in SP Farmer Past 3 Years.dta"]
	f4 <- ff[basename(ff) == "Module 4A - SP Farming and Harvesting.dta"]

	r1 <- carobiner::read.dta(f1, unlabel = FALSE)
	r2 <- carobiner::read.dta(f2, unlabel = FALSE)
	r3 <- carobiner::read.dta(f3, unlabel = FALSE)
	r4 <- carobiner::read.dta(f4, unlabel = FALSE)

### plots
	# the activity in each month, from September to August
	activity <- as.matrix(r4[, paste0("m04_02", letters[1:12])])
	# first month with an activity, starting in January; NA if there is none
	first_month <- function(code) {
		m <- activity[, c(5:12, 1:4)] == code
		m[is.na(m)] <- FALSE
		ifelse(rowSums(m) == 0, NA, max.col(m, ties.method = "first"))
	}
	crops <- c("coffee", "khat", "maize", "enset", "unknown")
	# minor (belg) and major (meher) season
	inc1 <- crops[ifelse(r4$m04_01i %in% 1 & r4$m04_01j %in% 1:5, r4$m04_01j, NA)]
	inc2 <- crops[ifelse(r4$m04_01p %in% 1 & r4$m04_01q %in% 1:5, r4$m04_01q, NA)]
	white <- ifelse(r4$m04_01e %in% 1, "white", "")
	yellow <- ifelse(r4$m04_01f %in% 1, "yellow", "")
	orange <- ifelse(r4$m04_01g %in% 1, "orange", "")

	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		field_id = paste(r4$hhid, r4$plot_id, sep = "-"),
		adm3 = c("Chuko", "Dilla", "Wonago")[r4$admin2],
		location = carobiner::fix_name(as.character(haven::as_factor(r4$admin3)), "title"),
		survey_group = tolower(r4$treatment_name),
		landscape_position = c("upland", "upland", "lowland")[r4$m04_01a],
		field_size = as.numeric(r4$m04_01b) * c(0.0001, 0.125, 0.25, 1)[r4$m04_01c],
		farmer_gender = c("male", "female", "both")[r4$m04_01d],
		flesh_color = gsub(";+", ";", gsub("^;+|;+$", "", paste(white, yellow, orange, sep = ";"))),
		variety_type = ifelse(orange == "", "non-OFSP", ifelse(white == "" & yellow == "", "OFSP", "non-OFSP;OFSP")),
		variety_count = as.integer(r4$m04_01h),
		intercropped = ifelse(is.na(r4$m04_01i) & is.na(r4$m04_01p), NA, r4$m04_01i %in% 1 | r4$m04_01p %in% 1),
		intercrops = ifelse(is.na(inc1), inc2, ifelse(is.na(inc2) | inc1 == inc2, inc1, paste(inc1, inc2, sep = ";"))),
		land_tenure = c("owned", "sharecropped in", "rented in")[ifelse(r4$m04_02m == 9, NA, r4$m04_02m)],
		prep = first_month(1),
		plant = first_month(2),
		harvest = first_month(5)
	)
	# no type of variety reported
	d4$variety_type[d4$flesh_color == ""] <- NA
	d4$flesh_color[d4$flesh_color == ""] <- NA
	d4$variety_count[d4$variety_count == 0] <- NA

### last season with sweetpotato, and vine source
	src <- c(a = "own farm", b = "farmer", c = "farmer", d = "farmer", e = "farmer", f = "vine multiplier", g = "vine multiplier", h = "farmer training center", i = "farmer training center",
		k = "commercial farmer", l = "NGO", m = "government", n = "research institute", o = "market", p = "farm gate", q = "CIP", r = "other")
	used <- r3[, paste0("m03_02", names(src))] == 1
	used[is.na(used)] <- FALSE
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		# current long rains, last short rains, previous long rains; 4 is "before 2016"
		season = c("long rains", "short rains", "long rains", NA)[r3$m03_01b],
		year = c(2017, 2017, 2016, NA)[r3$m03_01b],
		seed_source = apply(used, 1, function(u) if (any(u)) paste(unique(src[u]), collapse = ";") else NA)
	)
	d <- merge(d4, d3, by = "hhid", all.x = TRUE)

	# planting in September to December is before the year of the (long or short) rains
	d$pyear <- ifelse(d$plant >= 9, d$year - 1, d$year)
	hyear <- ifelse(d$harvest > d$plant, d$pyear, d$pyear + 1)
	lyear <- ifelse(d$prep <= d$plant, d$pyear, d$pyear - 1)
	d$planting_date <- ifelse(is.na(d$pyear), NA, sprintf("%d-%02d", as.integer(d$pyear), d$plant))
	d$harvest_date <- ifelse(is.na(hyear), NA, sprintf("%d-%02d", as.integer(hyear), d$harvest))
	d$land_prep_date <- ifelse(is.na(lyear), NA, sprintf("%d-%02d", as.integer(lyear), d$prep))

### household
	# the first day of the Ethiopian year 2010 is 11 September 2017; months have 30 days
	idate <- as.Date("2017-09-11") + 30 * (r1$m00_03b - 1) + r1$m00_03a - 1
	idate[idate < as.Date("2017-11-25") | idate > as.Date("2018-01-31")] <- NA
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		interview_date = as.character(idate),
		# household head
		sex = c("male", "female", "female", "female")[r1$m01_02],
		age = as.numeric(r1$m01_03),
		education = c("none", rep("primary", 8), rep("secondary", 4), "technical", "university", "post-graduate")[r1$m01_05 + 1],
		education_years = as.numeric(ifelse(r1$m01_05 > 12, NA, r1$m01_05))
	)
	# sq meter, acre, hectare, are, timad G (Gedeo), timad S (Sidama)
	ha <- c(0.0001, 0.4046863, 1, 0.01, 0.125, 0.25)
	d2 <- data.frame(
		hhid = as.character(r2$hhid),
		hh_size = as.integer(r2$m02_27c),
		cropland_used = as.numeric(r2$m02_31a) * ha[r2$m02_31a_units],
		cropland_rentedin = ifelse(r2$m02_31b == 0, 0, r2$m02_31b * ha[ifelse(r2$m02_31b_units %in% 1:6, r2$m02_31b_units, NA)])
	)
	stopifnot(!anyDuplicated(d1$hhid), !anyDuplicated(d2$hhid), !anyDuplicated(d3$hhid))
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)

### location
	# woreda towns
	geo <- data.frame(
		adm3 = c("Chuko", "Dilla", "Wonago"),
		adm2 = c("Sidama", "Gedeo", "Gedeo"),
		longitude = c(38.35, 38.31, 38.2667),
		latitude = c(6.55, 6.4106, 6.3167)
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	d$country <- "Ethiopia"
	d$adm1 <- "Southern Nations, Nationalities"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000

	d$crop <- "sweetpotato"
	d$yield_part <- "roots"
	d$survey_year <- 2017L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# kebele
	d$trial_id <- paste(d$adm3, d$location, sep = "_")

	d[c("prep", "plant", "harvest", "year", "pyear")] <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
