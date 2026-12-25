# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_method: flat, mounds, ridges

carob_script <- function(path) {

"
Dataset for: Viable Sweetpotato Technologies in Africa (VISTA) Endline Survey

Orange-fleshed sweetpotato (OFSP) as a staple food providing necessary body energy in the human diet besides significant amounts of Vitamin A addressing both Vitamin A deficiency (VAD) and body energy needs unlike other sweetpotato types. The Viable Sweetpotato Technologies in Africa (VISTA) – Tanzania project was designed to expand the production and utilization of nutritious OFSP into seven districts in Mbeya, Iringa and Morogoro regions which were part of USAID’s Feed the Future (FTF) zones of influence (ZOI). An End line survey was conducted in August to September 2017 with the major objective of measuring the changes achieved as compared to the baseline survey conducted in October to November 2015 before the project intervention was initiated among the beneficiaries. Key areas of measurement included: knowledge on sweetpotato and OFSP production and farming practices among households; knowledge on Vitamin A and Vitamin A rich foods including OFSP; contribution of OFSP to improved Vitamin A intake among households; and consumption of OFSP and other Vitamin A rich foods by caregivers and children aged 6-59 months old.
"

	issues <- "
	The survey has no yields that can be used. See notes.
	Many plots have an area of 1 to 4 m2 in the data. It is not known if the unit or the number is wrong.
	312 household numbers are in both rounds, but not all are the same household according to the interviews.
"

	notes <- "
	Two rounds of a household survey: October to November 2015 (baseline) and August to September 2017 (endline).
	One record for each sweetpotato plot. Households without a sweetpotato plot are not included.
	hhid is the village number and the household number. trial_id has the round.
	The harvest date is the first month with a major harvest, or a minor harvest if there was none, in the 12 months before the interview.
	The area of plots of less than 5 m2 is NA.
	percentage_sold is the middle of a class (e.g. 17 for 10-25%), for all sweetpotato of the household in the last year.
	planting_method and hired_labour are for all sweetpotato of the household.
	Sex, age and education are of the head of the household.
	The coordinates are for the district. The coordinates in the data were removed by the authors.
	MISSING: planting dates, varieties by plot, fertilizer use.
	NOT PROCESSED: harvests. They were asked as the frequency and amount in months with a minor or major harvest, mostly in local units. This does not give reliable yields (as in the Mama SASHA and Marando Bora surveys that used the same questions).
	NOT PROCESSED: most preferred variety, vine sources by household, sales, knowledge, nutrition and assets.
"

	uri <- "doi:10.21223/P3/S3HUN0"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "VISTA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Baseline_Endline Survey.dta"]
	r <- haven::read_dta(f, encoding="latin1")

	crops <- data.frame(
		code = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 15, 16, 17, 20, 22, 28, 44, 50, 62, 71, 77, 85, 92, 93),
		crop = c("maize", "rice", "sorghum", "cassava", "sweetpotato", "common bean", "groundnut", "banana", "sweetpotato", "potato", "tobacco", "chili pepper", "chili pepper", "sunflower", "sesame", "sugarcane", "cowpea", "vegetable", "tomato", "cowpea", "pea", "soybean", "millet", "kale", "taro", "yam", "vegetable")
	)

	d <- list()
	# there are at most six plots
	for (j in 1:6) {
		p <- as.data.frame(lapply(r[paste0(c("h06", "h07", "h08", "h09", "h10", "h11", "h12", "h14", "h15"), "_0", j)], as.numeric))
		names(p) <- c("field", "position", "area", "unit", "white", "yellow", "orange", "intercropped", "intercrop")
		hv <- as.matrix(sapply(r[paste0("h17_", 1:12, "_0", j)], as.numeric))
		# baseline: November 2014 to October 2015. Endline: August 2016 to July 2017
		k0 <- c(11:12, 1:10)
		k1 <- c(8:12, 1:7)
		h0 <- c(sprintf("2014-%02d", 11:12), sprintf("2015-%02d", 1:10))[apply(hv[, k0], 1, function(x) c(which(x == 2), which(x == 1))[1])]
		h1 <- c(sprintf("2016-%02d", 8:12), sprintf("2017-%02d", 1:7))[apply(hv[, k1], 1, function(x) c(which(x == 2), which(x == 1))[1])]
		color <- cbind(ifelse(p$orange == 1, "orange", NA), ifelse(p$white == 1, "white", NA), ifelse(p$yellow == 1, "yellow", NA))
		d[[j]] <- data.frame(
			row = 1:nrow(r),
			plot_id = as.character(p$field),
			crop = "sweetpotato",
			# m2, acre, ha
			field_size = p$area * c(0.0001, 0.4046863, 1)[match(p$unit, 1:3)],
			flesh_color = apply(color, 1, function(x) paste(x[!is.na(x)], collapse=";")),
			landscape_position = c("homestead", "upland", "lowland")[p$position],
			intercrops = ifelse(p$intercropped == 0, "none", crops$crop[match(p$intercrop, crops$code)]),
			harvest_date = ifelse(r$survey == 0, h0, h1)
		)
	}
	d <- do.call(rbind, d)
	d <- d[!is.na(d$plot_id), ]
	d$field_size[which(d$field_size < 0.0005)] <- NA
	d$intercrops[which(d$intercrops == "sweetpotato")] <- NA
	d$flesh_color[d$flesh_color == ""] <- NA

	r <- r[d$row, ]
	d$row <- NULL
	d$hhid <- paste(r$a04, r$a05, sep="_")
	d$trial_id <- ifelse(r$survey == 0, "VISTA baseline", "VISTA endline")
	d$survey_year <- ifelse(r$survey == 0, 2015L, 2017L)
	pm <- cbind(ifelse(r$h05c == 1, "flat", NA), ifelse(r$h05b == 1, "mounds", NA), ifelse(r$h05a == 1, "ridges", NA))
	d$planting_method <- apply(pm, 1, function(x) paste(x[!is.na(x)], collapse=";"))
	d$planting_method[d$planting_method == ""] <- NA
	d$hired_labour <- c(FALSE, TRUE)[match(r$h03b, 0:1)]
	d$percentage_sold <- c(0, 5, 17, 37, 50, 62, 87, 100)[match(r$h23, 1:8)]

	# in acres, sometimes m2 or ha
	ha <- c(0.0001, 0.4046863, 1)
	up <- ifelse(r$g01a == 0, 0, as.numeric(r$g02a) * ha[match(r$g02a1, 1:3)])
	low <- ifelse(r$g01b == 0, 0, as.numeric(r$g02b) * ha[match(r$g02b1, 1:3)])
	d$cropland_used <- up + low
	d$cropland_used[which(d$cropland_used < 0.01 | d$cropland_used > 50)] <- NA
	d$n_fields <- as.integer(r$g01a + r$g01b)
	d$n_fields[which(d$n_fields > 100)] <- NA

	# the first member is the head of the household
	d$sex <- c("female", "male")[match(r$sex_01, 0:1)]
	d$age <- d$survey_year - as.numeric(r$yrborn_01)
	d$age[which(d$age < 12 | d$age > 110)] <- NA
	edu <- as.numeric(r$educ_01)
	edu[which(edu == 20)] <- 0
	d$education <- as.character(cut(edu, c(-1, 0, 6, 7, 10, 11, 13, 16), c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "advanced secondary", "tertiary")))

	d$country <- "Tanzania"
	d$adm1 <- carobiner::fix_name(as.character(r$a01a), "title")
	d$adm2 <- carobiner::fix_name(gsub("\u0092", "'", as.character(r$a02a)), "title")
	d$adm2[d$adm2 == "Waging'ombe"] <- "Wanging'ombe"
	d$adm3 <- carobiner::fix_name(gsub("\u0092", "'", as.character(r$a03a)), "title")
	d$location <- carobiner::fix_name(gsub("\u0092", "'", as.character(r$a04a)), "title")
	year <- ifelse(r$survey == 0, 2015, 2017)
	d$interview_date <- sprintf("%04d-%02d-%02d", as.integer(year), as.integer(r$a16b), as.integer(r$a16a))
	# one date was entered as 0, 0, 2808
	d$interview_date[which(r$a16b == 0)] <- "2017-08-28"

	geo <- data.frame(
		adm2 = c("Chunya", "Gairo", "Iringa", "Mbozi", "Mufindi", "Ulanga", "Wanging'ombe"),
		latitude = c(-8.5333, -6.1333, -7.7700, -9.1000, -8.5900, -8.6833, -9.0500),
		longitude = c(33.4167, 36.8667, 35.6900, 32.9333, 35.2900, 36.7167, 34.6333)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
