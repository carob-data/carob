# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Understanding Smallholder Private Irrigation in Abaji, Federal Capital Territory, Nigeria

Understanding the nature of small-scale private irrigation systems in countries like Nigeria is important. This survey provides relevant information from farmers using irrigation to cultivate four major crops, rice, maize, pepper, and okra. The survey focuses on two villages in Abaji Area Council within the Federal Capital Territory because the area has seen the growths of private irrigation recently, but relative to the drier northern Nigeria, these irrigation systems in the more humid areas in Central Nigeria have been understudied. The survey was conducted in late May 2017.

The dataset consist of 178 farmers who irrigated at least one of their plots in 2017 season for growing either rice, maize, pepper or okra. It also includes information on various irrigation activities from the largest irrigated plot for each farm household. The information collected covers plot information, irrigation equipment / sources, inputs uses and outputs, irrigation adoption history, and household characteristics.
"

issues <- "
	The survey year is not in the data or the codebook. 2017 is taken from the name of the identifier variable (nigeria_irrig_17_id). The planting and harvest months are known but the year is not, so planting_date is only the year.
	The plot area (plotarea_GPS2) is that of the largest irrigated plot of the farmer. 74 of the 178 farmers irrigated two or three of the four crops on that plot, and the area of each crop is not known. The questionnaire does not ask whether crops were mixed or on separate parts of the plot. yield and expected_yield are given if the crops were grown one after the other (their months from planting to harvest overlap by at most one month). They are NA if the crops were in the field at the same time (79 of the 114 pairs of crops), because the crops may have been on separate parts of the plot. The fertilizer rates and the costs are still computed with the whole plot area, so they are too low where crops shared the plot at the same time.
	The harvest was not complete for 55 crops. For these, the amount harvested so far was divided by the reported fraction harvested, and stored in expected_yield and not in yield. This was not possible for two crops for which the reported fraction was 0.
	One maize harvest (hhid 181) is 27950 bags of 100 kg from 0.49 ha (and 85 bags were used). The amount harvested and sold were set to NA.
	Three fertilizer amounts of more than 50 bags of 50 kg (one of urea, two of NPK; 8500 to 9000 bags) were set to NA.
	Extreme values remain. Very small plots with large harvests give yields up to 188 t/ha for maize, 89 t/ha for pepper and 23 t/ha for rice; kept as reported.
	Harvests in the unit 'other' (4 records) could not be converted and are NA. The conversion factor to kg (q_5_5) is 1 for nearly all records, also for bags, and was not used.
	The grade of the NPK fertilizer is not stated; N_fertilizer, P_fertilizer and K_fertilizer are only computed if no NPK was used.
	The coordinates are those of the irrigation water source (river or channel), which is why some are not on land. They are missing for 4 farmers.
	The old version of this script used the label variables q_4_0_1 to q_4_0_4 to decide which crops were grown; that gave a rice record for all 178 farmers (59 irrigated rice) and a maize record for only 59 of the 118 maize growers. It also used the state from which migrants came (q_6_2b) as location, and the percentage kept for seed as previous_crop_residue_perc.
"

notes <- "
	There is one record for each farmer and crop (rice, maize, pepper, okra) that was irrigated on the largest irrigated plot. The questions on inputs and harvest are about the dry season; crops irrigated in the rainy season only have no such data.
	field_size is the GPS area of the plot (ha), not of the crop.
	Harvest and sales were reported in bags of 25, 50, 75 or 100 kg. crop_price is the sales value divided by the amount sold.
	hh_size is the number of persons living with the respondent plus one.
	Missing coordinates were replaced with the median coordinates of the other farmers (geo_from_source = FALSE).
	Not processed: the harvest (kg) of crops that were in the field at the same time as another crop. The harvest of each crop is in the source, but the area of each crop is not, so no yield can be computed.
"

	uri <- "doi:10.7910/DVN/AW2HNO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI",
		publication = "http://ebrary.ifpri.org/cdm/ref/collection/p15738coll2/id/131437",
		project = NA,
		carob_date = "2026-03-26",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "003_dataset.dta"]
	r <- carobiner::read.dta(f)
	# 52 records only have a plot area
	r <- r[r$q_5_a_1 != "", ]

	lat <- ifelse(!is.na(r$q_3_14a_1), r$q_3_14a_1, ifelse(!is.na(r$q_3_14a_2), r$q_3_14a_2, r$q_3_14a_3))
	lon <- ifelse(!is.na(r$q_3_14b_1), r$q_3_14b_1, ifelse(!is.na(r$q_3_14b_2), r$q_3_14b_2, r$q_3_14b_3))

	h <- data.frame(
		hhid = as.character(r$nigeria_irrig_17_id),
		field_size = r$plotarea_GPS2,
		land_tenure = tolower(trimws(as.character(r$q_2_1))),
		latitude = lat,
		longitude = lon,
		age = r$q_7_1,
		farmer_gender = tolower(as.character(r$q_7_2)),
		education = tolower(as.character(r$q_7_3)),
		hh_size = r$q_7_6a + r$q_7_6b + r$q_7_6c + 1
	)

	crops <- c("rice", "maize", "pepper", "okra")
	# variables with "did you irrigate" and "which season"
	virr <- c("q_2_4", "q_2_8", "q_2_12", "q_2_16")
	vsea <- c("q_2_5", "q_2_9", "q_2_13", "q_2_17")
	# month of planting and of harvest
	vpla <- c("q_2_6", "q_2_10", "q_2_14", "q_2_18")
	vhar <- c("q_2_7", "q_2_11", "q_2_15", "q_2_19")
	kgunit <- c(`kg`=1, `25kg bag`=25, `50kg bag`=50, `75kg bag`=75, `100 kg bag`=100)

	dd <- list()
	for (i in 1:4) {
		x <- h
		x$crop <- crops[i]
		x$irrigated <- r[[virr[i]]] == "yes"
		x$season <- as.character(r[[vsea[i]]])
		x$pmonth <- match(as.character(r[[vpla[i]]]), month.name)
		x$hmonth <- match(as.character(r[[vhar[i]]]), month.name)
		x$fertilizer_times <- as.integer(r[[paste0("q_4_90r_", i)]])
		x$herbicide_times <- as.integer(r[[paste0("q_4_91r_", i)]])
		x$insecticide_times <- as.integer(r[[paste0("q_4_92r_", i)]])
		x$weeding_times <- as.integer(r[[paste0("q_4_68r_", i)]])

		urea <- r[[paste0("q_4_94ra_", i)]]
		bag <- r[[paste0("q_4_94rb_", i)]] == "50kg bag"
		urea[which(bag & urea > 50)] <- NA
		x$urea <- ifelse(bag, urea * 50, urea)
		npk <- r[[paste0("q_4_95ra_", i)]]
		bag <- r[[paste0("q_4_95rb_", i)]] == "50kg bag"
		npk[which(bag & npk > 50)] <- NA
		x$npk <- ifelse(bag, npk * 50, npk)

		x$herbicide_cost <- r[[paste0("q_4_97r_", i)]] / x$field_size
		x$insecticide_cost <- r[[paste0("q_4_98r_", i)]] / x$field_size
		x$seed_cost <- r[[paste0("q_4_99r_", i)]] / x$field_size

		harv <- r[[paste0("q_5_4ra_", i)]] * kgunit[as.character(r[[paste0("q_5_4rb_", i)]])]
		sold <- r[[paste0("q_5_7ra_", i)]] * kgunit[as.character(r[[paste0("q_5_7rb_", i)]])]
		# 27950 bags of 100 kg
		harv[which(harv > 1000000)] <- NA
		sold[which(sold > 1000000)] <- NA
		x$harv <- harv
		x$sold <- sold
		x$complete <- r[[paste0("q_5_2r_", i)]] == "Yes"
		x$pct_done <- r[[paste0("q_5_3r_", i)]]
		x$sales <- r[[paste0("q_5_11r_", i)]]
		dd[[i]] <- x
	}
	d <- do.call(rbind, dd)
	d <- d[which(d$irrigated), ]

	d$season <- c("dry", "wet", "dry; wet")[match(d$season, c("dry season only", "rainy season only", "both seasons"))]

	d$yield <- ifelse(d$complete, d$harv / d$field_size, NA)
	i <- which(!d$complete & d$pct_done > 0)
	d$expected_yield <- NA
	d$expected_yield[i] <- d$harv[i] / (d$pct_done[i] / 100) / d$field_size[i]
	# The area of each crop is not known. If two or three crops were irrigated on the plot, the yield can only
	# be computed if the crops were grown one after the other. Count, for each month, the crops in the field
	infield <- matrix(FALSE, nrow(d), 12)
	for (m in 1:12) {
		infield[, m] <- ifelse(d$hmonth >= d$pmonth, m >= d$pmonth & m <= d$hmonth, m >= d$pmonth | m <= d$hmonth)
	}
	ncrops <- rowsum(infield + 0, d$hhid)
	# months with more than one crop; one month is allowed (harvest and planting in the same month)
	overlap <- rowSums(ncrops > 1)[d$hhid]
	shared <- d$hhid %in% d$hhid[duplicated(d$hhid)] & (is.na(overlap) | overlap > 1)
	d$yield[shared] <- NA
	d$expected_yield[shared] <- NA
	d$percentage_sold <- 100 * d$sold / d$harv
	d$percentage_sold[which(d$percentage_sold > 100)] <- NA
	d$crop_price <- d$sales / d$sold
	d$crop_price[which(d$sold == 0)] <- NA

	hasnpk <- d$npk > 0
	hasurea <- d$urea > 0
	d$fertilizer_type <- ifelse(hasnpk & hasurea, "NPK;urea", ifelse(hasnpk, "NPK", ifelse(hasurea, "urea", "none")))
	d$fertilizer_amount <- (d$npk + d$urea) / d$field_size
	i <- which(d$npk == 0)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- NA
	d$N_fertilizer[i] <- d$urea[i] * 0.46 / d$field_size[i]
	d$P_fertilizer[i] <- 0
	d$K_fertilizer[i] <- 0

	d$urea <- d$npk <- d$harv <- d$sold <- d$complete <- d$pct_done <- d$sales <- d$pmonth <- d$hmonth <- NULL

	d$geo_from_source <- !is.na(d$latitude)
	d$latitude[!d$geo_from_source] <- median(h$latitude, na.rm=TRUE)
	d$longitude[!d$geo_from_source] <- median(h$longitude, na.rm=TRUE)
	d$geo_source <- ifelse(d$geo_from_source, NA, "median of the coordinates of the other farmers")

	d$country <- "Nigeria"
	d$adm1 <- "Federal Capital Territory"
	d$adm2 <- "Abaji"
	d$currency <- "NGN"
	d$survey_year <- 2017L
	d$planting_date <- "2017"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- ifelse(d$crop %in% c("rice", "maize"), "grain", "fruit")
	d$yield_isfresh <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
