# R script for "carob"
# license: GPL (>=3)

## ISSUES
# These are on-farm variety trials (tricot, with the Climmob software). This script was moved from "survey"
# yield is NA for all plots of 77 farmers (231 plots) because the harvest of at least one of the three plots implies more than 10 t/ha of sorghum; 75 of them are in Singida, where up to 45 kg was reported (75 t/ha).
#   These farmers probably did not use the 6 m2 plots, or weighed something else than the grain. The rankings of these farmers are kept.
#   The reported harvest of all plots is in plot_harvest.
# 4 plots have a harvest of zero. These are kept, because the other plot(s) of the same farmer did have a harvest.
# It is not reported if the harvest was threshed, nor how dry it was; it is assumed to be air-dry grain
# The description of the dataset says "finger millet"; but the title, keywords, file name and accessions are for sorghum
# The year of the planting date was wrong for four farmers (harvest was more than 500 days after planting, or before planting)
# Farmers only named the best and the worst of the three varieties; the third variety got rank 2.
# The source of the coordinates was not recorded

## NEW VARIABLES
# plot_harvest: reported harvest of the plot, kg
# season_rain: amount of rain in the growing season according to the farmer (nothing, a little, average, a lot)
# rain_distribution: rainfall during the growing season according to the farmer (steady, erratic, it did not rain)
# season_temperature: temperature of the growing season compared to a normal season, according to the farmer
# grow_again: would the farmer like to grow this variety again?


carob_script <- function(path) {

"
BSF Sorghum crowd sourcing data for Dodoma and Singida Tanzania

24 different accessions/varieties of finger millet were randomly distributed to 300 farmers using the Alliance of Bioversity International and ICAT Climmob Version 2 software( http://climmob.net/Version_2/menu.html ). Three blind varieties were given to each farmer coded A, B and C and were planted in three  2m by 3m plots. This data set comprised of a total of 186 farmers who managed to successfully evaluate the three blind varieties they were given and successfully shared their data.
"

	uri <- "doi:10.7910/DVN/EM4LDO"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "BIOV; TARI",
		publication = NA,
		project = "Crowdsourcing",
		carob_date = "2025-09-10",
		carob_effort = NA,
		design = "tricot",
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;rank_score",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,
		notes = NA
	)

	f <- ff[basename(ff) == "Crowdsourcing project for sorghum in Dodoma and Singida Tanzana, 2018 to 2019.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Data")
	r2 <- carobiner::read.excel(f, sheet="Varieties received by farmers")

	# the variable names are in the first row
	names(r1) <- r1[1, ]
	r1 <- r1[-1, ]

	d1 <- data.frame(
		hhid = r1$`Farmers ID`,
		location = r1$Region,
		farmer_gender = c(F="female", M="male")[r1$`gender(M/F)`],
		age_group = gsub("\\(|\\)", "", r1$age),
		# Excel dates (days since 1899-12-30)
		planting_date = as.character(as.Date(as.numeric(r1$`planting_date(yyyy-mm-dd)`), origin = "1899-12-30")),
		harvest_date = as.character(as.Date(as.numeric(r1$`harvest_date(yyyy-mm-dd)`), origin = "1899-12-30")),
		season_rain = tolower(r1$`how_much_did_it_rain_during_the_crop_season-(A lot/Average/A little/Nothing)`),
		rain_distribution = tolower(r1$`how_was_the_rain-(Steady/Erratic/It did not rain)`),
		season_temperature = tolower(r1$`was_the_crop_season_warmer_or_colder_than_usual-(Warmer than usual/As usual/Colder than usual)`),
		again = r1$`from_the_3_varieties_which_one_would_you_like_to_grow_again-(All of them/A/B/C)`
	)

	# one record for each plot (variety A, B and C)
	plots <- lapply(c("A", "B", "C"), function(p) {
		a <- tolower(p)
		data.frame(
			hhid = r1$`Farmers ID`,
			plot_id = p,
			plot_harvest = as.numeric(r1[[paste0("weight_of_all_yield_of_the_variety_", a, "_in_kg")]]),
			# compared to the variety of the farmer
			rating_overall = tolower(r1[[paste0("variety_", a, "_9")]])
		)
	})
	plots <- do.call(rbind, plots)

	vars <- lapply(c("A", "B", "C"), function(p) {
		data.frame(hhid = r2$`Farmers ID`, plot_id = p, variety = r2[[paste("Variety", p)]])
	})
	vars <- do.call(rbind, vars)

	d <- merge(plots, d1, by="hhid", all.x=TRUE)
	d <- merge(d, vars, by=c("hhid", "plot_id"), all.x=TRUE)
	d <- d[order(d$hhid, d$plot_id), ]

	d$grow_again <- d$again == "All of them" | d$again == d$plot_id
	d$again <- NULL

	# wrong year: harvest was in 2019, and all others planted between December 2018 and March 2019
	i <- d$planting_date %in% c("2018-01-12", "2018-01-27")
	d$planting_date[i] <- gsub("2018", "2019", d$planting_date[i])
	d$planting_date[d$planting_date == "2019-12-20"] <- "2018-12-20"

	d$harvest_days <- as.numeric(as.Date(d$harvest_date) - as.Date(d$planting_date))

	# each farmer is a trial with three plots
	d$trial_id <- d$hhid
	d$record_id <- 1:nrow(d)

	d$crop <- "sorghum"
	d$yield_part <- "grain"
	d$plot_area <- 6 # 2 x 3 m
	d$yield <- d$plot_harvest * 10000 / d$plot_area
	# harvest that is not possible for a plot of 6 m2: see ISSUES
	high <- unique(d$hhid[which(d$yield > 10000)])
	d$yield[d$hhid %in% high] <- NA
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- TRUE

	d$country <- "Tanzania"
	d$location <- gsub(" Tanzania", "", d$location)
	d$adm1 <- ifelse(d$location == "Hombolo", "Dodoma", "Singida")
	d$longitude <- ifelse(d$location == "Hombolo", 35.9494, 34.7626)
	d$latitude <- ifelse(d$location == "Hombolo", -5.8917, -4.8249)
	d$geo_from_source <- FALSE
	d$geo_source <- "source not recorded"

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

	# rankings: 1 is the best and 3 is the worst of the three varieties
	traits <- c("early maturity", "pest resistance", "disease resistance", "drought resistance",
				"yield", "market value", "taste", "preference")

	ranks <- lapply(1:length(traits), function(i) {
		best <- r1[[paste0("best_variety_", i)]]
		worst <- r1[[paste0("worst_variety_", i)]]
		# not evaluated
		best[!(best %in% c("A", "B", "C"))] <- NA
		worst[!(worst %in% c("A", "B", "C"))] <- NA
		# the same variety cannot be the best and the worst
		same <- which(best == worst)
		best[same] <- NA
		worst[same] <- NA
		x <- lapply(c("A", "B", "C"), function(p) {
			score <- rep(NA_integer_, length(best))
			score[!is.na(best) & !is.na(worst)] <- 2L
			score[which(best == p)] <- 1L
			score[which(worst == p)] <- 3L
			data.frame(hhid = r1$`Farmers ID`, plot_id = p, rank_variable = traits[i], rank_score = score)
		})
		do.call(rbind, x)
	})
	long <- do.call(rbind, ranks)
	long <- long[!is.na(long$rank_score), ]
	long <- merge(long, d[, c("hhid", "plot_id", "trial_id", "record_id")], by=c("hhid", "plot_id"))
	long <- long[order(long$record_id, long$rank_variable), ]

	carobiner::write_files(path, meta, d, long=long)
}
