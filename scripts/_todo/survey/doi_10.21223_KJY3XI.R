# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pesticide_used: logical, was any pesticide used?

carob_script <- function(path) {

"
Dataset for: Homa Bay preschooler caregiver Survey-data

Background: Persistent prevalence of high malnutrition in poor households in developing countries calls for enhancement of cost-effective nutrition interventions among the vulnerable groups. One responsive way is to promote regular consumption of home-grown biofortified foods, particularly in the micronutrient-deficient groups. Previous nutrition interventions have targeted adults with behavior change education, but have rarely explored the potential of nutrition education of preschoolers as change agents. Objectives: This study sought to assess the effect of nutrition education targeting preschool children and their caregivers on their consumption of vitamin A–biofortified orange-fleshed sweetpotato (OFSP) in rural farm households in Homa Bay County, Kenya. Methods: A total of 431 preschooler-caregiver pairs from 15 village-level clusters were recruited into a randomized controlled trial. The sample was randomized into 1 control (3 villages) and 3 treatment groups (4 villages each). Treatments involved channeling nutrition education to preschoolers through their learning materials (preschooler treatment); the caregivers through their mobile phones (caregiver treatment); and to both preschoolers and their caregivers simultaneously (integrated treatment). Baseline and follow-up household-level surveys were conducted with the caregivers, and consumption data were collected from the preschoolers using a child dietary diversity register. Class teachers sought 24-h consumption recalls of the preschoolers for 19 consecutive schooldays. Results: The results of a zero-inflated Poisson regression showed that the phone-mediated and multichanneled nutrition education approaches significantly increased the number of days of OFSP consumption. The integrated nutrition education approach significantly increased the preschoolers' likelihood to consume OFSP, number of OFSP consumption days, and likelihood to consume it more than once per week by 11%, 77%, and 20%, respectively. Conclusions: Nutrition education through OFSP-branded preschoolers' learning materials and phone-mediated messages provides effective nudges to the caregivers to feed their preschoolers regularly with OFSP. This could have implications for realizing sustainable nutrition programs in biofortified crop-growing areas.
"

	issues <- "
	The title and description of the dataset are for a nutrition survey in Homa Bay, Kenya. The data used here are from a survey of potato farmers in Adamaoua, Cameroon.
	That survey is not described. The meaning of the variables is from the labels (in French).
	In many records the season has no year. The records are for 2019 and 2020, but the order is not known.
	Coordinates of most villages seem to be in degrees and minutes (e.g. 14.1321 for 14 degrees and 13.21 minutes). They were converted. For villages near Ngan-Ha this is less certain.
	The amounts in units of 10 kg are often very low. Perhaps the unit is wrong.
"

	notes <- "
	Potato farmers in Adamaoua, Cameroon, interviewed in November 2020. One record for each plot and season in 2019 and 2020.
	The harvest and the seed are in kg, tonnes, or in bags and boxes with a known weight. Other units (cartons, buckets, bags) give yield and seed_rate NA.
	The code 99 (missing) could also be a real number of bags.
	Yields below 500 kg/ha (often less than the seed that was used) are NA.
	Seed rates below 100 and above 3000 kg/ha are NA.
	plot_id is the number of the record of the household. The plots were not identified.
	irrigated is TRUE for plots that were irrigated, or rainfed with irrigation.
	The variety is NA if it was \"other\".
	planting_date and harvest_date are the first and last month of the season, if the year is known.
	Latitude and longitude were swapped for some households. This was corrected.
	The coordinates of 15 of the 141 households are missing. If possible they are from another household in the village.
	Altitudes are as recorded. One altitude (540 m) is NA because the neighbours are at 960 m.
	Age is only known as up to 35 or more than 35 years.
	MISSING: fertilizer types.
	NOT PROCESSED: fertilizer amounts by household (not by plot), pests, training, and names, e-mail addresses and phone numbers of farmers.
	NOT PROCESSED: the survey in Homa Bay (390 caregivers). It is about nutrition. It has the size of the plot with orange-fleshed sweetpotato, but the harvest is only the number of roots.
"

	uri <- "doi:10.21223/KJY3XI"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "DATA_ADAMAOUA (Dataset_from_Baseline_survey).sav"]
	fplot <- ff[basename(ff) == "DATA_ADAMAOUA_PG (Dataset_from_Baseline_survey).sav"]

	rhh <- haven::read_sav(fhh)
	rplot <- haven::read_sav(fplot)

	# weight of a unit
	units <- data.frame(
		unit = c("1 TONNE", "1 TONNR", "TONNE", "1000 KG", "1000KG", "SACS DE 1000KG", "500 KG", "100 KG", "100KG", "SAC 100 KG", "SAC 100KG", "SAC DE 100 KG", "SACS DE 100KG", "SACS DE 100KG 1", "SACS DE 100KH", "CARTON DE 100KG", "50 KG", "SACS DE 50KG", "PANIER 50KG", "CARTON 20KG", "10 KG", "10KG", "SACS DE 10KG", "PANIER 4KG", "KG"),
		kg = c(rep(1000, 6), 500, rep(100, 9), 50, 50, 50, 20, 10, 10, 10, 4, 1)
	)
	seed <- as.numeric(rplot$QTE1)
	seed[which(seed == 99)] <- NA
	seed <- seed * units$kg[match(rplot$UNITE1, units$unit)]
	harvest <- as.numeric(rplot$QTE2)
	harvest[which(harvest == 99)] <- NA
	harvest <- harvest * units$kg[match(rplot$UNITE2, units$unit)]
	area <- as.numeric(rplot$A4)

	d <- data.frame(
		hhid = as.character(rplot$ID_BASLINE),
		crop = "potato",
		variety = c("Désirée", "Dosa", "Manate", "Cipira", "Banso", NA)[rplot$A1],
		yield_part = "tubers",
		yield = harvest / area,
		yield_isfresh = TRUE,
		field_size = area,
		seed_rate = seed / area,
		seed_source = ifelse(rplot$A5 == 1, "certified seed", "uncertified seed"),
		pesticide_used = rplot$A6 == 1,
		fertilizer_used = rplot$A7 %in% c(1, 3),
		OM_used = rplot$A7 %in% 2:3,
		irrigated = rplot$A9 %in% 2:3
	)
	d$yield[which(d$yield < 500)] <- NA
	d$seed_rate[which(d$seed_rate < 100 | d$seed_rate > 3000)] <- NA
	# number the records of a household, because some are the same
	d$plot_id <- as.character(ave(seq_len(nrow(d)), d$hhid, FUN=seq_along))
	d$fertilizer_used[is.na(rplot$A7)] <- NA
	d$OM_used[is.na(rplot$A7)] <- NA
	d$irrigated[is.na(rplot$A9)] <- NA
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)
	traction <- cbind(ifelse(rplot$A83 == 1, "animal", NA), ifelse(rplot$A81 == 1, "manual", NA), ifelse(rplot$A82 == 1, "tractor", NA))
	d$land_prep_traction <- apply(traction, 1, function(x) paste(x[!is.na(x)], collapse=";"))
	d$land_prep_traction[d$land_prep_traction == ""] <- NA

	# the season is written as "AVRIL-JUIL-2020", "MAI-AO!T-2019", or without a year
	s <- gsub(" ", "-", trimws(rplot$A2))
	s <- gsub("AO!T", "AOUT", s)
	# the interviews were in 2020
	s <- gsub("FEV2021", "FEV2020", s)
	months <- c(JANV=1, JAN=1, FEV=2, MARS=3, AVRIL=4, MAI=5, JUIN=6, JUIL=7, AOUT=8, SEPT=9, OCT=10, NOV=11, DEC=12)
	first <- unname(months[gsub("[^A-Z].*$", "", s)])
	last <- unname(months[sub("^[^-]*-([A-Z]+).*$", "\\1", s)])
	year <- rep(NA_real_, length(s))
	k <- grep("[0-9][0-9]$", s)
	year[k] <- 2000 + as.numeric(substr(s, nchar(s)-1, nchar(s))[k])
	# the season ends in the next year if the last month is before the first month
	planted <- ifelse(last < first, year - 1, year)
	d$planting_date <- ifelse(is.na(planted), NA, sprintf("%.0f-%02.0f", planted, first))
	d$harvest_date <- ifelse(is.na(planted), NA, sprintf("%.0f-%02.0f", year, last))

	i <- match(rplot$ID_BASLINE, rhh$ID_BASLINE)
	d$country <- "Cameroon"
	d$adm1 <- "Adamaoua"
	d$adm2 <- carobiner::replace_values(as.character(rhh$Q8), c("FARO ET DE", "FARO ET DEO", "DJEREM", "MBERE", "VINA"), c("Faro-et-Déo", "Faro-et-Déo", "Djérem", "Mbéré", "Vina"))[i]
	d$location <- carobiner::fix_name(as.character(rhh$Q10), "title")[i]
	d$location[d$location == ""] <- NA

	lon <- as.numeric(rhh$Q11E)
	lat <- as.numeric(rhh$Q11N)
	k <- which(lon < 10)
	lon[k] <- as.numeric(rhh$Q11N)[k]
	lat[k] <- as.numeric(rhh$Q11E)[k]
	# These places have coordinates in decimal degrees, the others in degrees and minutes
	decimal <- grepl("TOURNINGAL|NGAWA|LIBONG|NEMI|KATIL|MALO|MAIBORNO", rhh$Q10)
	lon <- ifelse(decimal, lon, floor(lon) + 100 * (lon %% 1) / 60)
	lat <- ifelse(decimal, lat, floor(lat) + 100 * (lat %% 1) / 60)
	# another household in the same village
	k <- which(is.na(lon))
	j <- match(rhh$Q10[k], rhh$Q10[!is.na(lon)])
	lon[k] <- lon[!is.na(lon)][j]
	lat[k] <- lat[!is.na(lat)][j]
	d$longitude <- round(lon, 5)[i]
	d$latitude <- round(lat, 5)[i]
	d$elevation <- as.numeric(rhh$Q11A)[i]
	d$elevation[which(d$elevation == 540)] <- NA
	d$geo_from_source <- TRUE

	d$sex <- c("male", "female")[rhh$Q14][i]
	d$cooperative_member <- (rhh$Q19 == 1)[i]
	price <- as.numeric(rhh$B4)
	price[which(price == 999)] <- NA
	d$seed_price <- price[i]
	d$currency <- "XAF"
	d$interview_date <- paste0("2020-11-", rhh$Q2J)[i]

	d$trial_id <- "Adamaoua potato baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
