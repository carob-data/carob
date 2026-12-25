# R script for "carob"
# license: GPL (>=3)



carob_script <- function(path) {

"
How accurate are yield estimates from crop cuts? Evidence from smallholder maize farms in Ethiopia

Agricultural statistics and applied analyses have benefitted from moving from farmer estimates of yield to crop cut based estimates, now regarded as a gold standard. However, in practice, crop cuts and other sample-based protocols vary widely in the details of their implementations and little empirical work has documented how alternative yield estimation methods perform. Here, we undertake a well-measured experiment of multiple yield estimation methods on 237 smallholder maize plots in Amhara region, Ethiopia. We compare yield from a full plot harvest with farmer assessments and with estimates from a variety of field sampling protocols: W-walk, transect, random quadrant, random octant, center quadrant, and 3 diagonal quadrants. We find that protocol choices are important: alternative protocols vary considerably in their accuracy relative to the whole plot, with absolute mean errors ranging from 23 (farmer estimates) to 10.6 (random octant). Furthermore, while most methods approximate the sample mean reasonably well, the divergence of individual measures from true plot-level values can be considerable. We find that randomly positioned quadrants outperform systematic sampling schemes: the random octant had the best accuracy and was the most cost-effective. The nature of bias is non-classical: bias is correlated with plot size as well as with plot management characteristics. In summary, our results advocate that even 'gold standard' crop cut measures should be interpreted cautiously, and more empirical work should be carried out to validate and extend our conclusions.
"
issues <- "
	There is no codebook. The weights of the octants (M5.Sub1.W to Sub8.W) are taken to be cobs and not grain: the weight
	per cob (median 0.18 kg) is the same as in the quadrats, where the variable is named \"wgt_cobs\".
	The paper gives a mean yield of 5950 kg/ha for 237 plots and does not mention the shelling percentage.
	That is close to the mean weight of the cobs (6020 kg/ha for all plots). Grain is 77% of that (median).
	12 plots have an octant with a weight that does not fit the number of cobs. Yield and fwy_cobs are set to NA for these.
	Weight in kg (cobs): D29 380.52 (345); D33 727.32 (667); D79 61.30 (74); WG02 421 (596); D13 110.62 (131);
	F41 572 (520); WG92 174 (225); F38 739.37 (762); WG99 29.38 (660); F25 11.79 (409); F21 21.15 (290); D11 1 (1).
	It is not known which 237 of the 298 plots were used in the paper.
	Fertilizer (urea and DAP) is high: the median is 772 kg/ha, and 91 farms have more than 1000 kg/ha.
	The amounts may be for more land than the measured plot. More than 2000 kg/ha is set to NA (8 farms:
	F38 2776, WG10 2772, D33 2703, WG35 2381, D29_2 2290, D27_2 2159, WG76 2054, WG02 2022). Their N was 704 to 965 kg/ha.
	It is not certain that the second fertilizer is DAP. The paper has DAP, but NPS was common in the region in 2019.
	A household of 3204 persons (3201 adults) is set to NA; the others are at most 27.
"

notes <- "
	The yields were given to the wrong farms: they were computed in the order of the raw data, but used after merge() had sorted
	the farms. The yield of 90% of the farms was divided by the area of another farm. Corrected.
	The yield is the harvest of the whole plot, measured in eight octants. It was the weight of the cobs before.
	It is now the weight of the grain, with the shelling percentage of a sample of each octant.
	Weights over 400 kg were divided by 10. That was wrong for octants with many cobs (D07, D51, WG03); undone.
	Only two weights have a clear decimal error: D66 785 kg (519 cobs) and F33 856 kg (381 cobs).
	Moisture of 79.6% (F55), 8.4% (F27) and 0% (D15) in one octant was replaced by the median of the other octants.
	labour_days in the paper is wrong; see the comment in the script.
	MISSING: planting date, potassium fertilizer.
	NOT PROCESSED: the other yield estimates (W-walk, transect, quadrats, guess of the farmer),
	and the management questions that cannot be understood without a codebook (e.g. Q9, Q11 to Q16, Q19).
"

	uri <- "doi:10.1016/j.foodpol.2021.102122"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group, files="https://ars.els-cdn.com/content/image/1-s2.0-S0306919221001019-mmc7.zip")

	meta <- data.frame(
		dataset_id = yuri::simpleURI(uri),
		uri = uri, 
		carob_group = group,
		authors = "Frederic Kosmowski; Jordan Chamberlin; Hailemariam Ayalew; Tesfaye Sida; Kibrom Abay; Peter Craufurd",
		title = "How accurate are yield estimates from crop cuts? Evidence from smallholder maize farms in Ethiopia",
		description = "Agricultural statistics and applied analyses have benefitted from moving from farmer estimates of yield to crop cut based estimates, now regarded as a gold standard. However, in practice, crop cuts and other sample-based protocols vary widely in the details of their implementations and little empirical work has documented how alternative yield estimation methods perform. Here, we undertake a well-measured experiment of multiple yield estimation methods on 237 smallholder maize plots in Amhara region, Ethiopia. We compare yield from a full plot harvest with farmer assessments and with estimates from a variety of field sampling protocols: W-walk, transect, random quadrant, random octant, center quadrant, and 3 diagonal quadrants. We find that protocol choices are important: alternative protocols vary considerably in their accuracy relative to the whole plot, with absolute mean errors ranging from 23 (farmer estimates) to 10.6 (random octant). Furthermore, while most methods approximate the sample mean reasonably well, the divergence of individual measures from true plot-level values can be considerable. We find that randomly positioned quadrants outperform systematic sampling schemes: the random octant had the best accuracy and was the most cost-effective. The nature of bias is non-classical: bias is correlated with plot size as well as with plot management characteristics. In summary, our results advocate that even 'gold standard' crop cut measures should be interpreted cautiously, and more empirical work should be carried out to validate and extend our conclusions.",
		license = "CC-BY-4.0",
		data_citation = "Frederic Kosmowski; Jordan Chamberlin; Hailemariam Ayalew; Tesfaye Sida; Kibrom Abay; Peter Craufurd (2021). How accurate are yield estimates from crop cuts? Evidence from smallholder maize farms in Ethiopia. Food Policy 102:102122",
 		version = NA,
		data_organization = "SPIA;CIMMYT;TCD;IFPRI",
		publication = "doi:10.1016/j.foodpol.2021.102122;doi:10.3390/rs14091995",
		project = "TAMASA",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield", 
		carob_completion = 85,
		carob_contributor = "Robert Hijmans",
		carob_date = "2025-08-08",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		notes = NA,
		design = NA
	)
	
	r <- carobiner::read.RData(ff)

	d <- data.frame(
		crop= "maize",
		country = "Ethiopia",
		date = format(as.Date(r$data$surveyDate, format = "%m/%d/%Y"), "%Y-%m-%d"),
		harvest_date = format(as.Date(r$data$surveyDate, format = "%m/%d/%Y"), "%Y-%m-%d"),
		adm1 = carobiner::fix_name(gsub("_", " ", r$data$note_demog.region), "title"),
		adm2 = carobiner::fix_name(gsub("_", " ", r$data$note_demog.zone), "title"),
		adm3 = r$data$note_demog.woreda, 
		adm4 = trimws(r$data$note_demog.Kebele),
		location = r$data$note_demog.village,
		latitude = r$data$M3._M3.GPS_latitude,
		longitude = r$data$M3._M3.GPS_longitude,
		elevation = r$data$M3._M3.GPS_altitude,
		geo_uncertainty = r$data$M3._M3.GPS_precision,
		variety_type = tolower(r$data$S1b.S1.Q1), 
		variety = trimws(r$data$S1b.S1.Q2),
		insecticide_used = as.logical(r$data$S1b.S1.Q17),
		herbicide_used = as.logical(r$data$S1b.S1.Q18),
		irrigated = as.logical(r$data$S1b.S1.Q10),
		hhid = r$data$note_demog.hhid,
		hh_size = as.numeric(r$data$note_demog.hhsize),
		urea = as.numeric(r$data$S1b.S1.Q7),
		npsdap = as.numeric(r$data$S1b.S1.Q8),
		seed_rate = r$data$S1b.S1.Q4b
	)

## labour_days is different than in the paper. The code from the paper had this error that transposes (effectively randomizes) the data	
##	data [, c(65,66,67,69,70,71)] <- apply (data [, c(65,66,67,69,70,71)], 1, as.numeric)
## it should be
##	data [, c(65,66,67,69,70,71)] <- sapply (data [, c(65,66,67,69,70,71)], as.numeric)

	lab <- r$data[, c("S1b.S1.Q20_1", "S1b.S1.Q20_2", "S1b.S1.Q20_3", "S1b.S1.Q21_1", "S1b.S1.Q21_2", "S1b.S1.Q21_3")]
	d$labour <- apply(lab, 1, \(x) sum(as.numeric(x), na.rm=TRUE))

	d$hh_size[which(d$hh_size > 50 | d$hh_size == 0)] <- NA

	# spelling variants, e.g. "BH 540", "BH_540", "540"
	v <- gsub("[ _-]", "", toupper(d$variety))
	v <- gsub("^(BH)?([0-9]+)(BH)?$", "BH\\2", v)
	v[v == "BH60"] <- "BH660"
	d$variety <- ifelse(grepl("^BH", v), v, d$variety)
	d$variety[v %in% c("LIMU", "LIMMU", "LEMO", "LEMU", "LIMO", "IIMU")] <- "Limu"
	d$variety[v == "BH"] <- NA

	# Wn has the weight of the cobs of each octant, Mn the moisture of the grain (%),
	# Cn the number of cobs, SCn and SGn the weight of the cobs and of the grain of a sample
	Wn <- paste0("M5.M5.Sub", 1:8, ".W")
	Mn <- paste0("M5.M5.Sub", 1:8, ".Mo")
	Cn <- paste0("M5.M5.Sub", 1:8, ".cobs")
	SCn <- paste0("M5.M5_wgt_cobs_Sub", 1:8)
	SGn <- paste0("M5.M5_wgt_grain_Sub", 1:8)
	W <- as.matrix(r$data[, Wn])
	M <- as.matrix(r$data[, Mn])
	ncobs <- as.matrix(r$data[, Cn])
	id <- r$data$note_demog.hhid
	# decimal errors
	W[id == "D66", 1] <- 78.5
	W[id == "F33", 5] <- 85.6
	# not possible given the number of cobs, see issues
	W[id %in% c("D29", "D33", "D79", "WG02", "D13", "F41", "WG92", "F38", "WG99", "F25", "F21", "D11"), ] <- NA
	M[M < 10 | M > 40] <- NA
	Mmed <- apply(M, 1, median, na.rm=TRUE)
	M <- ifelse(is.na(M), Mmed[row(M)], M)
	# grain / cob. Some samples have an error (e.g. 96 kg); use the median of the plot for these
	shell <- as.matrix(r$data[, SGn]) / as.matrix(r$data[, SCn])
	shell[!is.finite(shell) | (shell < 0.5) | (shell > 1)] <- NA
	Smed <- apply(shell, 1, median, na.rm=TRUE)
	shell <- ifelse(is.na(shell), Smed[row(shell)], shell)

	d$yield <- rowSums(W * shell * (100 - M) / 87.5)
	d$fwy_cobs <- rowSums(W)
	d$shelling_percentage <- 100 * Smed
	# the number of cobs of D20 has an error (4255 in one octant)
	d$cob_density <- ifelse(id == "D20", NA, rowSums(ncobs))

	d <- merge(d, r$GIS[,c("note_demog.hhid", "area_m2")], by.x="hhid", by.y="note_demog.hhid")

	d$trial_id <- as.character(1:nrow(d))
	d$yield_part <- "grain"
	d$yield_moisture <- 12.5

	d$yield <- 10000 * d$yield / d$area_m2  # kg/ha
	d$fwy_cobs <- 10000 * d$fwy_cobs / d$area_m2
	d$cob_density <- 10000 * d$cob_density / d$area_m2
	d$seed_rate <- 10000 * d$seed_rate / d$area_m2 
	d$labour <- 10000 * d$labour / d$area_m2

	d$urea <- 10000 * d$urea / d$area_m2
	d$npsdap <- 10000 * d$npsdap / d$area_m2

	d$N_fertilizer <- d$urea * .46 + d$npsdap * .18
	d$P_fertilizer <- d$npsdap * .201
	d[which(d$urea + d$npsdap > 2000), c("N_fertilizer", "P_fertilizer")] <- NA
	d$fertilizer_type <- ifelse(d$urea > 0, ifelse(d$npsdap > 0, "DAP; urea", "urea"), ifelse(d$npsdap > 0, "DAP", "none"))
	d$urea <- d$npsdap <- NULL

  
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- TRUE
	d$crop_cut <- TRUE

	d$plot_area <- d$area_m2
	d$area_m2 <- NULL	
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

