# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot (1-10)
# cmd_infection_type: cassava mosaic infection type ("healthy", "cutting-borne", "whitefly-borne")
# typhlodromalus_present: is the predatory mite Typhlodromalus aripo present on the plant? (logical)

carob_script <- function(path) {

"
Cassava clonal evaluation in Cameroon, 2011

RTB is a partnership collaboration of five research centers, led by the International Potato Center, with decades of experience in these crops on different continents, including four CGIAR research centers (Bioversity International, the International Center for Tropical Agriculture, the International institute of Tropical Agriculture and the International Potato Center) and the French Agricultural Research Centre for International Development (CIRAD). By working with more than 360 other partners, these five centers mobilize complementary expertise and resources; avoid duplication of efforts; and create synergies to increase the benefits of their research for smallholder farmers, consumers and other stakeholders.
"

issues <- "
	Three plots were recorded twice on one date, with different values; both sets are kept.
	These are 92/0067 rep 1 and 2 (2011-03-21) and 92/0067 rep 3 (2011-07-20).
	2010-11-25: 01/0098 rep 3 has plant 10 twice, and 06/2630 rep 3 has no plant 10.
	Sooty mould is documented as absent (0) or present (1), but 33 records have 2 or 3.
	Sooty mould is 1 for nearly all plants until 2011-03; 1 may have meant 'no symptoms'.
	The codebook has the descriptions of adult whiteflies and normal nymphs swapped.
	The unit of the field size (2500) is not given; it is assumed to be m2.
	The severity scales are not documented; 1-5 is assumed because these are the values used.
"

notes <- "
	24 clones, 3 replications, 10 plants per plot, scored on nine dates.
	Misspelled clone names were corrected; each fits the one plot that was missing on that date.
	SN 3391-3400: 98/0002 rep 3 changed to rep 1, the missing plot, listed before rep 2.
	SN 530: 98/0002 rep 3 plant 10 changed to rep 2, which had no plant 10.
	SN 497: 97/4779 rep 2 plant 1 changed to plant 7, its position in the list.
	SN 6039-6048: 07/0374 rep 3 changed to 07/0134 rep 3, based on the plot order on 2011-06-16.
	SN 4261-4270: values were one column to the left; they were put back. Spiralling whitefly is lost (NA).
	SN 4161-4170: mosaic severity is a copy of the plant number (1 to 10); set to NA.
	SN 3891-3900: mosaic infection type '1' set to NA.
	Planting date (May 2010) was computed from the plant age in months on the nine dates.
	pest_incidence has the number of insects, nymphs or mites that were counted.
	MISSING: yield.
	NOT PROCESSED: number of parasitized nymphs, total nymphs and percent parasitism (computed from the nymph counts).
"

	uri <- "doi:10.25502/xzzk-0y63/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "RTB",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;pest_incidence;pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "data-on-babessi-clones-aug11_apollin-fotso.csv"]
	r <- read.csv(f, na.strings=c("", "NA"), fileEncoding="latin1")

	# plots and plants that were given the wrong number or clone
	r$Repetition[r$SN %in% 3391:3400] <- 1
	r$Repetition[r$SN == 530] <- 2
	r$Plant[r$SN == 497] <- 7
	r$Variety[r$SN %in% 6039:6048] <- "07/0134"

	# values that were entered one column to the left
	i <- r$SN %in% 4261:4270
	r$T_aripo[i] <- r$CGM[i]
	r$CGM[i] <- r$Sooty_Mould[i]
	r$Sooty_Mould[i] <- r$SWF[i]
	r$SWF[i] <- NA

	# severity is a copy of the plant number
	r$CMD_Sev[r$SN %in% 4161:4170] <- NA

	d <- data.frame(
		country = "Cameroon",
		adm1 = "Nord-Ouest",
		adm2 = "Ngo Ketunjia",
		location = "Babessi",
		# from degrees and decimal minutes, 05°58.831 and 010°32.542
		latitude = 5 + 58.831/60,
		longitude = 10 + 32.542/60,
		elevation = r$Elevation,
		geo_uncertainty = 10,
		geo_from_source = TRUE,
		trial_id = "Babessi_2010",
		field_size = r$Size / 10000,
		variety = trimws(r$Variety),
		rep = as.integer(r$Repetition),
		crop = "cassava",
		planting_date = "2010-05",
		yield_part = "roots",
		stress = "pests;disease",
		on_farm = TRUE,
		is_survey = FALSE
	)

	d$variety <- carobiner::replace_values(d$variety,
		c("achacha", "lmr", "tme 419", "tme 693", "THE 693", "TMS 693", "98/00002", "01/0037", "98/0181", "98/132", "96/0326"),
		c("Achacha", "LMR", "TME 419", "TME 693", "TME 693", "TME 693", "98/0002", "01/0034", "98/0581", "98/2132", "92/0326"))
	# numbers that were increased by one on each row
	d$variety[d$variety %in% paste0("01/0", c("099", 100:107))] <- "01/0098"
	d$treatment <- d$variety
	d$plot_id <- paste0(d$variety, "_", d$rep)

	p <- data.frame(
		plot_id = d$plot_id,
		date = as.character(as.Date(r$Date, "%m/%d/%Y")),
		plant_number = as.integer(r$Plant)
	)
	d <- unique(d)

	disease <- function(name, severity) {
		data.frame(p, disease = name, disease_severity = as.character(severity), severity_scale = "1-5")
	}
	pest <- function(name, count) {
		data.frame(p, pest_species = name, pest_incidence = as.integer(count))
	}

	mosaic <- disease("cassava mosaic", r$CMD_Sev)
	mosaic$cmd_infection_type <- carobiner::replace_values(trimws(r$CMD_Inf),
		c("h", "c", "w", "1"), c("healthy", "cutting-borne", "whitefly-borne", NA))
	mould <- disease("sooty mould", r$Sooty_Mould)
	mould$severity_scale <- NA_character_

	adults <- pest("Bemisia tabaci", r$Adult_WF)
	adults$pest_severity <- as.character(r$WF_damage)
	adults$severity_scale <- ifelse(is.na(r$WF_damage), NA, "1-5")
	mites <- pest("Mononychellus tanajoa", r$CGM)
	mites$typhlodromalus_present <- r$T_aripo == 1
	# only absent (0) or present (1)
	spiralling <- pest("Aleurodicus dispersus", NA)
	spiralling$pest_severity <- as.character(r$SWF)
	spiralling$severity_scale <- "0-1"

	dlong <- carobiner::bindr(
		mosaic,
		disease("cassava anthracnose", r$CAD_Sev),
		disease("cassava bacterial blight", r$CBB_Sev),
		mould,
		adults,
		pest("Bemisia tabaci normal nymphs", r$NN_WF),
		pest("Bemisia tabaci yellow parasitized nymphs", r$YN_WF),
		pest("Bemisia tabaci black parasitized nymphs", r$BN_WF),
		mites,
		spiralling
	)
	i <- is.na(dlong$disease_severity) & is.na(dlong$cmd_infection_type) & is.na(dlong$pest_incidence) &
		is.na(dlong$pest_severity) & is.na(dlong$typhlodromalus_present)
	dlong <- dlong[!i, ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
