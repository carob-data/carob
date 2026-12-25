# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pod_weight: average weight of a pod (g)
# damaged_pod_share: damaged pods (% of the harvested pods)

carob_script <- function(path) {

"
Okra adaptation and yield stability of various germplasms under diversed agroecologies

IPM of aphid pests of vegetables
"

issues <- "
	Second season: maturity (DayCoMat) seems to be in days after anthesis, not after sowing; the codebook does not say.
	The number of pods per plant does not match the thesis, and it is not clear how it was computed.
	Maroua: thesis has 10 deg 53.800 min N, 14 deg 24.572 min E, about 40 km from Meskine; read as decimal degrees.
"

notes <- "
	Okra trials with 12 entries and 3 reps at Buea, Evodoula, Foumbot (two seasons) and Maroua (second season), Cameroon, 2014.
	Design, coordinates, elevation, units and local variety names are from section II of the thesis of Abang (2018).
	Local varieties: Gombo paysan (Buea), Bangourain (Foumbot), Kirikou (Evodoula; Kiriko in the data), Bosco Djo (Maroua; Local in the data).
	maturity_days: first season as reported; second season Anthesis + DayCoMat. A DayCoMat of 0 was considered missing.
	The first-season means of DayCoMat match the thesis (Buea, Evodoula, Foumbot).
	pod_weight: AvPodWt is weight per harvest, not per pod. First season: TotWt / TotPod, which matches the thesis.
	pod_weight second season: weight (PW) divided by number of pods (PodPerPlt), for the harvests that have both.
	Row 142 (Foumbot, second season, VI057245) has no block; it is 3, the only block without this accession.
	The thesis says that management was as in its screening trials: ridges of 10 m x 1 m, 0.5 m apart, 10 plants 1 m apart, no pesticides.
	Merge with the insect counts of doi:10.25502/9qkm-qf24/d by trial_id, rep, and variety.
	MISSING: yield, irrigated, on_farm, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: number and total weight of pods; the harvested area, and thus yield, is not known.
	NOT PROCESSED: NoPlnts (number of plants), because plot size is not reported with the data.
	NOT PROCESSED: measurements of single plants and pods; plot means were used.
"

	uri <- "doi:10.25502/4faf-mr44/d"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CORAF",
		publication = "hdl:20.500.12177/7890",
		project = "IPM of aphid pests of vegetables",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "plant_height;stem_diameter;flowering_days;maturity_days;pod_length;pod_width;pod_weight;damaged_pod_share",
		related_to = "pest:doi_10.25502_9qkm-qf24_d",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "okra_adaptation_and_yield_stability.csv"]
	r <- read.csv(f, na.strings=c("", "NA", " "), check.names=FALSE)

	first <- r$Season == "First"
	season <- tolower(r$Season)

	variety <- r$Accession
	variety[variety == "GomboCafeier"] <- "Gombo cafeier"
	variety[variety == "GomboPaysan"] <- "Gombo paysan"
	variety[variety == "Kiriko"] <- "Kirikou"
	variety[variety == "Local"] <- "Bosco Djo"
	vtype <- rep("local variety", nrow(r))
	vtype[grepl("^VI0", variety)] <- "genebank accession"
	vtype[variety == "Gombo cafeier"] <- "commercial variety"

	# the only missing block; the accession is in block 1 and 2 of this trial
	noblock <- is.na(r$Block)
	stopifnot(sum(noblock) == 1, r$Location[noblock] == "Foumbot", variety[noblock] == "VI057245")
	r$Block[noblock] <- 3

	anthesis <- as.numeric(r$Anthesis)
	mature <- as.numeric(r$DayCoMat)
	mature[mature == 0] <- NA
	# days after anthesis in the second season
	mature <- ifelse(first, mature, anthesis + mature)

	pods <- as.matrix(r[paste0("PodPerPlt", 1:12)])
	wght <- as.matrix(r[paste0("PW", 1:12)])
	both <- !is.na(pods) & !is.na(wght) & pods > 0
	pods[!both] <- 0
	wght[!both] <- 0
	podw1 <- r$TotWt / r$TotPod
	podw2 <- rowSums(wght) / rowSums(pods)
	podw <- ifelse(first, podw1, podw2)
	podw[!is.finite(podw)] <- NA

	d <- data.frame(
		country = "Cameroon",
		location = r$Location,
		trial_id = paste(r$Location, "2014", season, sep="_"),
		season = season,
		# sowing dates are day/month/year
		planting_date = as.character(as.Date(trimws(r$SowingDate), "%d/%m/%Y")),
		rep = as.integer(r$Block),
		crop = "okra",
		variety = variety,
		variety_type = vtype,
		variety_traits = ifelse(vtype == "genebank accession", NA, "check"),
		treatment = variety,
		flowering_days = anthesis,
		maturity_days = mature,
		plant_height = as.numeric(r$AvPlntHt),
		stem_diameter = as.numeric(r$AvStemDiam),
		pod_length = as.numeric(r$AvPodL),
		pod_width = as.numeric(r$AvPodW),
		pod_weight = podw,
		damaged_pod_share = as.numeric(r[["%DamagePodPerPlt"]]),
		yield_part = "fruit",
		is_survey = FALSE
	)

	# coordinates and elevation from the thesis (section II.1.5)
	geo <- data.frame(
		location = c("Buea", "Evodoula", "Foumbot", "Maroua"),
		adm1 = c("Sud-Ouest", "Centre", "Ouest", "Extr\u00eame-Nord"),
		adm2 = c("Fako", "Leki\u00e9", "Noun", "Diamar\u00e9"),
		site = c(NA, NA, NA, "Meskine"),
		latitude = c(4.18755, 4.11132, 5.48172, 10.538),
		longitude = c(9.31415, 11.18713, 10.59232, 14.24572),
		elevation = c(480, 572, 1022, 459),
		geo_uncertainty = c(500, 500, 500, 2000),
		geo_from_source = TRUE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	stopifnot(!anyDuplicated(d[c("trial_id", "rep", "variety")]))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
