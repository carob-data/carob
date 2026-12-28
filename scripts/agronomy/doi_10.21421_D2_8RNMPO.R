# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data on extent of grain yield and plant growth enhancement by plant growth-promoting broad-spectrum Streptomyces sp. in Chickpea

The field trials were carried out in two consecutive post rainy seasons (2012−2013 and 2013–2014) at International Crops Research Institute for the Semi-Arid Tropics (ICRISAT), At 3 days before sowing, surface application and incorporation of 18 kg N per ha and 20 kg P per ha as diammonium phosphate (DAP) were carried out in both seasons. The field trial was laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m× 3 ridges. The five strains of Streptomyces (CAI-24, CAI-121, CAI-127, KAI-32, and KAI-90) were cultured individually on a starch casein broth (SCB) at 28 °C for 5 days. The field trial was conducted with a medium duration chickpea variety, ICCV 2, The crop was harvested manually during the two seasons, in both the 2012–13 and 2013-2014 seasons, at 30 days after sowing (DAS), the number of nodule, nodule weight, root weight, and shoot weight were noted and at 60 DAS, the plant height, number of pod, pod weight, leaf area, leaf weight, and stem weight were noted. At crop maturity, stover yield, grain yield, total dry matter (TDM), 1000-seed weight, pod weight, number of seed, and seed weight were noted in both seasons. Experiment location on Google Map
"

notes <- "
	Stover yield, grain yield, and dry matter are in t/ha (multiplied by 1000); Dry matter equals Stover yield + Grain yield.
	30 DAS nodule_plant and 60 DAS plant_height stored in long with DAP; rhizosphere soil properties averaged across 60 and 100 DAS.
	MISSING: harvest_date, yield_moisture, and irrigated not reported.
	Not processed: Response of various plant of chickpea 30 DAS, 60 DAS.xlsx: per-plant weights/counts without plant density (Nodule weight, Root weight, Shoot weight, Stem weight, Leaf area, Leaf weight, Pod number, Pod weight, Seed weight, Seed no).
	Not processed: Response of microbial biomass carbob and dehydrogenase.xlsx: Dehydrogenase activity.
	duplicate_of: all records are also in doi:10.21421/D2/VR7CIY (2012-13) and doi:10.21421/D2/LFIFZF (2013-14), that have the plot numbers, dates and management.
"

	uri <- "doi:10.21421/D2/8RNMPO"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s13165-015-0099-1",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-12-20",
		design = "RCBD",
		data_type = "on-station experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total",
		related_to = "overlaps:doi_10.21421_D2_VR7CIY;overlaps:doi_10.21421_D2_LFIFZF",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "Response of microbial biomass carbob and dehydrogenase.xlsx"]
	f2 <- ff[basename(ff) == "Response of various plant of chickpea 30 DAS, 60 DAS.xlsx"]

	r1 <- carobiner::read.excel(f1, na = "NA")
	r2 <- carobiner::read.excel(f2, na = "NA")

	### process soil data
	d1 <- data.frame(
		seed_treatment = r1$Treatment,
		rep = as.integer(r1$`Replication number`),
		planting_date = substr(r1$Year, 1, 4),
		soil_SOC = r1$OC,
		soil_N = r1$Nitrogen, # already mg/kg (ppm)
		soil_P = r1$Phosphorus,
		soil_MBC = r1$`Microbial boimassC`
	)
	agg <- aggregate(. ~ seed_treatment + rep + planting_date, d1, function(x) mean(x, na.rm = TRUE), na.action = na.pass)
	agg$soil_MBC[is.nan(agg$soil_MBC)] <- NA_real_

	### harvest-stage plot data (90 DAS)
	r2h <- r2[r2$Days == 90, ]
	d2 <- data.frame(
		record_id = seq_len(nrow(r2h)),
		seed_treatment = r2h$Treatment,
		rep = as.integer(r2h$`Replication number`),
		planting_date = substr(r2h$Year, 1, 4),
		trial_id = as.character(r2h$Year),
		# Stover yield, Grain yield, and Dry matter are in t/ha per metadata docx
		dmy_residue = r2h$`Stover yield` * 1000,
		yield = r2h$`Grain yield` * 1000,
		dmy_total = r2h$`Dry matter` * 1000,
		seed_weight = r2h$`Thousand seed weight`,
		harvest_days = 90L,
		variety = "ICCV 2",
		N_fertilizer = 18,
		P_fertilizer = 20,
		K_fertilizer = 0,
		fertilizer_type = "DAP",
		adm1 = "Telangana",
		location = "Patancheru, ICRISAT",
		country = "India",
		crop = "chickpea",
		longitude = 78.2666, # from publication
		latitude = 17.50,
		geo_from_source = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		yield_part = "seed",
		yield_isfresh = NA,
		soil_clay = 52, # from publication
		soil_sand = 26,
		soil_silt = 22
	)

	d <- merge(d2, agg, by = c("seed_treatment", "rep", "planting_date"), all.x = TRUE)

	### 30 DAS and 60 DAS growth observations in long table
	r2_30 <- r2[r2$Days == 30, ]
	l30 <- data.frame(
		seed_treatment = r2_30$Treatment,
		rep = as.integer(r2_30$`Replication number`),
		planting_date = substr(r2_30$Year, 1, 4),
		DAP = 30L,
		variable = "nodule_plant",
		value = as.numeric(r2_30$`No of nod`)
	)
	r2_60 <- r2[r2$Days == 60, ]
	l60 <- data.frame(
		seed_treatment = r2_60$Treatment,
		rep = as.integer(r2_60$`Replication number`),
		planting_date = substr(r2_60$Year, 1, 4),
		DAP = 60L,
		variable = "plant_height",
		value = as.numeric(r2_60$`Plant height`)
	)
	dlon <- rbind(l30, l60)
	dlon <- merge(d[, c("record_id", "seed_treatment", "rep", "planting_date")], dlon, by = c("seed_treatment", "rep", "planting_date"))
	dlon <- dlon[!is.na(dlon$value), c("record_id", "DAP", "variable", "value")]

	# all plots are in these datasets, with the same yields, stover and seed weight
	d$duplicate_of <- ifelse(d$trial_id == "2012/13", "doi_10.21421_D2_VR7CIY", "doi_10.21421_D2_LFIFZF")

	carobiner::write_files(path, meta, d, long = dlon, notes = notes)
}
