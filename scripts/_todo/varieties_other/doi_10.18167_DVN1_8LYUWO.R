# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# first_flower_days: days from sowing to the appearance of the first flower (flowering_days is for 50% flowering)
# pod_weight: average weight of a pod (with seeds), g
# pod_constriction: pod constriction score; higher is more pronounced (scale not described; values are 1-9)
# pod_beak: pod beak score; higher is more pronounced (scale not described; values are 3-8)

carob_script <- function(path) {

"
Genotyping and phenotyping data of 250 individuals of the Fleur11 x IpaCor AB-QTL population phenotyped during three consecutive years (2020, 2021 and 2022) at Nioro research Station, Senegal

This dataset relates to the paper \"Mapping QTLs for early leafspot resistance and yield component traits using an interspecific AB-QTL population in peanut\" published in 2024 in Frontiers in Plant Science. It gathers three years of phenotyping data collected during the rainy season (July-October) 2020, 2021, and 2022, including traits such as leafspot and yield components-related traits, as well as genotyping data for 2329 SNPs. The data is in a .csv file, with a format that fits the r/qtl package
"

issues <- "
	Yield is estimated from the weight per plant and the planting density; a full stand is assumed.
	AUDPC (164-268) is based on a 0-9 score, not on a fraction, and is thus above the terminag maximum.
	The scales of the pod constriction and pod beak scores are not described.
"

notes <- "
	There is one record for each line and year (means of three replicates). Lines that were not grown in a year are left out.
	The paper reports a spacing of 0.5 x 0.3 m (66667 plants/ha); used to compute yield (pods), fwy_total and fwy_residue.
	Plants were dried at ambient temperature for a month (paper), so the weights are fresh weight.
	The exact planting and harvest dates are not reported; the season was July to October.
	Coordinates of the research station are from the paper.
	MISSING: yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer
	NOT PROCESSED
	2329 SNP markers (with their chromosome and position in the first two rows).
	The two check varieties and the parent (Fleur11) that are mentioned in the paper are not in the data.
"

	uri <- "doi:10.18167/DVN1/8LYUWO"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD;ISRA",
		publication = "doi:10.3389/fpls.2024.1488166",
		project = "Peanut Innovation Lab",
		design = "alpha lattice, three replicates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_total;fwy_residue;first_flower_days;flowering_days;AUDPC;plant_height;seed_weight;pod_weight;pod_length;pod_width;pod_constriction;pod_beak",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "Data_Genotype_Phenotype_Gomis_et_al_2024.csv"]

	r <- read.csv(f, sep=";", dec=",", na.strings=c("", "-", "NA"))
	# the first two rows have the chromosome and the position of the markers
	r <- r[!is.na(r$Genotype), ]

	# plants/ha, with 0.5 m between rows and 0.3 m between plants (paper)
	dens <- 10000 / (0.5 * 0.3)

	d20 <- data.frame(
		planting_date = "2020-07",
		harvest_date = "2020-10",
		variety = r$Genotype,
		first_flower_days = r$D1F_2020,
		flowering_days = r$D50F_2020,
		AUDPC = r$AUDPC_2020,
		# g/plant to kg/ha
		yield = r$PGo_2020 * dens / 1000,
		fwy_total = r$BT_2020 * dens / 1000,
		fwy_residue = r$PF_2020 * dens / 1000,
		# weight of 100 pods
		pod_weight = r$P100Go_2020 / 100,
		# from 100 to 1000 seeds
		seed_weight = r$P100Gr_2020 * 10,
		# mm to cm
		pod_length = r$LGo_2020 / 10,
		pod_width = r$lGo_2020 / 10,
		pod_constriction = r$Cons_2020,
		pod_beak = r$Bec_2020
	)

	d21 <- data.frame(
		planting_date = "2021-07",
		harvest_date = "2021-10",
		variety = r$Genotype,
		first_flower_days = r$D1F_2021,
		flowering_days = r$D50F_2021,
		AUDPC = r$AUDPC_2021,
		yield = r$PGo_2021 * dens / 1000,
		fwy_total = r$BT_2021 * dens / 1000,
		fwy_residue = r$PF_2021 * dens / 1000,
		pod_weight = r$P100Go_2021 / 100,
		seed_weight = r$P100Gr_2021 * 10,
		plant_height = r$HP_2021
	)

	d22 <- data.frame(
		planting_date = "2022-07",
		harvest_date = "2022-10",
		variety = r$Genotype,
		first_flower_days = r$D1F_2022,
		flowering_days = r$D50F_2022,
		AUDPC = r$AUDPC_2022,
		yield = r$PGo_2022 * dens / 1000,
		fwy_total = r$BT_2022 * dens / 1000,
		fwy_residue = r$PF_2022 * dens / 1000,
		pod_weight = r$P100Go_2022 / 100,
		seed_weight = r$P100Gr_2022 * 10
	)

	d <- carobiner::bindr(d20, d21, d22)
	# lines that were not grown in a year have no data at all
	d <- d[!(is.na(d$AUDPC) & is.na(d$yield)), ]

	d$trial_id <- paste0("Nioro_", substr(d$planting_date, 1, 4))
	d$treatment <- d$variety
	d$crop <- "groundnut"
	d$yield_part <- "pod"
	d$yield_isfresh <- TRUE
	d$variety_population <- "Fleur11 x IpaCor AB-QTL"
	# the lines were made with one or two backcrosses to Fleur11
	bc1 <- grepl("^BC1", d$variety)
	d$variety_type <- ifelse(bc1, "BC1F4", "BC2F3")
	d$variety_pedigree <- ifelse(bc1, "Fleur11*2 / (A. ipaensis x A. correntina)4x", "Fleur11*3 / (A. ipaensis x A. correntina)4x")

	d$row_spacing <- 50
	d$plant_spacing <- 30
	d$seed_density <- dens

	d$disease <- "early leaf spot"
	d$stress <- "disease"

	d$country <- "Senegal"
	d$adm1 <- "Kaolack"
	d$adm2 <- "Nioro du Rip"
	d$location <- "Nioro du Rip"
	# paper: 13 45' N, 15 47' W
	d$latitude <- 13.75
	d$longitude <- -15.7833
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 2000

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# rainy season trials
	d$irrigated <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
