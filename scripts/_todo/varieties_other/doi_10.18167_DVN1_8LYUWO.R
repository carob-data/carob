# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# biomass_plant: total plant biomass mean, g/plant (BT).
# pod_weight: plant pod weight mean, g/plant (PGo).
# haulm_weight: plant haulm weight mean, g/plant (PF).
# pod100_weight: 100-pod weight mean, g (P100Go).
# pod_constriction: pod constriction score 2020 (Cons).
# pod_beak: pod beak score 2020 (Bec).

carob_script <- function(path) {

"
Genotyping and phenotyping data of 250 individuals of the Fleur11 x IpaCor AB-QTL population phenotyped during three consecutive years (2020, 2021 and 2022) at Nioro research Station, Senegal

This dataset relates to the paper \"Mapping QTLs for early leafspot resistance and yield component traits using an interspecific AB-QTL population in peanut\" published in 2024 in Frontiers in Plant Science. It gathers three years of phenotyping data collected during the rainy season (July-October) 2020, 2021, and 2022, including traits such as leafspot and yield components-related traits, as well as genotyping data for 2329 SNPs. The data is in a .csv file, with a format that fits the r/qtl package
"

	issues <- "
	No plot area or plant density, so no yield in kg/ha. Fertilizer rates not reported.
	Exact planting/harvest days not stated; only rainy-season months used.
	AUDPC 164-268 exceeds terminag max 150 (kept as reported; scale not stated in readme).
	Plant height measured in 2021 only. Publication DOI for Frontiers 2024 paper not in metadata.
	"

	notes <- "
	Genotype means from Data_Genotype_Phenotype_Gomis_et_al_2024.csv (r/qtl: row 1 chromosome, row 2 cM). One row per genotype x year.
	Crop is groundnut (Arachis AB-QTL population; title says peanut). Country Senegal; location Nioro research station.
	Pod, haulm, and biomass are g/plant means (no plot area/density), so yield kg/ha is not computed.
	100-seed weight (g) converted to seed_weight (g/1000 seeds). Pod length/width mm -> cm.
	Rainy season July-October encoded as planting_date YYYY-07 and harvest_date YYYY-10.
	Not processed: SNP genotype columns. D1F (days to first flower). Chromosome and cM header rows.
	"

	uri <- "doi:10.18167/DVN1/8LYUWO"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "flowering_days;plant_height;seed_weight;AUDPC;biomass_plant;pod_weight;haulm_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data_Genotype_Phenotype_Gomis_et_al_2024.csv"]
	hdr <- names(read.csv(f, sep = ";", nrows = 0, check.names = FALSE))
	hdr <- trimws(hdr)
	use <- c("Genotype",
		"D50F_2022", "AUDPC_2022", "BT_2022", "PGo_2022", "PF_2022", "P100Go_2022", "P100Gr_2022",
		"D50F_2021", "AUDPC_2021", "HP_2021", "BT_2021", "PGo_2021", "PF_2021", "P100Go_2021", "P100Gr_2021",
		"D50F_2020", "AUDPC_2020", "BT_2020", "PF_2020", "PGo_2020", "P100Go_2020", "P100Gr_2020",
		"LGo_2020", "lGo_2020", "Cons_2020", "Bec_2020")
	cc <- rep("NULL", length(hdr))
	cc[hdr %in% use] <- "character"
	r <- read.csv(f, sep = ";", na.strings = c("", "-", "NA"), check.names = FALSE, colClasses = cc)
	names(r) <- trimws(names(r))

	# Rows 1-2 are chromosome and cM; remaining rows are genotypes.
	i <- seq_len(nrow(r)) > 2 & !is.na(r$Genotype) & trimws(r$Genotype) != ""

	num <- function(x) as.numeric(gsub(",", ".", as.character(x), fixed = TRUE))

	one_year <- function(yr) {
		suf <- paste0("_", yr)
		out <- data.frame(
			variety = r$Genotype[i],
			trial_id = paste("Nioro", yr),
			# rainy season (July-October) per abstract
			planting_date = paste0(yr, "-07"),
			harvest_date = paste0(yr, "-10"),
			flowering_days = num(r[[paste0("D50F", suf)]][i]),
			AUDPC = num(r[[paste0("AUDPC", suf)]][i]),
			biomass_plant = num(r[[paste0("BT", suf)]][i]),
			pod_weight = num(r[[paste0("PGo", suf)]][i]),
			haulm_weight = num(r[[paste0("PF", suf)]][i]),
			pod100_weight = num(r[[paste0("P100Go", suf)]][i]),
			# P100Gr is g/100 seeds -> g/1000 seeds
			seed_weight = num(r[[paste0("P100Gr", suf)]][i]) * 10,
			plant_height = NA_real_,
			pod_length = NA_real_,
			pod_width = NA_real_,
			pod_constriction = NA_real_,
			pod_beak = NA_real_
		)
		if (yr == 2021) out$plant_height <- num(r$HP_2021[i])
		if (yr == 2020) {
			# readme: LGo and lGo in mm -> cm
			out$pod_length <- num(r$LGo_2020[i]) / 10
			out$pod_width <- num(r$lGo_2020[i]) / 10
			out$pod_constriction <- num(r$Cons_2020[i])
			out$pod_beak <- num(r$Bec_2020[i])
		}
		out
	}

	d <- rbind(one_year(2020), one_year(2021), one_year(2022))
	d$crop <- "groundnut"
	d$treatment <- d$variety
	# Readme: lines from Fleur11 x (A. ipaensis x A. correntina)4x.
	d$variety_pedigree <- "Fleur11 x (A. ipaensis x A. correntina)4x"
	d$variety_type <- "AB-QTL"
	d$variety_traits <- "interspecific; early leaf spot phenotyping"
	d$country <- "Senegal"
	d$location <- "Nioro"
	# Nioro du Rip research station
	d$latitude <- 13.750
	d$longitude <- -15.783
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "Google Maps (Nioro du Rip research station)"
	d$irrigated <- FALSE
	d$disease <- "early leaf spot"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
