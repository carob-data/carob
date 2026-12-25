# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_cycle: banana crop cycle number
# total_leaves: total number of functional leaves per plant (TNL)
# leaf_emission_rate: leaf emission rate, leaves/week (LER)
# yls: youngest leaf spotted with stage 6 symptoms, leaf rank (YLS)
# sev_yls: Gauhl severity score (1-6) on the youngest leaf spotted (Sev_YLS)
# sexual_latent_period: estimated sexual latent period, days (SexLP)
# insl: index of non-spotted leaves without stage 6 symptoms, % (INSL)
# ylst: youngest leaf with visible streaks (stage 2), leaf rank (Ylst)
# sev_ylst: severity score on Ylst (Sev_Ylst)
# incubation_period: estimated incubation period, days (IP)
# instl: index of leaves without visible streaks (stage 2), % (InstL)
# ylmst: youngest leaf with mature streaks (stage 3), leaf rank (Ylmst)
# sev_ylmst: severity score on Ylmst (Sev_YmstL)
# asexual_latent_period: estimated asexual latent period, days (AsexLP)
# inmstl: index of leaves without mature streaks (stage 3), % (InstmL)
# leaf_rank: rank of the leaf that the sampled fragment was cut from
# fragment_id: leaf fragment identifier (ID_fragment)
# lesion_id: lesion identifier on the fragment (ID_lesion)
# lesion_length: lesion length, mm
# lesion_width: lesion width, mm
# lesion_area: lesion area, mm2
# conidiophore_count: counted stomata with mature conidiophores per lesion
# conidiophore_density: mature conidiophore density, stomata/cm2
# necrosis_id: necrosis identifier on the fragment (ID_necrosis)
# necrosis_length: necrosis length, mm
# necrosis_width: necrosis width, mm
# necrosis_area: necrosis area, mm2
# perithecia_count: perithecia count per necrosis
# perithecia_density: perithecia density, perithecia/cm2

## NEW VALUES
# growth_stage: P, R, C (plant status codes that the source does not define)
# pathogen: Pseudocercospora fijiensis (in the disease vocabulary, not in the pathogen vocabulary)

carob_script <- function(path) {

"
Field observations of eleven banana genotypes used to estimate their resistance levels to Pseudocercospora fijiensis in Guadeloupe (2021-2022)

This dataset contains field observations of eleven banana genotypes conducted in 2021 and 2022 at the CIRAD experimental station in Neufchâteau, Guadeloupe (details of the experimental design are provided in the associated publication). These observations were used to estimate different quantitative resistance components of banana to Pseudocercospora fijiensis infectious cycle.
"

issues <- "
	The title says eleven genotypes in 2021-2022, but the data have 19 genotypes and dates from 2017 to 2023.
	Plant status codes P, R and C are not defined by the source; V, F and Mort are.
	The field name is missing for 65 observations of Cavendish and Plantain in 2018.
	The grid coordinate is the planting position; mother plant and follower (Cycle) can share it on one date.
"

notes <- "
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Field screening of banana genotypes for resistance to black leaf streak at the CIRAD Neufchateau station (Jolivet et al. 2025).
	Field is a plot of the station and is used as site and trial_id; the station coordinates are used for all of them.
	Plant-level constants are in d, the repeated disease, lesion and necrosis measurements are in long by date.
	The global Gauhl severity index was recorded as a fraction of 1 in 2017-2018 and as a percentage from 2020 on
	(0.01515 = 1/66 against 1.51515 = 100/66). The early values were multiplied by 100, so all are percentages.
	Plants observed from 2020 on are identified by their grid coordinate in the field; for the earlier observations
	the genotype, observation period and replicate number are used, and for leaf fragments the fragment number.
	Records in long are keyed by plot, date and crop cycle; the observations before 2019 are monthly (yyyy-mm).
	Of the 447 lesions, 100 are in the file twice, once without the conidiophore count; the incomplete copy is dropped.
	'non' (no leaf with that symptom) and 'pas de PJFN/L/M' (latent period not computable) are read as missing.
	The sampled leaf rank is in YLS+1 for the necrosis (perithecia) rows and in YLmstL+1 for the lesion rows.
	Not processed: Observer (person name), add_obs (free-text notes), MLR (marked leaf rank, used to derive LER).
	Not processed: Period_nb 'REF' on 60 reference observations of 938, Poyo and CAV (not a period number).
	Not processed: df_field_dictionary.csv and README.txt (documentation).
"

	uri <- "doi:10.18167/DVN1/G0ZX4E"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; IT2",
		publication = "doi:10.1111/ppa.70062",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;yls;ylst;ylmst;insl;instl;inmstl;incubation_period;sexual_latent_period;asexual_latent_period",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "df_field.csv"]
	# "non" is "no leaf with this symptom", "pas de PJF*" is "latent period not
	# computable", "REF" is a reference observation and not a period number
	r <- read.csv(f, check.names=FALSE, na.strings=c("", "NA", "non", "Non",
			"pas de PJFN", "pas de PJFL", "pas de PJFM", "Pas de PJFN", "REF"))
	names(r) <- trimws(names(r))

	# some Field and State values end in a non-breaking space
	site <- trimws(gsub("\u00a0", "", r$Field))
	site[is.na(site)] <- "unknown"
	stage <- toupper(trimws(gsub("\u00a0", "", r$State)))
	variety <- r$Genotype
	vtype <- r[["Type Genotype"]]

	# 154 of the dates have a two-digit year
	dt <- ifelse(nchar(r$Date) == 8,
		as.character(as.Date(r$Date, "%d/%m/%y")),
		as.character(as.Date(r$Date, "%d/%m/%Y"))
	)

	# Plants observed from 2020 on have a grid coordinate in the field. The earlier
	# ones only have a replicate number within an observation period, and the leaf
	# fragments a fragment number. Rep restarts at 1 in each block of replicates,
	# which keeps the two 2018 Cavendish blocks of the same date apart.
	blk <- ave(r$Rep, paste(site, variety, dt), FUN=function(i) cumsum(i %in% 1))
	plot_id <- ifelse(!is.na(r$Coordinates),
		paste(site, r$Coordinates, sep="_"),
		ifelse(!is.na(r$Rep),
			paste0(site, "_", variety, "_p", r$Period_nb, "b", blk, "_rep", r$Rep),
			paste0(site, "_", variety, "_", dt, "_frag", r$ID_fragment)
		)
	)

	# the global Gauhl severity index was a fraction of 1 before 2019 and a
	# percentage from 2020 on; make all of them percentages
	sev <- r$Gaulh
	early <- as.integer(substr(dt, 1, 4)) < 2019
	sev[early] <- 100 * sev[early]
	# the observations before 2019 are monthly and all dated the first of the month
	dt[early] <- substr(dt[early], 1, 7)

	# 100 of the 447 lesions are in the file twice, once without the conidiophore
	# count; drop the incomplete copy
	lkey <- paste(plot_id, dt, r$ID_fragment, r$ID_lesion)
	dups <- !is.na(r$ID_lesion) & is.na(r$nb_conidio_lesion) & (lkey %in% lkey[!is.na(r$nb_conidio_lesion)])

	k <- which(!dups)
	up <- k[!duplicated(plot_id[k])]
	d <- data.frame(
		record_id = seq_along(up),
		trial_id = site[up],
		site = site[up],
		plot_id = plot_id[up],
		country = "Guadeloupe",
		adm1 = "Basse-Terre",
		adm2 = "Capesterre-Belle-Eau",
		location = "Neufchateau",
		latitude = 16.0808,
		longitude = -61.6029,
		geo_uncertainty = 1000,
		geo_source = "Mapcarta (CIRAD Station de Neufchateau)",
		geo_from_source = FALSE,
		crop = ifelse(vtype[up] == "Plantain", "plantain", "banana"),
		variety = variety[up],
		variety_type = unname(c(Cavendish="cavendish", Hybride="hybrid", Parent="parent",
			ParentAmeliore="improved parent", Plantain="plantain")[vtype[up]]),
		treatment = variety[up],
		stress = "disease",
		disease = "black leaf streak",
		pathogen = "Pseudocercospora fijiensis",
		severity_scale = "0-100",
		on_farm = FALSE,
		is_survey = FALSE,
		intercropped = FALSE
	)
	# the Cavendish genotypes (CAV and Poyo) are the susceptible controls
	d$variety_traits <- ifelse(d$variety_type == "cavendish", "susceptible control", NA)

	long <- data.frame(
		record_id = match(plot_id, d$plot_id),
		trial_id = site,
		plot_id = plot_id,
		date = dt,
		order = as.integer(r$Period_nb),
		crop_cycle = as.integer(r$Cycle),
		rep = as.integer(r$Rep),
		growth_stage = unname(c(V="vegetative", F="flowering", MORT="dead", P="P", R="R", C="C")[stage]),
		disease_severity = as.character(round(sev, 2)),
		total_leaves = as.integer(r$TNL),
		leaf_emission_rate = r$LER,
		yls = r$YLS,
		sev_yls = r$Sev_YLS,
		sexual_latent_period = r$SexLP,
		insl = r$INSL,
		ylst = r$Ylst,
		sev_ylst = r$Sev_Ylst,
		incubation_period = r$IP,
		instl = r$InstL,
		ylmst = r$Ylmst,
		sev_ylmst = r$Sev_YmstL,
		asexual_latent_period = r$AsexLP,
		inmstl = r$InstmL,
		leaf_rank = ifelse(is.na(r[["YLmstL+1"]]), r[["YLS+1"]], r[["YLmstL+1"]]),
		fragment_id = as.character(r$ID_fragment),
		lesion_id = as.character(r$ID_lesion),
		lesion_length = r$lesion_length,
		lesion_width = r$lesion_width,
		lesion_area = r$surface_lesion,
		conidiophore_count = as.integer(r$nb_conidio_lesion),
		conidiophore_density = r$conidio_lesion,
		necrosis_id = as.character(r$ID_necrosis),
		necrosis_length = r$necrosis_length,
		necrosis_width = r$necrosis_width,
		necrosis_area = r$surface_necrosis,
		perithecia_count = as.integer(r$nb_perithecia_necrosis),
		perithecia_density = r$perithecia_necrosis
	)

	meas <- c("disease_severity", "total_leaves", "leaf_emission_rate", "yls", "sev_yls",
		"sexual_latent_period", "insl", "ylst", "sev_ylst", "incubation_period", "instl",
		"ylmst", "sev_ylmst", "asexual_latent_period", "inmstl", "lesion_length",
		"lesion_width", "lesion_area", "conidiophore_count", "conidiophore_density",
		"necrosis_length", "necrosis_width", "necrosis_area", "perithecia_count",
		"perithecia_density")
	# 83 rows give only the status of the plant; they are kept for the plant's fate
	long <- long[!dups & (rowSums(!is.na(long[, meas])) > 0 | !is.na(long$growth_stage)), ]
	rownames(long) <- NULL

	stopifnot(!anyDuplicated(d$plot_id), !any(is.na(long$record_id)))

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
