# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plants_plot: number of plants in the plot
# flowers_plant: number of flowers per plant on the harvest date
# fruits_plant: number of fruits harvested per plant on the harvest date
# fruit_damage: percentage of the harvested fruits that were damaged by pests
# fruit_weight: mean weight of the harvested fruits (g/fruit)
# fruit_number: number of the measured fruit (1 to 5)
# fruit_length: length of the measured fruit (cm)
# fruit_circumference: circumference of the measured fruit (cm)
# fruit_punctures: number of insect punctures on the measured fruit

carob_script <- function(path) {

"
Effect of neem seed oil on insect pests of cucumber and squash and yield

Preliminary testing of plant extracts as insecticides in organic cultivation
"

issues <- "
	There is no plot area or plant spacing, so the harvest can't be expressed as yield (kg/ha).
	The concentration and timing of the neem seed oil sprays are not in the dataset.
	The exact location is not given; the coordinates of the IITA station at Nkolbisson are used.
	The fruit diameter is about as large as the length, so it is assumed to be the circumference, in cm.
	The insects that made the punctures are not identified (probably fruit flies, see doi:10.25502/y7q6-rn92/d).
"

notes <- "
	Missing: yield, yield_moisture, irrigated, planting_date, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	There is one record per plot; the 13 harvests per plot and the measured fruits are in the long table.
	plot_id can be used to merge with doi:10.25502/y7q6-rn92/d, fruit flies from fruits of the same plots.
	fruit_damage is NA for SN 77 and 92, which have more damaged than harvested fruits.
	fruit_weight is NA for SN 179, 186, 194 and 195 (0 to 20 g for fruits of 17 to 20 cm).
	fruit_weight is NA for SN 61 (833 g per cucumber of 12 cm).
	The 11 rows without a harvest record are left out.
	Not processed: pds_ttl_frt_g (fruit weight per plot) as there is no plot area.
"

	uri <- "doi:10.25502/amgf-wv22/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Enhancing horticultural productivity, incomes and livelihoods through integrated management of aphid pests on vegetables in sub-Saharan Africa",
		design = "4 blocks; neem seed oil or untreated, on cucumber and squash; repeated harvests",
		data_type = "experiment",
		related_to = "pest:doi_10.25502_y7q6-rn92_d",
		treatment_vars = "crop;insecticide_product",
		response_vars = "fruits_plant;fruit_weight;fruit_damage;fruit_punctures",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "yield-data_effects-of-neem-seed-oil-against-pests-and-d.csv"]
	r <- read.csv(f, fileEncoding="latin1")
	names(r)[4] <- "block"

	crop <- c("Concombre" = "cucumber", "Courgette" = "squash")[trimws(r$Culture)]
	treatment <- ifelse(grepl("^non", trimws(r$traitement)), "control", "neem seed oil")
	plot_id <- paste(crop, treatment, r$block, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		crop = crop,
		treatment = treatment,
		insecticide_used = treatment != "control",
		insecticide_product = ifelse(treatment == "control", "none", "margosa oil"),
		block_id = as.character(r$block),
		rep = r$block,
		plants_plot = r$NbrePlante
	))
	d$record_id <- 1:nrow(d)

	d$trial_id <- "1"
	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$location <- "Nkolbisson"
	d$latitude <- 3.86318
	d$longitude <- 11.46177
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "IITA station at Nkolbisson"
	d$yield_part <- "fruit"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests"

	harvest <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		date = as.character(as.Date(r$Date, "%d/%m/%Y")),
		flowers_plant = r$NbreFleur / r$NbrePlante,
		fruits_plant = r$NbreFruit / r$NbrePlante,
		fruit_damage = 100 * r$Fruit_attaq / r$NbreFruit,
		fruit_weight = r$pds_ttl_frt_g / r$NbreFruit
	)
	harvest$fruit_damage[which(r$NbreFruit == 0 | r$Fruit_attaq > r$NbreFruit)] <- NA
	harvest$fruit_weight[which(r$NbreFruit == 0)] <- NA
	# impossible for the size of the fruits
	harvest$fruit_weight[r$SN %in% c(61, 179, 186, 194, 195)] <- NA

	dd <- list(harvest[!is.na(r$NbreFruit), ])
	for (i in 1:5) {
		x <- data.frame(
			harvest[c("record_id", "date")],
			fruit_number = i,
			fruit_length = r[[paste0("L", i)]],
			fruit_circumference = r[[paste0("D", i)]],
			fruit_punctures = r[[paste0("P", i)]]
		)
		dd[[i + 1]] <- x[which(x$fruit_length > 0), ]
	}
	dd <- do.call(carobiner::bindr, dd)

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
