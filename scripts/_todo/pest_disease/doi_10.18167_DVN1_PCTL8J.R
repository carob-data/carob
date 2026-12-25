# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# topping_rate: percentage of cotton plants topped manually (%)
# yellow_cotton: percentage of harvested seed cotton classified as yellow (%)
# plants_observed: number of marked cotton plants inspected for bollworm larvae
# healthy_shed_squares: count of healthy shed flower buds (squares)
# attacked_shed_squares: count of pest-attacked shed flower buds (squares)
# healthy_shed_bolls: count of healthy shed bolls
# attacked_shed_bolls: count of pest-attacked shed bolls

carob_script <- function(path) {

"
Données brutes sur l'effet du taux d'ecimage de cotonniers sur les populations de chenilles de la capsule

The aim of the experiment was to study the effect of different pest control strategies (most of them involving plant topping) on the population of cotton bollworms, Helicoverpa armigera, Diparopsis watersi and Earias spp, in Mali. The impact of these pest control practices on the percentage of yellow cotton and cotton yield was also assessed.
"

issues <- "
	The grade of the 200 kg/ha of compound fertilizer is not given, so N, P and K cannot be computed.
	The plot numbers of the harvest sheet differ from those of the other two sheets; station, year, block and treatment are used to link them.
	No coordinates in the source. Those of the two localities are used (geo_uncertainty 5000 m).
"

notes <- "
	Missing: yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Four on-station trials, six pest control treatments in six blocks each, at Farako (2011, 2012 and 2014)
	and Finkolo (2012), Sikasso, Mali. Design, treatments and management are from ExperimentalDesign_ToppingCotton.docx.
	The treatments are an untreated control, insecticide only, and manual topping of 2, 10, 20 or 100% of the plants
	ten days after the first flower opened. The topped plots got no insecticide.
	Each plot is 15 rows of 8 m at 0.8 m between rows (96 m2); the treatments were applied to the five central rows
	and the three central rows were harvested, so yield and yellow cotton come from 3 x 8 x 0.8 = 19.2 m2.
	Larvae were counted on marked plants of the three central rows, 8 per row in 2011 and 20 per row in 2012 and 2014.
	Shed squares and bolls were collected between rows 7 and 8 and between rows 8 and 9, that is over 12.8 m2;
	the counts of the two interrows are added.
	Fertilizer is 200 kg/ha of a compound fertilizer 20 days after emergence and 50 kg/ha of urea at hilling.
	Insecticide was sprayed every 14 days from the topping date until 115 days after emergence. Rates per spray are
	cypermethrin-acetamiprid 36-8 g/ha (2011), cypermethrin-chlorpyrifos-ethyl 36-150 g/ha (2012) and
	cypermethrin-imidacloprid 3.5-50 g/ha (2014), plus two sprays of flubendiamide-spirotetramat 20-15 g/ha
	before topping in 2011. The number of sprays is not given, so insecticide_amount is not computed.
	Not processed: the plot numbers, which cannot be reconciled between the harvest sheet and the other sheets.
"

	uri <- "doi:10.18167/DVN1/PCTL8J"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIRAD;IER",
		publication = NA,
		project = NA,
		design = "RCBD; 6 treatments x 6 blocks",
		data_type = "experiment",
		treatment_vars = "topping_rate;insecticide_used",
		response_vars = "yield;yellow_cotton;pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "RawData_ToppingCotton.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="YellowCotton&CottonYield")
	r2 <- carobiner::read.excel(f, sheet="Pests")
	r3 <- carobiner::read.excel(f, sheet="Shedding")

	# Comments sheet: 1 control, 2 chemical control, 3 to 6 topping of 2, 10, 20, 100% of the plants
	topping <- unname(c("1"=0, "2"=0, "3"=2, "4"=10, "5"=20, "6"=100)[as.character(r1$Treatment)])
	chem <- r1$Treatment == 2
	prod <- rep("none", nrow(r1))
	# rates per spray are in the notes; the number of sprays is not given
	prod[chem & r1$Year == 2011] <- "cypermethrin;acetamiprid;flubendiamide;spirotetramat"
	prod[chem & r1$Year == 2012] <- "cypermethrin;chlorpyrifos"
	prod[chem & r1$Year == 2014] <- "cypermethrin;imidacloprid"

	# the localities; the stations are not georeferenced in the source
	geo <- data.frame(
		location = c("Farako", "Finkolo"),
		longitude = c(-5.4833, -5.5111),
		latitude = c(11.2167, 11.2681)
	)
	gidx <- match(as.character(r1$Station), geo$location)
	stopifnot(!any(is.na(gidx)))

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		trial_id = paste0(r1$Station, "_", as.integer(r1$Year)),
		date = as.character(as.integer(r1$Year)),
		country = "Mali",
		adm1 = "Sikasso",
		location = as.character(r1$Station),
		longitude = geo$longitude[gidx],
		latitude = geo$latitude[gidx],
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "Farako and Finkolo localities (Sikasso cercle)",
		crop = "cotton",
		variety = "STAM 59A",
		treatment = ifelse(chem, "chemical control", ifelse(topping == 0, "untreated control", paste0("topping ", topping, "%"))),
		topping_rate = topping,
		insecticide_used = chem,
		insecticide_product = prod,
		fertilizer_used = TRUE,
		fertilizer_type = "NPK;urea",
		fertilizer_amount = 250,
		fertilizer_times = 2L,
		rep = as.integer(r1$Block),
		plot_id = paste0(r1$Station, "_", as.integer(r1$Year), "_B", as.integer(r1$Block), "_T", as.integer(r1$Treatment)),
		plot_length = 8,
		plot_width = 12,
		plot_area = 96,
		row_spacing = 80,
		plant_spacing = 40,
		yield = as.numeric(r1$CottonYield_kgPerHect),
		yield_part = "bolls",
		yellow_cotton = as.numeric(r1$PercentageYellowCotton),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		intercropped = FALSE
	)

	# the plot numbers differ between the sheets, so link on station, year, block and treatment
	key <- paste(r1$Station, r1$Year, r1$Block, r1$Treatment, sep="|")
	k2 <- match(paste(r2$Station, r2$Year, r2$Block, r2$Treatment, sep="|"), key)
	k3 <- match(paste(r3$Station, r3$Year, r3$Block, r3$Treatment, sep="|"), key)
	stopifnot(!anyDuplicated(key), !any(is.na(c(k2, k3))))

	spp <- c(H_armigera="Helicoverpa armigera", D_watersi="Diparopsis watersi", Earias="Earias")
	long_pests <- do.call(rbind, lapply(names(spp), function(col) {
		data.frame(
			record_id = d$record_id[k2],
			trial_id = d$trial_id[k2],
			date = as.character(as.Date(r2$Date)),
			pest_species = unname(spp[col]),
			pest_incidence = as.integer(round(r2[[col]])),
			plants_observed = as.integer(r2$NPlantsObs)
		)
	}))

	long_shed <- data.frame(
		record_id = d$record_id[k3],
		trial_id = d$trial_id[k3],
		date = as.character(as.Date(r3$Date)),
		healthy_shed_squares = as.integer(round(r3$HealthyFlowerbud_L7_L8 + r3$HealthyFlowerbud_L8_L9)),
		attacked_shed_squares = as.integer(round(r3$AttackedFlowerbud_L7_L8 + r3$AttackedFlowerbud_L8_L9)),
		healthy_shed_bolls = as.integer(round(r3$HealthyBoll_L7_L8 + r3$HealthyBoll_L8_L9)),
		attacked_shed_bolls = as.integer(round(r3$AttackedBoll_L7_L8 + r3$AttackedBoll_L8_L9))
	)

	long <- carobiner::bindr(long_pests, long_shed)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
