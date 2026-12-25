# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_practice: coffee farm management system ("conventional", "organic", "sustainable")
# shade_cover: mean canopy shade cover over the plot in 2017 (%)
# shade_tree_species: species of the central shade tree of the plot
# shade_tree_richness: number of shade tree species in the plot (count)
# shade_tree_dbh_sum: sum of the diameter at breast height of the shade trees in the plot (m)
# shade_tree_basal_area: sum of the trunk basal area of the shade trees in the plot (m2)
# farm_tree_richness: number of tree species recorded on the whole farm (count)
# coffee_age: mean age of the coffee plants in the plot (years)
# temp_range: diurnal temperature range (06:00-18:00) on 9-10 July 2017 (deg C)
# fruiting_branches: number of fruit-bearing branches per coffee plant in 2017 (count)
# fruiting_nodes: mean number of fruiting nodes per fruiting branch in 2017 (count)
# dead_branches: number of branches that died after the 2017 harvest, per coffee plant (count)
# pest_trap_count: coffee berry borers caught per plot in 6 days in April 2018 (count)
# berry_damage_score: sum of the coffee berry borer damage scores of 100 berries collected in October 2018
# berry_infested_pct: % of the 100 berries collected in October 2018 with a borer inside
# berry_weight_100: weight of 100 coffee berries (g)
# plant_id: identifier of the sampled coffee plant (or central shade tree) within the plot
# fruits_sampled: number of mature coffee fruits inspected on the plant

carob_script <- function(path) {

"
Raw data: Bagny Beilhe et al 2020: \"Pest-regulating networks of the coffee berry borer (Hypothenemus hampei) in agroforestry systems. Crop Protection, 131 : 10 p.\"

Données collectées à La Dalia, Nicaragua, de 2017 à 2018. Données issues de 3 systèmes agroforestiers à base de caféiers avec des niveaux de diversification végétale différents et trois types de pratiques (conventionnelles, durables et organiques). Dans chaque ferme 20 parcelles ont été suivies. Données collectées durant une année et demi pour suivre la dynamique des fruits scolytés dans les parcelles, les fourmis arboricoles, l'évolution de la température, de l'ombrage, du rendement et des dégâts associés aux scolytes dans les parcelles.
"

issues <- "
	berry_infested_pct (68-89%) is an order of magnitude higher than the October 2018
	infestation computed from the fruits inspected on the plants (median 2.5%); the
	100 berries scored for damage may have been collected in another way.
	The scale underlying berry_damage_score is not documented, so severity_scale is not set.
	antarbre.xlsx has, for each plot and date, one extra row with plant_id equal to the
	plot number; it is probably the central shade tree, but this is not documented.
"

notes <- "
	Missing: yield, yield_part, yield_moisture, irrigated, planting_date, harvest_date,
	Missing: N_fertilizer, P_fertilizer, K_fertilizer. No yield is reported in any of the
	files; fruiting_branches, fruiting_nodes and dead_branches are the only yield components.
	Coffee agroforestry survey of the coffee berry borer and of arboreal ants, 49 plots on
	3 farms (one per management system) at El Tuma - La Dalia, Matagalpa, Nicaragua
	(2017-2018; Bagny Beilhe et al. 2020). Each plot is a circle with a 7 m radius.
	Nicaglobale.xlsx has 196 rows: each of the 49 plots occurs 4 times because the two
	April 2018 and the two October 2018 fruit records of a plot were crossed. Only the 8
	fruit columns differ between the 4 rows, and for every plot one of the two variants
	equals the sum of the plant records of brocaarbre.csv exactly, so nothing is lost by
	keeping one row per plot and taking the fruit counts from brocaarbre.csv.
	Plot coordinates were given as UTM zone 16N (X, Z) and converted to longitude/latitude
	with terra (EPSG:32616 to EPSG:4326) outside of this script.
	Three plant x date records occur twice in antarbre.xlsx, with different species; their
	abundances were added. Three ant columns (Azteca sp, Pachycondyla sp, Pheidole sp) occur
	twice as well and were added too. Ant names, including misspellings such as
	'Cyphomrmex sp', are as recorded. Zero counts are kept, so long has a row for each of
	the 79 ant taxa for each of the 700 plant x date samples.
	Not processed: Nicaglobale.xlsx aggregated and derived columns (the 8 ant species also
	in antarbre.xlsx, their presence/absence, Simpglob2/3, shanglob2/3, shan_tree, sumanta,
	cutab, cutoc, ratio_ant, ratio_ant2, Broca1, Broca2, Infestavril, Infestoctobre,
	fruit_nCBBApril, fruit_nCBBOct, shadeclass, Farm_id2, tree_id2, temp_se, temp_se.1).
	Not processed: DBH, treesurface and richesp of Nicaglobale.xlsx; they refer to a larger
	area than the 7 m radius plot (always >= DBH1, treesurface1 and rstree1), which is not
	documented.
"

	uri <- "doi:10.18167/DVN1/QVTOBA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; CATIE",
		publication = "doi:10.1016/j.cropro.2019.105036",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence;pest_trap_count;berry_infested_pct;insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	## plot level: environment, shade trees and the October 2018 berry sample
	f1 <- ff[basename(ff) == "Nicaglobale.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Nicaglobale", na=c("", "NA"))
	u1 <- r1[!duplicated(r1$plot_id), ]

	# X and Z of Nicaglobale.xlsx (UTM zone 16N) projected to lon/lat with
	# terra::project(terra::vect(cbind(X, Z), crs="EPSG:32616"), "EPSG:4326")
	geo <- data.frame(
		plot_id = c("113", "114", "115", "121", "124", "125", "131", "132", "133", "211",
			"212", "213", "214", "215", "221", "222", "223", "224", "225", "231",
			"232", "233", "234", "235", "241", "242", "243", "244", "245", "311",
			"312", "313", "314", "315", "321", "322", "323", "324", "325", "331",
			"332", "333", "334", "335", "341", "342", "343", "344", "345"),
		longitude = c(-85.61655, -85.61704, -85.61681, -85.61609, -85.61666, -85.61630,
			-85.61644, -85.61632, -85.61617, -85.71452, -85.71455, -85.71494, -85.71475,
			-85.71456, -85.71494, -85.71481, -85.71447, -85.71475, -85.71463, -85.71447,
			-85.71475, -85.71498, -85.71504, -85.71445, -85.71435, -85.71488, -85.71461,
			-85.71482, -85.71462, -85.67955, -85.67914, -85.67958, -85.67895, -85.67833,
			-85.67932, -85.67950, -85.67913, -85.67909, -85.67897, -85.67931, -85.67973,
			-85.67937, -85.67906, -85.67874, -85.67843, -85.67872, -85.67925, -85.67919,
			-85.67944),
		latitude = c(13.08786, 13.08748, 13.08748, 13.08784, 13.08808, 13.08793, 13.08759,
			13.08770, 13.08793, 13.03700, 13.03712, 13.03690, 13.03675, 13.03801, 13.03711,
			13.03725, 13.03769, 13.03754, 13.03763, 13.03691, 13.03700, 13.03723, 13.03748,
			13.03792, 13.03702, 13.03735, 13.03685, 13.03781, 13.03789, 13.02685, 13.02680,
			13.02607, 13.02687, 13.02695, 13.02690, 13.02671, 13.02659, 13.02660, 13.02601,
			13.02661, 13.02634, 13.02628, 13.02639, 13.02696, 13.02694, 13.02658, 13.02617,
			13.02597, 13.02637)
	)

	# the plots are circles with a 7 m radius; the authors used density/153 plants per m2
	area <- pi * 7^2

	d1 <- data.frame(
		plot_id = as.character(u1$plot_id),
		# one farm per management system
		trial_id = tolower(u1$farm_id),
		farm_practice = tolower(u1$farm_id),
		plot_area = round(area, 1),
		plant_density = round(as.numeric(u1$density) / 153 * 10000),
		tree_density = round(as.numeric(u1$nbtree1) / area * 10000),
		shade_cover = as.numeric(u1$shade),
		shade_tree_species = gsub("_", " ", u1$tree_id),
		shade_tree_richness = as.integer(u1$rstree1),
		shade_tree_dbh_sum = round(as.numeric(u1$DBH1), 3),
		shade_tree_basal_area = round(as.numeric(u1$treesurface1), 3),
		farm_tree_richness = as.integer(u1$FarmRS),
		coffee_age = as.numeric(u1$age),
		tmin = round(as.numeric(u1$temp_min), 2),
		tmax = round(as.numeric(u1$temp_max), 2),
		temp_range = as.numeric(u1$Ampli),
		fruiting_branches = as.integer(u1$n_rmfruct17),
		fruiting_nodes = round(as.numeric(u1$n_ndfruct17), 2),
		dead_branches = as.integer(u1$n_rmmort17),
		pest_trap_count = round(as.numeric(u1$Broca), 2),
		berry_damage_score = as.numeric(u1$damage),
		berry_infested_pct = as.numeric(u1$presence),
		berry_weight_100 = as.numeric(u1$weight)
	)

	d <- merge(d1, geo, by="plot_id")
	stopifnot(nrow(d) == nrow(d1))
	d$record_id <- seq_len(nrow(d))
	d$country <- "Nicaragua"
	d$adm1 <- "Matagalpa"
	d$location <- "El Tuma - La Dalia"
	d$geo_from_source <- TRUE
	d$crop <- "coffee"
	d$pest_species <- "Hypothenemus hampei"
	d$stress <- "pests"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# the sampling rounds are recorded as a month name followed by a two-digit year
	dates <- c(May17="2017-05", September17="2017-09", January18="2018-01",
		April18="2018-04", October18="2018-10")

	## plant level: mature fruits inspected for the coffee berry borer
	f2 <- ff[basename(ff) == "brocaarbre.csv"]
	r2 <- read.csv(f2, sep=";")
	stopifnot(all(as.character(r2$plot_id) %in% d$plot_id))

	d2 <- data.frame(
		plot_id = as.character(r2$plot_id),
		plant_id = r2$plant_id,
		date = unname(dates[r2$date]),
		pest_incidence = as.integer(r2$fruit_CBB),
		fruits_sampled = as.integer(r2$fruit_nb)
	)

	## plant level: ants collected on the coffee plants and on the central tree
	f3 <- ff[basename(ff) == "antarbre.xlsx"]
	r3 <- carobiner::read.excel(f3, sheet="antarbre")
	spp <- r3[, !(names(r3) %in% c("plant_id", "date", "plant_id2", "farm_id", "plot_id"))]
	# read.excel appends "...<column number>" to the duplicated ant column names
	names(spp) <- gsub("\\.\\.\\.[0-9]+$", "", names(spp))
	# add up the duplicated plant x date rows, then the duplicated species columns
	ant <- t(rowsum(t(rowsum(as.matrix(spp), r3$plant_id2)), names(spp)))
	k3 <- r3[match(rownames(ant), r3$plant_id2), c("plant_id", "date", "plot_id")]
	stopifnot(all(as.character(k3$plot_id) %in% d$plot_id))

	d3 <- data.frame(
		plot_id = rep(as.character(k3$plot_id), ncol(ant)),
		plant_id = rep(k3$plant_id, ncol(ant)),
		date = rep(unname(dates[k3$date]), ncol(ant)),
		insect_species = rep(gsub("_", " ", colnames(ant)), each=nrow(ant)),
		insect_abundance = as.character(as.vector(ant))
	)

	long <- carobiner::bindr(d2, d3)
	long <- merge(d[, c("plot_id", "record_id", "trial_id")], long, by="plot_id")
	long$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
