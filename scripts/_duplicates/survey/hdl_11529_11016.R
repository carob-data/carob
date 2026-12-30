# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548215. All 235 records are the same; only the rounding of one ratio differs.
# 10548215 is kept because it has the coordinates of the fields; they were removed from this file.
# Nothing is lost.

## NOTES
# TAMASA Ethiopia 2015 maize crop-cut survey conducted by EIAR and CIMMYT (235 fields across
#   Oromia, Amhara, and SNNP; 3 replicated 16 m2 crop-cut quadrants per field).
# Coordinates and elevation (rounded to 4 decimals / nearest meter) come from the un-anonymized
#   source file ET_Baseline_EIAR_2015.xlsx (1-to-1 row match verified on 231/231 soil barcodes,
#   pH, and quadrant grain yields; geo_from_source = TRUE).
# Soil samples are 0-20 cm topsoil (analyzed for 81 of 235 fields; EC.S labeled "dS/m" ranges
#   17.7-207.0, clearly uS/cm like other TAMASA/ICRAF Mehlich-3 datasets, converted /1000 to mS/cm).
# Inorganic and organic fertilizer quantities are reported per plot ("Variables" sheet) and
#   converted to kg/ha using Field_area (ha); inorganic fertilizer product/nutrient breakdown
#   (N, P, K) is not reported, so only fertilizer_amount (kg/ha) is recorded.
# All 3 replicated 16 m2 crop-cut quadrants are preserved (rep = 1, 2, 3) rather than averaged.

## ISSUES
# Row 184 Quadrant 3 has an impossible DW/FW ratio of 10.52 giving yield = 89,338 kg/ha (set to NA).
# Row 137 has very high yields (21,804-27,537 kg/ha) across all 3 quadrants; likely a unit/area
#   recording error, kept as reported.
# Grain yield is air-dried subsample-adjusted ("Air dried weight of sub-sample"), moisture % not
#   explicitly stated (yield_moisture omitted).
# Five fields have "No maize in the radius" / missing quadrant yields and are dropped.

## MISSING
# N_fertilizer, P_fertilizer, K_fertilizer: only total inorganic fertilizer amount (kg/plot) is given.
# yield_moisture: air-dried grain moisture % not explicitly specified.
# planting_date: only harvest year (2015) is known.

## NOT PROCESSED
# Intermediate quadrant fresh/dry subsample weights and DW/FW ratios (used upstream to compute
#   Quadrant(1..3)-Grain yield kg/ha).

carob_script <- function(path) {

"
TAMASA Ethiopia. Yield, soil and agronomy data from farmers' maize fields collected by EIAR, 2015 season

This dataset was obtained from maize Crop cut survey conducted in 2015 by EIAR and CIMMYT. Replicated crop cuts of 16m2 in farmers fields along with addition data on nutrient use and variety, and soil sample (0-20, 20-50 cm). Note that not all soil samples have been analysed yet.
"

	uri <- "hdl:11529/11016"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT;EIAR",
		publication = NA,
		project = "TAMASA",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "survey:hdl_11529_11014;survey:hdl_11529_11013",
		carob_contributor = "Shumirai Manzvera",
		carob_date = "2024-03-19"
	)

	f <- ff[basename(ff) == "TAMASA_ET_CC_2015F.xlsx"]
	r <- carobiner::read.excel(f, sheet="Revised_data", na=c("", ".", "NA", "n/a"))

	# Coordinates & elevation from un-anonymized source file ET_Baseline_EIAR_2015.xlsx (235 rows, exact order)
	lon <- c(36.9371, 37.5518, 37.1142, 37.5109, 37.3925, 37.0306, 36.9704, 37.0257, 36.8913, 36.9239, 37.037, 36.959, 37.4376, 36.9745, 37.1293, 37.3988, 37.0305, 37.0305, 37.3906, 36.8954, 36.9369, 37.4675, 36.9246, 37.4138, 37.1192, 36.9705, 36.9481, 37.0294, 37.1239, 37.1097, 37.1158, 37.4481, 36.8971, 36.8956, 37.4673, 37.2735, 37.1238, 37.3973, 37.1185, 36.9411, 36.9298, 40.3413, 41.117, 41.4154, 41.9333, 41.7662, 41.3978, 42.0306, 41.0322, 41.117, 41.1458, 41.1208, 40.5103, 40.3863, 40.3558, 40.9817, 40.4761, 42.1085, 40.8529, 42.1206, 41.7539, 40.5596, 40.5306, 41.2068, 41.4038, 37.21, 37.3072, 37.2856, 36.7928, 37.4817, 37.2261, 36.473, 35.8393, 37.345, 36.7793, 37.2643, 37.1883, 36.4502, 36.8161, 36.8628, 35.1393, 36.3774, 36.7009, 36.9679, 36.8476, 35.8312, 36.2493, 37.3092, 36.835, 37.2616, 37.3699, 37.1907, 37.3526, 37.2487, 36.2511, 36.1514, 36.523, 35.1323, 36.9099, 36.7621, 35.5217, 35.8623, 37.0849, 37.3492, 37.2391, 37.2181, 34.6435, 35.2954, 35.0346, 36.3624, 35.3336, 34.6211, 35.0911, 35.3359, 35.2186, 36.2097, 35.3833, 34.5211, 35.5602, 34.7799, 35.2066, 34.5534, 35.128, 34.712, 34.6477, 35.6587, 35.3521, 38.699, 38.6756, 38.9139, 38.8529, 38.7249, 38.7767, 38.7586, 38.758, 38.7774, 38.7004, 38.8892, 38.6655, 38.9928, 38.6883, 38.9629, 38.8519, 34.6589, 35.3385, 34.5753, 35.6111, 35.5706, 34.7153, 35.5243, 34.9381, 35.4077, 35.533, 36.0961, 35.5888, 35.641, 35.585, 34.5182, 34.7953, 34.7973, 36.4456, 35.5779, 34.7333, 35.8037, 34.8619, 34.5783, 35.1883, 35.6154, 35.5111, 35.3186, 36.4675, 37.6852, 38.5282, 37.767, 38.2911, 37.6265, 38.0204, 38.5688, 38.4853, 37.7101, 37.8311, 37.271, 37.4528, 37.1462, 36.9913, 37.4309, 36.9988, 37.7461, 36.5406, 36.743, 36.9738, 36.5707, 37.7205, 37.4715, 36.5108, 37.7507, 36.9174, 36.9623, 37.5241, 36.5318, 37.1436, 36.6316, 36.6282, 37.4316, 37.2448, 37.571, 37.101, 37.7068, 36.6632, 37.5227, 37.1338, 36.6292, 36.9357, 36.6983, 36.5614, 36.9284, 37.3249, 37.0215, 37.0848, 37.6244, 37.2801, 36.5399, 37.3155, 36.6608, 37.3109, 37.6612, 37.0179, 37.2303, 36.6856, 37.7849, 36.9556, 37.3987, 36.7056, 36.7571, 36.8735)
	lat <- c(11.3449, 11.7724, 11.4229, 11.7334, 11.2787, 10.5718, 11.3632, 10.5472, 10.5854, 11.6599, 10.6064, 11.6209, 11.2492, 11.7248, 11.4149, 11.2683, 10.6052, 10.5786, 11.2801, 10.5897, 11.3426, 11.6683, 11.6663, 11.5303, 11.4233, 11.7227, 11.3511, 10.6009, 11.4214, 11.4249, 11.4223, 11.2521, 10.592, 10.5853, 11.6667, 11.6603, 11.4236, 11.5106, 11.4227, 11.6231, 11.3392, 8.5352, 9.2355, 9.4054, 9.3839, 9.3873, 9.3949, 9.3348, 9.1594, 9.2576, 9.2456, 9.2502, 8.8275, 8.5416, 8.53, 9.1232, 8.8515, 9.3919, 8.9788, 9.429, 9.4161, 8.3792, 8.7999, 9.282, 9.399, 8.0269, 7.9537, 7.9525, 7.7439, 8.1317, 8.0653, 8.0109, 7.1653, 7.7585, 8.306, 7.6325, 7.9974, 7.7941, 8.3424, 7.5614, 8.255, 7.4465, 7.661, 8.3035, 8.3419, 7.2959, 7.7012, 8.0452, 8.4813, 7.9071, 7.8516, 8.0353, 7.7537, 7.586, 7.3327, 7.2915, 8.0272, 8.2725, 8.4209, 7.7312, 8.0983, 7.2028, 7.7414, 7.8028, 7.9141, 7.6082, 8.7564, 9.678, 9.8321, 8.4266, 8.9526, 8.983, 9.8219, 9.6177, 9.7077, 8.3732, 8.1601, 9.0766, 8.1877, 8.562, 8.8571, 9.4992, 8.8428, 9.6964, 8.9817, 9.1732, 9.0068, 7.9002, 7.3758, 8.2595, 8.1808, 8.0021, 7.4392, 7.4645, 7.3412, 8.1043, 7.3608, 8.155, 7.3352, 8.3826, 7.4403, 8.1262, 7.4426, 8.8128, 8.1874, 9.0057, 8.3243, 9.4385, 8.6195, 9.4882, 8.7297, 9.1039, 8.1153, 8.3462, 8.2668, 8.3363, 8.2316, 9.1363, 8.5063, 8.496, 8.3054, 9.1467, 8.6032, 8.3433, 8.6687, 9.2727, 9.7232, 9.1558, 9.1679, 9.6363, 8.1524, 6.7833, 7.2398, 6.7768, 7.2838, 6.7541, 7.2127, 7.1355, 7.2591, 7.0984, 6.579, 9.016, 8.554, 9.052, 8.9208, 8.6171, 9.0535, 8.932, 8.778, 9.9002, 9.0919, 9.4365, 8.9583, 8.5473, 9.2993, 8.9801, 9.0731, 9.0809, 8.9395, 9.3672, 9.0894, 8.9913, 9.6214, 8.5699, 8.9734, 8.9694, 9.0993, 8.99, 8.9766, 8.9678, 9.1267, 9.6829, 8.9776, 9.0461, 9.3522, 9.028, 8.9797, 9.1215, 9.0721, 8.9938, 8.7871, 9.4551, 8.8841, 9.0321, 8.7178, 8.9742, 9.2038, 9.0222, 8.9557, 8.9897, 8.9575, 9.0008, 9.8741, 9.0431, 9.0108)
	elv <- c(2003, 1942, 1983, 1843, 2285, 2003, 1962, 1992, 2051, 2019, 2029, 2042, 2313, 1931, 2001, 2289, 2016, 2004, 2262, 2064, 2009, 1873, 2010, 1780, 1984, 1929, 1973, 2020, 1991, 1979, 1986, 2272, 2064, 2049, 1881, 1829, 1991, 1767, 1989, 2035, 2037, 1726, 1895, 2379, 2097, 2035, 2411, 1925, 2163, 2127, 2132, 2025, 1814, 1694, 1632, 2200, 1972, 2114, 2204, 2087, 2100, 1641, 1801, 2340, 2394, 1955, 2139, 2031, 1988, 1827, 1981, 1688, 2155, 1749, 1671, 1841, 2052, 2073, 1572, 1867, 1736, 1303, 1986, 1809, 1699, 1881, 2006, 2181, 1578, 1784, 1718, 2013, 1833, 2298, 1742, 1915, 1738, 1687, 1642, 2043, 1908, 1915, 1784, 1765, 1854, 1830, 1972, 1600, 1580, 1942, 1671, 1902, 1671, 1786, 1555, 1926, 1687, 1709, 1807, 1873, 1529, 1498, 1495, 1452, 1840, 1809, 1700, 1642, 1899, 1683, 1657, 1643, 1864, 1725, 2074, 1642, 1968, 1642, 1938, 1586, 1783, 1659, 2108, 1843, 1668, 1886, 1641, 1897, 2024, 1874, 1589, 1634, 1794, 1975, 1802, 1756, 1754, 1657, 1746, 1712, 2134, 1688, 1853, 1560, 1924, 1609, 1609, 1714, 1529, 1627, 2173, 1801, 1772, 1818, 1898, 1695, 1782, 1968, 1680, 1711, 1254, 1737, 1858, 1659, 1658, 1984, 1663, 2086, 1975, 1972, 1836, 1320, 2371, 1858, 1391, 2053, 1731, 1810, 2303, 1353, 1652, 1823, 1374, 1878, 1626, 2371, 1685, 2303, 1748, 2247, 1767, 1478, 1859, 1736, 1405, 1773, 1717, 1780, 1648, 2380, 1654, 1335, 1619, 1910, 2024, 2360, 1884, 1701, 1658, 1920, 1744, 1887, 2004, 1699, 1755)

	fa <- as.numeric(r[["Field_area (ha)"]])
	fa[!is.na(fa) & fa <= 0] <- NA_real_

	fert_plot <- as.numeric(r[["amount of Inorganic fertilizer"]])
	fert_ha <- ifelse(!is.na(fert_plot) & !is.na(fa), fert_plot / fa, NA_real_)

	om_qty <- as.numeric(r$Org_fert_qty)
	om_unit <- tolower(trimws(r$Org_fert_unit))
	om_kg <- ifelse(om_unit == "quintal", om_qty * 100, ifelse(om_unit == "tone", om_qty * 1000, NA_real_))
	om_ha <- ifelse(!is.na(om_kg) & !is.na(fa), om_kg / fa, NA_real_)

	vtype <- tolower(trimws(r[["Type of variety"]]))
	vtype[vtype == "improved_variety"] <- "improved"
	vtype[vtype == "local_variety"] <- "local"

	vname <- trimws(gsub("\r|\n", "", r[["Name of variety"]]))
	vname[vname %in% c("No maize in the radius", "Unknown Variety")] <- NA_character_
	vname <- gsub("^BH\\s*([0-9]+)$", "BH-\\1", vname, ignore.case=TRUE)
	vname <- gsub("^Pioner\\s*3253$", "Pioneer 3253", vname, ignore.case=TRUE)
	vname <- gsub("^Pioner$", "Pioneer", vname, ignore.case=TRUE)

	has_soil <- !is.na(r$pH)

	d0 <- data.frame(
		hhid = as.character(seq_len(nrow(r))),
		trial_id = as.character(seq_len(nrow(r))),
		country = "Ethiopia",
		longitude = lon,
		latitude = lat,
		elevation = elv,
		geo_from_source = TRUE,
		farmer_gender = tolower(trimws(r$Gender)),
		crop = "maize",
		variety_type = vtype,
		variety = vname,
		field_size = fa,
		fertilizer_used = as.logical(r[["Fertilizer type/inorganic"]]),
		fertilizer_amount = fert_ha,
		OM_used = as.logical(r[["Fertilizer type/organic"]]),
		OM_amount = om_ha,
		soil_SOC = as.numeric(r[["Carbon (%)"]]),
		soil_pH = as.numeric(r$pH),
		soil_Al = as.numeric(r[["Al (mg/kg)"]]),
		soil_Ca = as.numeric(r[["Ca  (mg/kg)"]]),
		soil_EC = as.numeric(r[["EC.S (dS/m)"]]) / 1000,
		soil_S = as.numeric(r[["S  (mg/kg)"]]),
		soil_Mn = as.numeric(r[["Mn  (mg/kg)"]]),
		soil_P = as.numeric(r[["P  (mg/kg)"]]),
		soil_Zn = as.numeric(r[["Zn  (mg/kg)"]]),
		soil_K = as.numeric(r[["K  (mg/kg)"]]),
		soil_Mg = as.numeric(r[["Mg  (mg/kg)"]]),
		soil_Na = as.numeric(r[["Na  (mg/kg)"]]),
		soil_Fe = as.numeric(r[["Fe  (mg/kg)"]]),
		soil_B = as.numeric(r[["Boron  (mg/kg)"]]),
		soil_N_total = as.numeric(r[["Nitrogen (%)"]]) * 10000,
		depth_top = ifelse(has_soil, 0, NA_real_),
		depth_bottom = ifelse(has_soil, 20, NA_real_)
	)

	# Keep all 3 replicated 16 m2 crop-cut quadrants (rep = 1, 2, 3)
	stand_cols <- c("Quadrats[1]-Crop stand count", "Quadrats[2]-crop stand count", "Quadrats[3]/num_stands")
	cob_cols <- c("Quadrats[1]/num_cobs/16m2)", "Quadrats[2]/num_cobs/16m2", "Grain yield_survey/quadrats[3]/num_cobs")
	yld_cols <- c("Quadrant(1)-Grain yield kg/ha", "Quadrant(2)-Grain yield kg/ha", "Quadrant(3)-Grain yield kg/ha")
	dwfw_idx <- c(15L, 23L, 31L)

	qlist <- lapply(1:3, function(k) {
		yld <- as.numeric(r[[yld_cols[k]]])
		dwfw <- as.numeric(r[[dwfw_idx[k]]])
		# Drop impossible DW/FW ratio > 1 (row 184 Q3 has DW/FW = 10.52 -> 89,338 kg/ha)
		yld[!is.na(dwfw) & dwfw > 1] <- NA_real_
		data.frame(
			d0,
			rep = as.integer(k),
			plot_area = 16,
			plant_density = as.numeric(r[[stand_cols[k]]]) * 625,
			cob_density = as.numeric(r[[cob_cols[k]]]) * 625,
			yield = yld
		)
	})
	d <- do.call(rbind, qlist)
	d <- d[!is.na(d$yield), ]

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$crop_cut <- TRUE
	d$irrigated <- FALSE
	d$yield_part <- "grain"
	d$harvest_date <- "2015"

	carobiner::write_files(path, meta, d)
}
