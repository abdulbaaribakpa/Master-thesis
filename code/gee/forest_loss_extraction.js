// ============================================================
// GHANA DISTRICT-LEVEL FOREST LOSS PANEL (2001–2023)
// Hansen Global Forest Change v1.11 (loss through 2023)
// Outputs:
//   (A) Baseline forest area in 2000 (ha) by district
//   (B) Annual forest loss (ha) within 2000 forest mask, 2001–2023
// Uses:
//   - district fields: ADMIN_NAME, IPUM2000, DIST2000
// ============================================================

// ---------------------------
// 1) DISTRICT BOUNDARIES
// ---------------------------
var districts = ee.FeatureCollection("projects/ee-abdulbaaribakpa/assets/admin2_gh2000");

// ---------------------------
// 2) HANSEN GFC v1.11
// ---------------------------
var gfc = ee.Image("UMD/hansen/global_forest_change_2023_v1_11");

// Bands
var treeCover2000 = gfc.select("treecover2000");
var lossYear      = gfc.select("lossyear");
var dataMask      = gfc.select("datamask");   // valid land/no-data mask

// ---------------------------
// 3) PARAMETERS
// ---------------------------
var threshold = 30;    // canopy cover (%) threshold for "forest" in 2000
var startYear = 1;     // lossyear code: 1 = 2001
var endYear   = 23;    // lossyear code: 23 = 2023

// ---------------------------
// 4) BASELINE FOREST MASK (YEAR 2000)
//    Restrict to valid land pixels: datamask == 1
// ---------------------------
var validLand  = dataMask.eq(1);

var forest2000 = treeCover2000.gte(threshold)
  .updateMask(validLand)
  .selfMask(); // keep only forest pixels (clean mask)

// ============================================================
// 5A) BASELINE FOREST AREA IN 2000 (ha) BY DISTRICT
// ============================================================
var forestArea2000Ha = forest2000
  .multiply(ee.Image.pixelArea())
  .divide(10000); // m^2 -> ha

var baseline = forestArea2000Ha.reduceRegions({
  collection: districts,
  reducer: ee.Reducer.sum(),
  scale: 30,
  tileScale: 4
});

// Format baseline output with robust null handling
var baselineExport = baseline.map(function(f) {
  var sumHa = ee.Algorithms.If(
    ee.Algorithms.IsEqual(f.get("sum"), null),
    0,
    f.get("sum")
  );

  return ee.Feature(null, {
    "ADMIN_NAME":     f.get("ADMIN_NAME"),
    "IPUM2000":       f.get("IPUM2000"),
    "DIST2000":       f.get("DIST2000"),
    "Forest_Ha_2000": sumHa
  });
});

Export.table.toDrive({
  collection: baselineExport,
  description: "Ghana_Baseline_Forest_2000",
  fileFormat: "CSV",
  selectors: ["ADMIN_NAME", "IPUM2000", "DIST2000", "Forest_Ha_2000"]
});

// ============================================================
// 5B) ANNUAL FOREST LOSS PANEL (2001–2023)
// ============================================================

var years = ee.List.sequence(startYear, endYear);

function makeYearFc(y) {
  y = ee.Number(y);
  var actualYear = y.add(2000);

  // Loss in year y within baseline forest
  var yearLoss = lossYear.eq(y).updateMask(forest2000).selfMask();

  // hectares
  var lossHa = yearLoss.multiply(ee.Image.pixelArea()).divide(10000);

  // district sums
  var byDistrict = lossHa.reduceRegions({
    collection: districts,
    reducer: ee.Reducer.sum(),
    scale: 30,
    tileScale: 4
  });

  // add year + clean nulls, and return a FeatureCollection
  return byDistrict.map(function(f) {
    var sumLoss = ee.Algorithms.If(
      ee.Algorithms.IsEqual(f.get("sum"), null),
      0,
      f.get("sum")
    );

    return ee.Feature(null, {
      "ADMIN_NAME":     f.get("ADMIN_NAME"),
      "IPUM2000":       f.get("IPUM2000"),
      "DIST2000":       f.get("DIST2000"),
      "Year":           actualYear,
      "Loss_Hectares":  sumLoss
    });
  });
}

// IMPORTANT: convert List -> FeatureCollection, THEN flatten
var panelData = ee.FeatureCollection(years.map(makeYearFc)).flatten();

// Export
Export.table.toDrive({
  collection: panelData,
  description: "Ghana_Forest_Loss_Panel_2001_2023",
  fileFormat: "CSV",
  selectors: ["ADMIN_NAME", "IPUM2000", "DIST2000", "Year", "Loss_Hectares"]
});

// ============================================================
// 6) EXPORT PANEL TO GOOGLE DRIVE
// ============================================================
Export.table.toDrive({
  collection: panelData,
  description: "Ghana_Forest_Loss_Panel_2001_2023",
  fileFormat: "CSV",
  selectors: ["ADMIN_NAME", "IPUM2000", "DIST2000", "Year", "Loss_Hectares"]
});