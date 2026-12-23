/**
 * =================================================================================
 * SCRIPT: Valley Bottom Mesic Persistence — Random Point Sampling
 * MANUSCRIPT: Beyond Uplands: Integrating Riparian Areas into Sagebrush Conservation Design
 *
 * DESCRIPTION:
 * Randomly samples 100,000 points within VBET valley bottom outlines and extracts
 * vegetation persistence percentage at two NDVI thresholds (>= 0.3 and >= 0.4).
 * Output CSV columns:
 *   - persistence_pct_ndvi03  (% of years with mean NDVI >= 0.3)
 *   - persistence_pct_ndvi04  (% of years with mean NDVI >= 0.4)
 *
 * SAMPLING STRATEGY NOTE:
 * Uses the sagebrush biome boundary as the sampling region to avoid OOM errors
 * from dissolving the full DGO collection. The dgoMask restricts valid pixels
 * to valley bottoms, so sample() skips all non-DGO pixels automatically.
 *
 * DATA AVAILABILITY NOTE:
 * Asset paths reference private GEE repositories. Update paths to match your
 * own uploaded assets before running.
 * =================================================================================
 */

// =================================================================================
//  1. DATA IMPORT & PRE-PROCESSING
// =================================================================================

// ------------------------------------------------
//  Import and Merge DGO Feature Collections
// ------------------------------------------------
var basePath = 'projects/ee-krismueller134/assets/Mesic/ch2/final_app_layers/dgoMetricsOutput_processed/';
var assetSuffixes = [
    'processed_grid_cell_0', 'processed_grid_cell_1', 'processed_grid_cell_2',
    'processed_grid_cell_3', 'processed_grid_cell_4', 'processed_grid_cell_5',
    'processed_grid_cell_6', 'processed_grid_cell_7', 'processed_grid_cell_8'
  ];

var mergedCollection = ee.FeatureCollection(assetSuffixes.map(function(name) {
  return ee.FeatureCollection(basePath + name);
})).flatten();

// Filter out segments dominated by persistent water (> 25% water by area).
// Guard both properties against null before dividing.
var filteredCollection = mergedCollection.map(function(feat) {
  var segArea         = feat.get('segment_area');
  var persistentWater = feat.get('sum_persistentWater_area_m2');

  var propWater = ee.Algorithms.If(
    ee.Algorithms.IsEqual(segArea, null),
    0,
    ee.Algorithms.If(
      ee.Algorithms.IsEqual(persistentWater, null),
      0,
      ee.Number(persistentWater).divide(ee.Number(segArea))
    )
  );
  return feat.set({ 'prop_persistent_water': propWater });
});

filteredCollection = filteredCollection.filter(
  ee.Filter.lt('prop_persistent_water', 0.25)
);

// ------------------------------------------------
//  Build Masks (Development, Cropland, DGO)
// ------------------------------------------------
var nass = ee.ImageCollection("USDA/NASS/CDL");

// Non-developed mask
// 2025 is left out: mosaic() puts the newest year on top, which would change the paper's results.
var nonDevelopedMask = nass
  .filter(ee.Filter.neq('system:index', '2025'))
  .select('cropland')
  .map(function(image) {
    return image.eq(82).or(image.gte(121).and(image.lte(124)));
  })
  .mosaic().unmask(0).eq(0);

// Non-cultivated mask (11-year history, excluding 2024-2025)
var cropLandcoverMask = nass
  .sort('system:time_start', false)
  .filter(ee.Filter.inList('system:index', ['2024', '2025']).not())
  .limit(11)
  .map(function(image) { return image.select('cultivated').eq(2); })
  .sum()
  .gt(0)
  .eq(0);

// DGO valley-bottom mask
var dgoMask = ee.Image().paint(filteredCollection, 1)
  .rename('isDgo')
  .reproject('EPSG:4326', null, 5);

// ------------------------------------------------
//  Sampling Region — sagebrush biome boundary
// ------------------------------------------------
// Dissolving the DGO collection causes OOM errors. The sagebrush biome
// boundary is a single simple polygon that dissolves cheaply. The dgoMask
// already restricts valid pixels to valley bottoms, so sample() skips
// all non-DGO pixels automatically.
var sagebrushBiome = ee.FeatureCollection(
  "projects/ee-krismueller134/assets/shiftingResilience_Assets/Sagebrush_Biome"
);
var samplingRegion = sagebrushBiome.geometry().dissolve({ maxError: 1000 });

// =================================================================================
//  2. NDVI COLLECTION & PERSISTENCE CALCULATION AT TWO THRESHOLDS
// =================================================================================

var ndviCollection = ee.ImageCollection(
    "projects/wlfw-um/assets/mesic/application_assets/PeriodMeanNdviCollection"
  )
  // Paper period: 1984-2024 without 2012 = 40 years. The source collection keeps growing.
  .filter(ee.Filter.gte('year', 1984))
  .filter(ee.Filter.lte('year', 2024))
  .filter(ee.Filter.neq('year', 2012));

var standardizedNdvi = ndviCollection.map(function(image) {
  return image.divide(10000).toFloat();
});

var collectionSize = standardizedNdvi.size();

// Persistence % at 0.3 threshold
var vegPersistencePct_03 = standardizedNdvi
  .map(function(img) { return img.gte(0.3); })
  .sum()
  .multiply(100.0)
  .divide(collectionSize)
  .updateMask(nonDevelopedMask.eq(1))
  .updateMask(cropLandcoverMask.eq(1))
  .rename('persistence_pct_ndvi03');

// Persistence % at 0.4 threshold
var vegPersistencePct_04 = standardizedNdvi
  .map(function(img) { return img.gte(0.4); })
  .sum()
  .multiply(100.0)
  .divide(collectionSize)
  .updateMask(nonDevelopedMask.eq(1))
  .updateMask(cropLandcoverMask.eq(1))
  .rename('persistence_pct_ndvi04');



// =================================================================================
//  3. COMBINE BANDS & APPLY DGO MASK
// =================================================================================

var combinedImage = vegPersistencePct_03
  .addBands(vegPersistencePct_04)
  .updateMask(dgoMask.eq(1))
  .updateMask(vegPersistencePct_03.gt(0));   // ← exclude zero-persistence pixels

Map.addLayer(
  combinedImage.select('persistence_pct_ndvi03'),
  {palette: ['#d7191c', '#fdae61', '#ffffbf', '#abd9e9', '#2c7bb6'], min: 0, max: 100},
  'Persistence % (NDVI >= 0.3)',
  false
);
Map.addLayer(
  combinedImage.select('persistence_pct_ndvi04'),
  {palette: ['#d7191c', '#fdae61', '#ffffbf', '#abd9e9', '#2c7bb6'], min: 0, max: 100},
  'Persistence % (NDVI >= 0.4)',
  false
);

// =================================================================================
//  4. RANDOM POINT SAMPLING
// =================================================================================

var randomPts = ee.FeatureCollection.randomPoints({
  region: filteredCollection.geometry(),  // already vectors — no reduceToVectors() needed
  points: 100000,
  seed:   42
});

var sampledPoints = combinedImage.sampleRegions({
  collection: randomPts,
  scale:      30,
  tileScale:  4,
  geometries: true
});

// Drop points that landed on masked pixels (developed, cultivated, zero-persistence)
sampledPoints = sampledPoints.filter(
  ee.Filter.notNull(['persistence_pct_ndvi03', 'persistence_pct_ndvi04'])
);

// Map.addLayer(sampledPoints, {color: 'red'}, 'Sampled Points');

// =================================================================================
//  5. EXPORT
// =================================================================================

Export.table.toDrive({
  collection:     sampledPoints,
  description:    'YYYYMMDD_valleyBottom_persistence_stratifiedSample_75k',
  folder:         'EE_Exports',
  fileNamePrefix: 'YYYYMMDD_valleyBottom_persistence_stratifiedSample_75k',
  fileFormat:     'CSV'
  // Exported columns (per point):
  //   .geo                    -- point geometry (longitude, latitude)
  //   persistence_pct_ndvi03  -- % of years with period-mean NDVI >= 0.3
  //   persistence_pct_ndvi04  -- % of years with period-mean NDVI >= 0.4
});