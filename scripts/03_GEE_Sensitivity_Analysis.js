/**
 * =================================================================================
 * SCRIPT: Valley Bottom Mesic Persistence — Stratified Point Sampling
 * MANUSCRIPT: Beyond Uplands: Integrating Riparian Areas into Sagebrush Conservation Design
 *
 * DESCRIPTION:
 * Stratified-randomly samples 100,000 points (25,000 per persistence class) within
 * VBET valley bottom outlines and extracts vegetation persistence percentage at two
 * NDVI thresholds (>= 0.3 and >= 0.4). Classes (0=None, 1=Low, 2=Med, 3=High) come
 * from the 0.3 threshold.
 * Output CSV columns:
 *   - persistence_class       (class used for sampling, 0-3)
 *   - persistence_pct_ndvi03  (% of years with mean NDVI >= 0.3)
 *   - persistence_pct_ndvi04  (% of years with mean NDVI >= 0.4)
 *
 * SAMPLING STRATEGY NOTE:
 * Uses the sagebrush biome boundary as the sampling region to avoid OOM errors
 * from dissolving the full DGO collection. The dgoMask restricts valid pixels
 * to valley bottoms, so stratifiedSample() skips all non-DGO pixels.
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
var basePath = 'projects/ee-krismueller134/assets/BeyondUplands_manuscript/valley_bottom_metrics_2025_10/';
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
// already restricts valid pixels to valley bottoms, so stratifiedSample()
// skips all non-DGO pixels automatically.
var sagebrushBiome = ee.FeatureCollection(
  "projects/ee-krismueller134/assets/shared_inputs/sagebrush_biome"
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
//  3. MAP LAYERS & SAMPLING IMAGE
// =================================================================================

// Map display only (zero-persistence pixels are hidden here, but are sampled below)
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

// Classify persistence into 4 strata based on the 0.3 threshold.
// This matches the class scheme from the biome-level analysis script.
//   0 = None   (0%)
//   1 = Low    (0-25%)
//   2 = Medium (25-75%)
//   3 = High   (>=75%)
var persistenceClass = ee.Image(0)
  .where(vegPersistencePct_03.gt(0).and(vegPersistencePct_03.lt(25)),  1)
  .where(vegPersistencePct_03.gte(25).and(vegPersistencePct_03.lt(75)), 2)
  .where(vegPersistencePct_03.gte(75),                                   3)
  .rename('persistence_class')
  .updateMask(dgoMask.eq(1))
  .updateMask(nonDevelopedMask.eq(1))
  .updateMask(cropLandcoverMask.eq(1))
  .toByte();  // stratifiedSample requires integer class band

// Stack: class band first (stratum), then the two continuous bands
var samplingImage = persistenceClass
  .addBands(vegPersistencePct_03.updateMask(dgoMask.eq(1)))
  .addBands(vegPersistencePct_04.updateMask(dgoMask.eq(1)));

// =================================================================================
//  4. STRATIFIED SAMPLING
// =================================================================================

// Draw 25,000 points per class = 100,000 total.
// stratifiedSample tiles internally by stratum — far more memory-efficient
// than dissolving the DGO collection and calling sample() on the result.
var sampledPoints = samplingImage.stratifiedSample({
  numPoints:    25000,           // per class (4 classes x 25k = 100k total)
  classBand:    'persistence_class',
  region:       samplingRegion,
  scale:        30,
  seed:         42,
  geometries:   true,
  tileScale:    4
});

// Map.addLayer(sampledPoints, {color: 'red'}, 'Sampled Points');

// =================================================================================
//  5. EXPORT
// =================================================================================

Export.table.toDrive({
  collection:     sampledPoints,
  description:    'YYYYMMDD_valleyBottom_persistence_stratifiedSample_100k',
  folder:         'EE_Exports',
  fileNamePrefix: 'YYYYMMDD_valleyBottom_persistence_stratifiedSample_100k',
  fileFormat:     'CSV'
  // Exported columns (per point):
  //   .geo                    -- point geometry (longitude, latitude)
  //   persistence_class       -- class sampled: 0=None, 1=Low, 2=Med, 3=High (NDVI >= 0.3)
  //   persistence_pct_ndvi03  -- % of years with period-mean NDVI >= 0.3
  //   persistence_pct_ndvi04  -- % of years with period-mean NDVI >= 0.4
});