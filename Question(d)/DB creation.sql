-- 1. Enable PostGIS Extension
CREATE EXTENSION postgis;
CREATE EXTENSION postgis_raster;

-- 2. Create the Table for Zones (Vector Data)
CREATE TABLE tourism_zones (
    id SERIAL PRIMARY KEY,
    location_name VARCHAR(100),
    district_name VARCHAR(50),
    contribution_type VARCHAR(100), -- e.g., Eco-tourism, Beach Resort
    geom GEOMETRY(Polygon, 4326) -- Stores Lat/Lon
);

-- 3. Create a Table for Raster Maps (Satellite/Base Maps)
-- Note: Raster data is usually loaded via command line or QGIS, 
-- but we create the table structure here for verification.
CREATE TABLE zone_imagery (
    rid SERIAL PRIMARY KEY,
    rast RASTER,
    filename VARCHAR(100)
);