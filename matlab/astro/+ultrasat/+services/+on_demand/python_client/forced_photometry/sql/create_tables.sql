-- ***************************************************************************
-- Project     : AstroPack / on_demand
-- Filename    : +on_demand/python_client/forced_photometry/sql/create_tables.sql
-- Author      : Chen Tishler <chen@tishler.dev>
-- Created     : 2026-12-22
-- Modified    : 2026-12-22
-- Description : ClickHouse tables of forced photometry (docs/DATABASE.md).
--
-- Usage       : python -m forced_photometry.cli init-tables
-- Notes       : {db}, {requests} and {results} are replaced by the store.
--               Statements are separated by a line holding only ';'.
-- ***************************************************************************

CREATE TABLE IF NOT EXISTS {db}.{requests}
(
    request_id        UUID,
    created_at        DateTime64(3,'UTC'),
    completed_at      DateTime64(3,'UTC'),
    requester         LowCardinality(String),
    status            LowCardinality(String),
    message           String,
    ra_deg            Float64,
    dec_deg           Float64,
    jd_start          Float64,
    jd_end            Float64,
    params_json       String,
    params_hash       FixedString(64),
    algo_version      LowCardinality(String),
    source_request_id UUID,
    result_rows       UInt32,
    code_version      LowCardinality(String),
    host              LowCardinality(String),
    elapsed_sec       Float32
)
ENGINE = MergeTree()
ORDER BY (params_hash, algo_version, created_at)
;
CREATE TABLE IF NOT EXISTS {db}.{results}
(
    request_id   UUID,
    row_index    UInt32,
    image_id     String,
    jd           Float64,
    ra_deg       Float64,
    dec_deg      Float64,
    flux_psf     Float64,
    fluxerr_psf  Float64,
    mag_psf      Float32,
    magerr_psf   Float32,
    sn           Float32,
    flags        UInt32,
    extra_json   String
)
ENGINE = MergeTree()
ORDER BY (request_id, row_index)
