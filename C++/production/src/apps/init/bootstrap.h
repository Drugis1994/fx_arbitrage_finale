// bootstrap.h - Application bootstrap and initialization
// Split from Run.cpp for modularity

#pragma once

#include <vector>
#include <string>
#include "../types.h"
#include "config/config.h"

// Forward declarations
struct runtime_ctx;
struct instrument_registry;
struct ArbCoordinator;

namespace bootstrap {

// =============================================================================
// Trade Logging Setup
// =============================================================================

// Initialize trade log and order journal from environment/config
void init_trade_logging();

// =============================================================================
// Balance Infrastructure
// =============================================================================

// Initialize balance cache and inventory ledger
// Returns true on success
bool init_balance_infrastructure(const AppConfig& cfg);

// =============================================================================
// Health & Metrics
// =============================================================================

// Initialize health checker and metrics exporter
// n_venues: number of venues for health monitoring
void init_health_metrics(size_t n_venues, const MonitoringConfig& monitoring);

// Register standard metrics with the exporter
void register_standard_metrics();

// Start metrics HTTP server
// Returns true on success
bool start_metrics_server(const MonitoringConfig& monitoring);

// =============================================================================
// Venue Creation
// =============================================================================

// Create venue contexts from config
// Returns empty vector on failure
std::vector<VenueCtx> create_venues(
    const AppConfig& cfg,
    instrument_registry* ireg,
    const std::vector<std::string>& uniq_instr);

// Register all venues with runtime context
// Returns false if any venue fails to register
bool register_venues_with_runtime(
    const std::vector<VenueCtx>& venues,
    runtime_ctx* ctx);

// =============================================================================
// Arb Coordinator Setup
// =============================================================================

// Configure arb coordinator from app config
// Returns max taker fee across all venues (for pair arb config)
double configure_arb_coordinator(
    ArbCoordinator* coord,
    const AppConfig& cfg,
    std::vector<VenueCtx>& venues,
    runtime_ctx* ctx,
    instrument_registry* ireg,
    const char* start_ccy,
    bool readonly);

// =============================================================================
// Trading Mode Banner
// =============================================================================

// Print trading mode banner and validate production confirmation
// Returns false if production mode but no confirmation
bool validate_trading_mode(const AppConfig& cfg);

}  // namespace bootstrap
