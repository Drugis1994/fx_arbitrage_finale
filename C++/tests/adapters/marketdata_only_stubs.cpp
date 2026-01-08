#include "adapters/binance/binance_adapter.h"
#include "adapters/coinbase/coinbase_adapter.h"
#include "adapters/kraken/kraken_adapter.h"
#include "adapters/okx/okx_adapter.h"

namespace adapter {

// =============================================================================
// Binance stubs (market-data only)
// =============================================================================
int BinanceAdapter::get_balances_impl(venue_balance_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

int BinanceAdapter::place_market_impl(const char* /*sym*/, const char* /*side*/,
                                      double /*size*/, venue_fill_t* /*out*/) {
    return -1;
}

int BinanceAdapter::place_limit_impl(const char* /*sym*/, const char* /*side*/,
                                     double /*size*/, double /*price*/, venue_order_t* /*out*/) {
    return -1;
}

int BinanceAdapter::place_ioc_impl(const char* /*sym*/, const char* /*side*/,
                                   double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int BinanceAdapter::place_fok_impl(const char* /*sym*/, const char* /*side*/,
                                   double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int BinanceAdapter::cancel_order_impl(const char* /*order_id*/) {
    return -1;
}

int BinanceAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

// =============================================================================
// Kraken stubs (market-data only)
// =============================================================================
int KrakenAdapter::get_balances_impl(venue_balance_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

int KrakenAdapter::get_balance_impl(const char* /*ccy*/, double* free, double* locked) {
    if (free) *free = 0.0;
    if (locked) *locked = 0.0;
    return -1;
}

int KrakenAdapter::place_market_impl(const char* /*sym*/, const char* /*side*/,
                                     double /*size*/, venue_fill_t* /*out*/) {
    return -1;
}

int KrakenAdapter::place_limit_impl(const char* /*sym*/, const char* /*side*/,
                                    double /*size*/, double /*price*/, venue_order_t* /*out*/) {
    return -1;
}

int KrakenAdapter::place_ioc_impl(const char* /*sym*/, const char* /*side*/,
                                  double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int KrakenAdapter::place_fok_impl(const char* /*sym*/, const char* /*side*/,
                                  double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int KrakenAdapter::cancel_order_impl(const char* /*order_id*/) {
    return -1;
}

int KrakenAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

// =============================================================================
// OKX stubs (market-data only)
// =============================================================================
int OkxAdapter::get_balances_impl(venue_balance_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

int OkxAdapter::place_market_impl(const char* /*sym*/, const char* /*side*/,
                                  double /*size*/, venue_fill_t* /*out*/) {
    return -1;
}

int OkxAdapter::place_limit_impl(const char* /*sym*/, const char* /*side*/,
                                 double /*size*/, double /*price*/, venue_order_t* /*out*/) {
    return -1;
}

int OkxAdapter::place_ioc_impl(const char* /*sym*/, const char* /*side*/,
                               double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int OkxAdapter::place_fok_impl(const char* /*sym*/, const char* /*side*/,
                               double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int OkxAdapter::cancel_order_impl(const char* /*order_id*/) {
    return -1;
}

int OkxAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

// =============================================================================
// Coinbase stubs (market-data only)
// =============================================================================
int CoinbaseAdapter::get_balances_impl(venue_balance_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

int CoinbaseAdapter::place_market_impl(const char* /*sym*/, const char* /*side*/,
                                       double /*size*/, venue_fill_t* /*out*/) {
    return -1;
}

int CoinbaseAdapter::place_limit_impl(const char* /*sym*/, const char* /*side*/,
                                      double /*size*/, double /*price*/, venue_order_t* /*out*/) {
    return -1;
}

int CoinbaseAdapter::place_ioc_impl(const char* /*sym*/, const char* /*side*/,
                                    double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int CoinbaseAdapter::place_fok_impl(const char* /*sym*/, const char* /*side*/,
                                    double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    return -1;
}

int CoinbaseAdapter::cancel_order_impl(const char* /*order_id*/) {
    return -1;
}

int CoinbaseAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

async_order_t* CoinbaseAdapter::place_market_async_impl(const char* /*sym*/, const char* /*side*/,
                                                        double /*size*/, on_async_order_cb /*cb*/, void* /*user*/) {
    return nullptr;
}

async_order_t* CoinbaseAdapter::place_ioc_async_impl(const char* /*sym*/, const char* /*side*/,
                                                     double /*size*/, double /*price*/,
                                                     on_async_order_cb /*cb*/, void* /*user*/) {
    return nullptr;
}

int CoinbaseAdapter::poll_async_order_impl(async_order_t* /*order*/) {
    return -1;
}

void CoinbaseAdapter::free_async_order_impl(async_order_t* /*order*/) {}

}  // namespace adapter
