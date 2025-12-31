// kraken_book_snapshot.cpp - Kraken orderbook update handlers
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "parsing/fast_parser.h"

using namespace simdjson;

namespace adapter {

void KrakenAdapter::apply_book_side_bid(flat_book::bids_t& book, dom::array arr) {
    for (dom::element lvl : arr) {
        dom::array level_arr = lvl.get_array().value();
        if (level_arr.size() < 2) continue;

        double px = 0.0, qty = 0.0;
        auto px_elem = level_arr.at(0);
        auto qty_elem = level_arr.at(1);

        if (px_elem.is_string()) {
            fast_parse::parse_double(px_elem.get_string().value(), px);
        } else if (px_elem.is_double()) {
            px = px_elem.get_double().value();
        }

        if (qty_elem.is_string()) {
            fast_parse::parse_double(qty_elem.get_string().value(), qty);
        } else if (qty_elem.is_double()) {
            qty = qty_elem.get_double().value();
        }

        flat_book::update_bid(book, px, qty);
    }
}

void KrakenAdapter::apply_book_side_ask(flat_book::asks_t& book, dom::array arr) {
    for (dom::element lvl : arr) {
        dom::array level_arr = lvl.get_array().value();
        if (level_arr.size() < 2) continue;

        double px = 0.0, qty = 0.0;
        auto px_elem = level_arr.at(0);
        auto qty_elem = level_arr.at(1);

        if (px_elem.is_string()) {
            fast_parse::parse_double(px_elem.get_string().value(), px);
        } else if (px_elem.is_double()) {
            px = px_elem.get_double().value();
        }

        if (qty_elem.is_string()) {
            fast_parse::parse_double(qty_elem.get_string().value(), qty);
        } else if (qty_elem.is_double()) {
            qty = qty_elem.get_double().value();
        }

        flat_book::update_ask(book, px, qty);
    }
}

} // namespace adapter
