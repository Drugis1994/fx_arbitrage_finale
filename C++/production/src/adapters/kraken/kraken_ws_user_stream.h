#pragma once
/**
 * kraken_ws_user_stream.h - Kraken private channels (executions/balances) + async order tracking
 */

#include <algorithm>
#include <array>
#include <condition_variable>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <functional>
#include <mutex>
#include <string>
#include <string_view>

#include <simdjson.h>

#include "kraken_ws_protocol.h"
#include "order_event_bus_kraken.h"
#include "order_event_bus/order_state_store.h"
#include "venue/venue_stream.h"
#include "venue/venue_symbol_normalizer.h"
#include "../common/parsing/parsing_utils.h"
#include "utils/logger.h"
#include "utils/timer.h"

namespace adapter {

class KrakenWsUserStream {
public:
    using ErrorCb = std::function<void(kraken::ws::ReconcileError, std::string_view)>;

    struct AsyncOrderRef {
        order_bus::OrderIdKey key{};
        async_order_t* order{nullptr};
        on_async_order_cb callback{nullptr};
        void* user{nullptr};
        char client_id[kraken::ws::ClientOrderId::kLen + 1]{};
        char symbol[params::buffers::PAIR_STR_SIZE]{};
        char venue_order_id[params::buffers::ORDER_ID_MAX_LENGTH]{};
        int8_t side{0};
        bool active{false};
    };

    void register_async_order(const char* client_id,
                              const char* symbol,
                              int8_t side,
                              async_order_t* order,
                              on_async_order_cb cb,
                              void* user) {
        if (!client_id || !client_id[0] || !order) return;
        for (auto& slot : async_orders_) {
            if (!slot.active) {
                slot.key = order_bus::OrderIdKey(client_id);
                std::snprintf(slot.client_id, sizeof(slot.client_id), "%s", client_id);
                std::snprintf(slot.symbol, sizeof(slot.symbol), "%s", symbol ? symbol : "");
                slot.side = side;
                slot.order = order;
                slot.callback = cb;
                slot.user = user;
                slot.venue_order_id[0] = '\0';
                slot.active = true;
                return;
            }
        }
    }

    void set_venue_id(int id) { venue_id_ = id; }
    void set_error_callback(ErrorCb cb) { error_cb_ = std::move(cb); }

    void update_venue_order_id(const char* client_id, std::string_view order_id) {
        if (!client_id || !client_id[0] || order_id.empty()) return;
        auto* slot = find_slot(std::string_view(client_id));
        if (!slot) return;
        size_t len = std::min(order_id.size(), sizeof(slot->venue_order_id) - 1);
        std::memcpy(slot->venue_order_id, order_id.data(), len);
        slot->venue_order_id[len] = '\0';
    }

    void remove_async_order(const char* client_id) {
        auto* slot = find_slot(std::string_view(client_id));
        if (!slot) return;
        *slot = AsyncOrderRef{};
    }

    void clear_async_orders() {
        for (auto& slot : async_orders_) {
            slot = AsyncOrderRef{};
        }
    }

    void reset_snapshots() {
        std::lock_guard<std::mutex> lock(snapshot_mtx_);
        balances_count_ = 0;
        open_orders_count_ = 0;
        balances_snapshot_ready_ = false;
        executions_snapshot_ready_ = false;
    }

    bool wait_for_balances_snapshot(int timeout_ms) {
        std::unique_lock<std::mutex> lock(snapshot_mtx_);
        if (balances_snapshot_ready_) return true;
        return snapshot_cv_.wait_for(
            lock,
            std::chrono::milliseconds(timeout_ms),
            [this]() { return balances_snapshot_ready_; }
        );
    }

    bool wait_for_executions_snapshot(int timeout_ms) {
        std::unique_lock<std::mutex> lock(snapshot_mtx_);
        if (executions_snapshot_ready_) return true;
        return snapshot_cv_.wait_for(
            lock,
            std::chrono::milliseconds(timeout_ms),
            [this]() { return executions_snapshot_ready_; }
        );
    }

    size_t copy_balances(venue_balance_t* out, size_t max) {
        if (!out || max == 0) return 0;
        std::lock_guard<std::mutex> lock(snapshot_mtx_);
        if (!balances_snapshot_ready_) return 0;
        size_t count = std::min(max, balances_count_);
        if (count > 0) {
            std::memcpy(out, balances_.data(), sizeof(venue_balance_t) * count);
        }
        return count;
    }

    size_t copy_open_orders(venue_order_t* out, size_t max) {
        if (!out || max == 0) return 0;
        std::lock_guard<std::mutex> lock(snapshot_mtx_);
        if (!executions_snapshot_ready_) return 0;
        size_t count = std::min(max, open_orders_count_);
        if (count > 0) {
            std::memcpy(out, open_orders_.data(), sizeof(venue_order_t) * count);
        }
        return count;
    }

    bool handle_message(simdjson::ondemand::document& doc) {
        std::string_view channel;
        if (doc[kraken::kJsonFieldChannel].get_string().get(channel) != simdjson::SUCCESS) return false;
        const auto channel_type = kraken::ws::parse_channel(channel);
        if (channel_type == kraken::ws::Channel::Balances) {
            return handle_balances_message(doc);
        }
        if (channel_type != kraken::ws::Channel::Executions) return false;
        return handle_executions_message(doc);
    }

private:
    static order_bus::OrderIdKey make_key(std::string_view id) noexcept {
        order_bus::OrderIdKey key{};
        for (size_t i = 0; i < 8 && i < id.size(); ++i) {
            key.k[0] |= static_cast<uint64_t>(static_cast<unsigned char>(id[i])) << (i * 8);
        }
        for (size_t i = 0; i < 8 && (8 + i) < id.size(); ++i) {
            key.k[1] |= static_cast<uint64_t>(static_cast<unsigned char>(id[8 + i])) << (i * 8);
        }
        for (size_t i = 0; i < 8 && (16 + i) < id.size(); ++i) {
            key.k[2] |= static_cast<uint64_t>(static_cast<unsigned char>(id[16 + i])) << (i * 8);
        }
        return key;
    }

    AsyncOrderRef* find_slot(std::string_view client_id) {
        if (client_id.empty()) return nullptr;
        order_bus::OrderIdKey key = make_key(client_id);
        for (auto& slot : async_orders_) {
            if (slot.active && slot.key == key) return &slot;
        }
        return nullptr;
    }

    static bool parse_double(simdjson::ondemand::object& obj,
                             const char* key,
                             double& out) {
        simdjson::ondemand::value val;
        if (obj[key].get(val) != simdjson::SUCCESS) return false;
        return adapter::parse_double(val, out);
    }

    static void copy_sv(std::string_view sv, char* dst, size_t dst_size) {
        if (!dst || dst_size == 0) return;
        if (sv.empty()) {
            dst[0] = '\0';
            return;
        }
        size_t len = std::min(sv.size(), dst_size - 1);
        std::memcpy(dst, sv.data(), len);
        dst[len] = '\0';
    }

    static bool id_eq(const char* stored, std::string_view id) {
        if (!stored || !stored[0] || id.empty()) return false;
        size_t len = std::strlen(stored);
        if (len != id.size()) return false;
        return std::memcmp(stored, id.data(), len) == 0;
    }

    void report_error(kraken::ws::ReconcileError code, std::string_view detail) {
        if (error_cb_) {
            error_cb_(code, detail);
        }
    }

    int find_balance_locked(std::string_view ccy) const {
        for (size_t i = 0; i < balances_count_; ++i) {
            if (id_eq(balances_[i].currency, ccy)) return static_cast<int>(i);
        }
        return -1;
    }

    int find_open_order_locked(std::string_view order_id,
                               std::string_view client_id) const {
        for (size_t i = 0; i < open_orders_count_; ++i) {
            const auto& ord = open_orders_[i];
            if (id_eq(ord.order_id, order_id)) return static_cast<int>(i);
            if (id_eq(ord.client_order_id, client_id)) return static_cast<int>(i);
        }
        return -1;
    }

    void remove_open_order_locked(size_t idx) {
        if (idx >= open_orders_count_) return;
        size_t last = open_orders_count_ - 1;
        if (idx != last) {
            open_orders_[idx] = open_orders_[last];
        }
        open_orders_[last] = venue_order_t{};
        open_orders_count_ = last;
    }

    void upsert_balance_locked(std::string_view ccy,
                               double free,
                               double locked,
                               double total) {
        if (ccy.empty()) return;
        if (!(total > 0.0 || free > 0.0 || locked > 0.0)) return;
        int idx = find_balance_locked(ccy);
        if (idx < 0) {
            if (balances_count_ >= balances_.size()) return;
            idx = static_cast<int>(balances_count_++);
            balances_[idx] = venue_balance_t{};
        }
        auto& bal = balances_[idx];
        bal.venue_id = venue_id_;
        copy_sv(ccy, bal.currency, sizeof(bal.currency));
        bal.free = free;
        bal.locked = locked;
        bal.total = total;
        bal.ts_local = tsc_cycles();
    }

    void update_open_orders_cache(std::string_view order_id,
                                  std::string_view client_id,
                                  std::string_view symbol,
                                  std::string_view side_sv,
                                  std::string_view type_sv,
                                  std::string_view status_sv,
                                  double order_qty,
                                  double leaves_qty,
                                  double cum_qty,
                                  double avg_price,
                                  double limit_price,
                                  double last_qty,
                                  double last_price,
                                  bool terminal) {
        if (order_id.empty() && client_id.empty()) return;

        std::lock_guard<std::mutex> lock(snapshot_mtx_);
        int idx = find_open_order_locked(order_id, client_id);
        if (terminal) {
            if (idx >= 0) remove_open_order_locked(static_cast<size_t>(idx));
            return;
        }

        if (idx < 0) {
            if (open_orders_count_ >= open_orders_.size()) return;
            idx = static_cast<int>(open_orders_count_++);
            open_orders_[idx] = venue_order_t{};
        }

        auto& ord = open_orders_[idx];
        ord.venue_id = venue_id_;
        if (!order_id.empty()) copy_sv(order_id, ord.order_id, sizeof(ord.order_id));
        if (!client_id.empty()) copy_sv(client_id, ord.client_order_id, sizeof(ord.client_order_id));
        if (!symbol.empty()) copy_sv(symbol, ord.symbol, sizeof(ord.symbol));
        if (!side_sv.empty()) copy_sv(side_sv, ord.side, sizeof(ord.side));
        if (!type_sv.empty()) copy_sv(type_sv, ord.type, sizeof(ord.type));
        if (!status_sv.empty()) {
            copy_sv(status_sv, ord.status, sizeof(ord.status));
        } else if (ord.status[0] == '\0') {
            copy_sv("open", ord.status, sizeof(ord.status));
        }

        double filled_qty = ord.filled;
        if (cum_qty > 0.0) {
            filled_qty = cum_qty;
        } else if (last_qty > 0.0) {
            filled_qty = ord.filled > 0.0 ? (ord.filled + last_qty) : last_qty;
        }
        if (filled_qty > 0.0) ord.filled = filled_qty;

        if (order_qty > 0.0) {
            ord.size = order_qty;
        } else if (leaves_qty > 0.0 && filled_qty > 0.0) {
            ord.size = leaves_qty + filled_qty;
        } else if (leaves_qty > 0.0 && ord.size <= 0.0) {
            ord.size = leaves_qty;
        }

        if (avg_price > 0.0) {
            ord.avg_price = avg_price;
        } else if (last_price > 0.0 && filled_qty > 0.0) {
            ord.avg_price = last_price;
        }

        if (limit_price > 0.0) {
            ord.price = limit_price;
        } else if (ord.price <= 0.0 && last_price > 0.0) {
            ord.price = last_price;
        }

        uint64_t now = tsc_cycles();
        if (ord.ts_created == 0) ord.ts_created = now;
        ord.ts_updated = now;
        ord.ts_local = now;
    }

    bool handle_executions_message(simdjson::ondemand::document& doc) {
        std::string_view type_sv;
        bool is_snapshot = false;
        if (doc[kraken::kJsonFieldType].get_string().get(type_sv) == simdjson::SUCCESS) {
            is_snapshot = (type_sv == "snapshot");
        }

        auto data_val = doc[kraken::kJsonFieldData];
        simdjson::ondemand::array data;
        if (data_val.get_array().get(data) != simdjson::SUCCESS) {
            report_error(kraken::ws::ReconcileError::SnapshotParseFailed,
                         "executions_data_missing");
            return false;
        }

        bool mark_ready = false;
        {
            std::lock_guard<std::mutex> lock(snapshot_mtx_);
            if (is_snapshot || !executions_snapshot_ready_) {
                open_orders_count_ = 0;
                mark_ready = true;
            }
        }

        size_t report_count = 0;
        for (auto report_val : data) {
            simdjson::ondemand::object report;
            if (report_val.get_object().get(report) != simdjson::SUCCESS) continue;
            handle_execution_report(report);
            ++report_count;
        }

        if (mark_ready) {
            {
                std::lock_guard<std::mutex> lock(snapshot_mtx_);
                executions_snapshot_ready_ = true;
                snapshot_cv_.notify_all();
            }
            log_warn("kraken_ws_user", "executions_snapshot_received",
                     "snapshot=%s orders_count=%zu",
                     is_snapshot ? "true" : "false",
                     report_count);
            executions_first_msg_logged_ = true;
        } else if (!executions_first_msg_logged_) {
            executions_first_msg_logged_ = true;
            log_warn("kraken_ws_user", "executions_first_message",
                     "type=%.*s orders_count=%zu",
                     static_cast<int>(type_sv.size()), type_sv.data(),
                     report_count);
        }
        return true;
    }

    bool handle_balances_message(simdjson::ondemand::document& doc) {
        std::string_view type_sv;
        bool is_snapshot = false;
        if (doc[kraken::kJsonFieldType].get_string().get(type_sv) == simdjson::SUCCESS) {
            is_snapshot = (type_sv == "snapshot");
        }

        auto data_val = doc[kraken::kJsonFieldData];
        simdjson::ondemand::array data;
        if (data_val.get_array().get(data) != simdjson::SUCCESS) {
            report_error(kraken::ws::ReconcileError::SnapshotParseFailed,
                         "balances_data_missing");
            return false;
        }

        bool mark_ready = false;
        {
            std::lock_guard<std::mutex> lock(snapshot_mtx_);
            if (is_snapshot || !balances_snapshot_ready_) {
                balances_count_ = 0;
                mark_ready = true;
            }
        }

        size_t asset_count = 0;
        for (auto bal_val : data) {
            simdjson::ondemand::object bal_obj;
            if (bal_val.get_object().get(bal_obj) != simdjson::SUCCESS) continue;

            std::string_view asset_sv;
            if (bal_obj["asset"].get_string().get(asset_sv) != simdjson::SUCCESS) {
                (void)bal_obj["currency"].get_string().get(asset_sv);
            }
            if (asset_sv.empty()) continue;

            double total = 0.0;
            double free = 0.0;
            double locked = 0.0;

            (void)parse_double(bal_obj, "balance", total);
            if (total <= 0.0) (void)parse_double(bal_obj, "total", total);
            if (total <= 0.0) (void)parse_double(bal_obj, "qty", total);

            (void)parse_double(bal_obj, "available", free);
            if (free <= 0.0) (void)parse_double(bal_obj, "free", free);

            (void)parse_double(bal_obj, "hold", locked);
            if (locked <= 0.0) (void)parse_double(bal_obj, "locked", locked);

            if (total <= 0.0 && (free > 0.0 || locked > 0.0)) {
                total = free + locked;
            }
            if (free <= 0.0 && total > 0.0 && locked > 0.0) {
                free = total - locked;
            }
            if (locked <= 0.0 && total > 0.0 && free > 0.0) {
                locked = total - free;
            }

            std::string canon = ccy_normalize(asset_sv);
            if (canon.empty()) canon.assign(asset_sv);
            upsert_balance_locked(canon, free, locked, total);
            ++asset_count;
        }

        if (mark_ready) {
            {
                std::lock_guard<std::mutex> lock(snapshot_mtx_);
                balances_snapshot_ready_ = true;
                snapshot_cv_.notify_all();
            }
            log_warn("kraken_ws_user", "balances_snapshot_received",
                     "snapshot=%s assets_count=%zu",
                     is_snapshot ? "true" : "false",
                     asset_count);
            balances_first_msg_logged_ = true;
        } else if (!balances_first_msg_logged_) {
            balances_first_msg_logged_ = true;
            log_warn("kraken_ws_user", "balances_first_message",
                     "type=%.*s assets_count=%zu",
                     static_cast<int>(type_sv.size()), type_sv.data(),
                     asset_count);
        }
        return true;
    }

    void handle_execution_report(simdjson::ondemand::object& report) {
        std::string_view cl_ord_id;
        std::string_view order_id;
        std::string_view symbol;
        std::string_view side_sv;
        std::string_view exec_type_sv;
        std::string_view order_status_sv;
        std::string_view order_type_sv;

        (void)report["cl_ord_id"].get_string().get(cl_ord_id);
        (void)report["order_id"].get_string().get(order_id);
        (void)report[kraken::kJsonFieldSymbol].get_string().get(symbol);
        (void)report["side"].get_string().get(side_sv);
        (void)report["exec_type"].get_string().get(exec_type_sv);
        (void)report["order_status"].get_string().get(order_status_sv);
        (void)report["order_type"].get_string().get(order_type_sv);
        if (order_type_sv.empty()) {
            (void)report["type"].get_string().get(order_type_sv);
        }

        const auto exec_type = kraken::ws::parse_exec_type(exec_type_sv);
        const auto order_status = kraken::ws::parse_order_status(order_status_sv);
        const int8_t side = kraken::ws::parse_side(side_sv);

        double last_qty = 0.0;
        double last_price = 0.0;
        double cum_qty = 0.0;
        double avg_price = 0.0;
        double order_qty = 0.0;
        double leaves_qty = 0.0;
        double limit_price = 0.0;
        double fee_qty = 0.0;

        (void)parse_double(report, "last_qty", last_qty);
        (void)parse_double(report, "last_price", last_price);
        (void)parse_double(report, "cum_qty", cum_qty);
        (void)parse_double(report, "avg_price", avg_price);
        if (!parse_double(report, "order_qty", order_qty)) {
            (void)parse_double(report, "qty", order_qty);
        }
        if (!parse_double(report, "leaves_qty", leaves_qty)) {
            (void)parse_double(report, "remaining_qty", leaves_qty);
        }
        if (!parse_double(report, "limit_price", limit_price)) {
            (void)parse_double(report, "price", limit_price);
        }

        const bool order_terminal = (order_status == kraken::ws::OrderStatus::Filled ||
                                     order_status == kraken::ws::OrderStatus::Canceled ||
                                     order_status == kraken::ws::OrderStatus::Expired ||
                                     exec_type == kraken::ws::ExecType::Filled ||
                                     exec_type == kraken::ws::ExecType::Canceled ||
                                     exec_type == kraken::ws::ExecType::Expired);

        std::string_view status_sv = !order_status_sv.empty() ? order_status_sv : exec_type_sv;
        update_open_orders_cache(order_id,
                                 cl_ord_id,
                                 symbol,
                                 side_sv,
                                 order_type_sv,
                                 status_sv,
                                 order_qty,
                                 leaves_qty,
                                 cum_qty,
                                 avg_price,
                                 limit_price,
                                 last_qty,
                                 last_price,
                                 order_terminal);

        if (cl_ord_id.empty()) return;
        auto* slot = find_slot(cl_ord_id);
        if (!slot) return;

        std::string_view trade_id_sv;
        std::string_view fee_ccy;
        (void)report["trade_id"].get_string().get(trade_id_sv);

        auto fees = report["fees"];
        simdjson::ondemand::array fee_arr;
        if (fees.get_array().get(fee_arr) == simdjson::SUCCESS) {
            for (auto fee_val : fee_arr) {
                simdjson::ondemand::object fee_obj;
                if (fee_val.get_object().get(fee_obj) != simdjson::SUCCESS) continue;
                (void)fee_obj["asset"].get_string().get(fee_ccy);
                (void)parse_double(fee_obj, "qty", fee_qty);
                break;
            }
        }

        if (!order_id.empty() && slot->venue_order_id[0] == '\0') {
            update_venue_order_id(slot->client_id, order_id);
        }

        const bool has_last = (last_qty > 0.0 && last_price > 0.0);
        const bool has_cum = (cum_qty > 0.0 && avg_price > 0.0);
        const double fill_qty = has_cum ? cum_qty : (has_last ? last_qty : 0.0);
        const double fill_price = has_cum ? avg_price : (has_last ? last_price : 0.0);

        const double prior_fill_qty = slot->order ? slot->order->fill.size : 0.0;
        const double prior_fill_price = slot->order ? slot->order->fill.price : 0.0;
        const bool has_fill = (fill_qty > 0.0 && fill_price > 0.0);
        const double effective_fill_qty = has_fill ? fill_qty : prior_fill_qty;
        const double effective_fill_price = has_fill ? fill_price : prior_fill_price;
        const bool has_effective_fill = (effective_fill_qty > 0.0 && effective_fill_price > 0.0);

        bool terminal = false;
        int new_status = ASYNC_ORDER_PENDING;
        const char* error_msg = nullptr;

        if (order_status == kraken::ws::OrderStatus::Filled || exec_type == kraken::ws::ExecType::Filled) {
            terminal = true;
            new_status = ASYNC_ORDER_FILLED;
        } else if (order_status == kraken::ws::OrderStatus::PartiallyFilled ||
                   exec_type == kraken::ws::ExecType::Trade) {
            new_status = ASYNC_ORDER_PARTIAL;
        } else if (order_status == kraken::ws::OrderStatus::Canceled ||
                   exec_type == kraken::ws::ExecType::Canceled) {
            terminal = true;
            new_status = has_effective_fill ? ASYNC_ORDER_PARTIAL : ASYNC_ORDER_REJECTED;
            error_msg = "Canceled";
        } else if (order_status == kraken::ws::OrderStatus::Expired ||
                   exec_type == kraken::ws::ExecType::Expired) {
            terminal = true;
            new_status = has_effective_fill ? ASYNC_ORDER_PARTIAL : ASYNC_ORDER_REJECTED;
            error_msg = "Expired";
        } else {
            return;
        }

        if (slot->order) {
            slot->order->fill.venue_id = venue_id_;
            std::snprintf(slot->order->fill.order_id, sizeof(slot->order->fill.order_id), "%s", slot->venue_order_id);
            std::snprintf(slot->order->fill.symbol, sizeof(slot->order->fill.symbol), "%s", slot->symbol);
            std::snprintf(slot->order->fill.side, sizeof(slot->order->fill.side), "%s",
                          side > 0 ? "buy" : "sell");

            if (has_fill) {
                slot->order->fill.price = fill_price;
                slot->order->fill.size = fill_qty;
                slot->order->fill.commission = fee_qty;
                if (!fee_ccy.empty()) {
                    size_t len = std::min(fee_ccy.size(), sizeof(slot->order->fill.commission_asset) - 1);
                    std::memcpy(slot->order->fill.commission_asset, fee_ccy.data(), len);
                    slot->order->fill.commission_asset[len] = '\0';
                }
                if (!trade_id_sv.empty()) {
                    size_t len = std::min(trade_id_sv.size(), sizeof(slot->order->fill.trade_id) - 1);
                    std::memcpy(slot->order->fill.trade_id, trade_id_sv.data(), len);
                    slot->order->fill.trade_id[len] = '\0';
                }
                slot->order->fill.ts_local = tsc_cycles();
            }

            if (terminal) {
                uint64_t now = tsc_cycles();
                if (slot->order->fill.ts_local == 0) {
                    slot->order->fill.ts_local = now;
                }
                slot->order->complete_time_ns = now;
                slot->order->error_msg = error_msg;
            }

            async_order_status_update(slot->order, new_status);
        }

        // Publish order events (fills/cancels/expirations only)
        if (has_effective_fill) {
            const double last_fill_qty = has_last ? last_qty : (has_fill ? fill_qty : 0.0);
            const double last_fill_price = has_last ? last_price : (has_fill ? fill_price : 0.0);
            if (new_status == ASYNC_ORDER_FILLED) {
                order_bus::kraken::publish_fill(
                    slot->client_id,
                    slot->venue_order_id,
                    slot->symbol,
                    slot->side,
                    effective_fill_qty,
                    effective_fill_price,
                    fee_qty
                );
            } else if (new_status == ASYNC_ORDER_PARTIAL) {
                order_bus::kraken::publish_partial(
                    slot->client_id,
                    slot->venue_order_id,
                    slot->symbol,
                    slot->side,
                    effective_fill_qty,
                    effective_fill_price,
                    last_fill_qty,
                    last_fill_price,
                    0.0,
                    fee_qty
                );
            }
        } else if (terminal && new_status == ASYNC_ORDER_REJECTED && error_msg) {
            if (order_status == kraken::ws::OrderStatus::Expired || exec_type == kraken::ws::ExecType::Expired) {
                order_bus::kraken::publish_expired(slot->client_id, slot->venue_order_id,
                                                   slot->symbol, slot->side, 0.0);
            } else {
                order_bus::kraken::publish_canceled(slot->client_id, slot->venue_order_id,
                                                    slot->symbol, slot->side, 0.0);
            }
        }

        if (terminal && slot->callback && slot->order && new_status != ASYNC_ORDER_PENDING) {
            slot->callback(slot->order, slot->user);
        }

        if (terminal) {
            *slot = AsyncOrderRef{};
        }
    }

    std::mutex snapshot_mtx_;
    std::condition_variable snapshot_cv_;
    std::array<venue_balance_t, params::health::MAX_VENUE_BALANCES> balances_{};
    std::array<venue_order_t, params::health::MAX_VENUE_ORDERS> open_orders_{};
    size_t balances_count_{0};
    size_t open_orders_count_{0};
    bool balances_snapshot_ready_{false};
    bool executions_snapshot_ready_{false};

    bool balances_first_msg_logged_{false};
    bool executions_first_msg_logged_{false};

    ErrorCb error_cb_{};

    std::array<AsyncOrderRef, params::buffers::MAX_ORDERS_PER_VENUE> async_orders_{};
    int venue_id_{0};
};

} // namespace adapter
