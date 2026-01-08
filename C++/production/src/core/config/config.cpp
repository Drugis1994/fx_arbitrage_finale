#include "config/config.h"
#include "config/config_dotenv.h"
#include "venue/venue_symbol_normalizer.h"
#include "utils/units.h"

#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>
#include <algorithm>
#include <cctype>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <sstream>

#include <simdjson.h>

// =============================================================================
// UTILITY FUNCTIONS
// =============================================================================

static std::string key_prefix(const std::string &key, size_t n)
{
    if (key.empty())
        return "-";
    size_t take = std::min(n, key.size());
    return key.substr(0, take);
}

static std::string key_suffix(const std::string &key, size_t n)
{
    if (key.empty())
        return "-";
    size_t take = std::min(n, key.size());
    return key.substr(key.size() - take, take);
}

static std::vector<std::string> uniq(const std::vector<std::string> &v)
{
    std::vector<std::string> out = v;
    std::sort(out.begin(), out.end());
    out.erase(std::unique(out.begin(), out.end()), out.end());
    return out;
}

static std::string trim_copy(const std::string &s)
{
    size_t start = s.find_first_not_of(" \t\r\n");
    if (start == std::string::npos)
        return "";
    size_t end = s.find_last_not_of(" \t\r\n");
    return s.substr(start, end - start + 1);
}

static bool parse_bool_value(simdjson::dom::element &elem, bool &out)
{
    bool val = false;
    if (!elem.get_bool().get(val)) {
        out = val;
        return true;
    }
    std::string_view sv;
    if (!elem.get_string().get(sv)) {
        if (sv == "true" || sv == "1") {
            out = true;
            return true;
        }
        if (sv == "false" || sv == "0") {
            out = false;
            return true;
        }
    }
    return false;
}

static bool parse_int64_value(simdjson::dom::element &elem, int64_t &out)
{
    if (!elem.get_int64().get(out))
        return true;
    std::string_view sv;
    if (!elem.get_string().get(sv)) {
        char *end = nullptr;
        long long val = std::strtoll(sv.data(), &end, 10);
        if (end != sv.data()) {
            out = static_cast<int64_t>(val);
            return true;
        }
    }
    return false;
}

static bool parse_double_value(simdjson::dom::element &elem, double &out)
{
    if (!elem.get_double().get(out))
        return true;
    int64_t i = 0;
    if (!elem.get_int64().get(i)) {
        out = static_cast<double>(i);
        return true;
    }
    std::string_view sv;
    if (!elem.get_string().get(sv)) {
        char *end = nullptr;
        double val = std::strtod(sv.data(), &end);
        if (end != sv.data()) {
            out = val;
            return true;
        }
    }
    return false;
}

static bool get_string(simdjson::dom::element &obj, const char *key, std::string &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    std::string_view sv;
    if (field.get_string().get(sv))
        return false;
    out.assign(sv.data(), sv.size());
    return true;
}

static bool get_bool(simdjson::dom::element &obj, const char *key, bool &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    return parse_bool_value(field, out);
}

static bool get_int(simdjson::dom::element &obj, const char *key, int &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    int64_t val = 0;
    if (!parse_int64_value(field, val))
        return false;
    out = static_cast<int>(val);
    return true;
}

static bool get_long(simdjson::dom::element &obj, const char *key, long &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    int64_t val = 0;
    if (!parse_int64_value(field, val))
        return false;
    out = static_cast<long>(val);
    return true;
}

static bool get_double(simdjson::dom::element &obj, const char *key, double &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    return parse_double_value(field, out);
}

static bool get_array(simdjson::dom::element &obj, const char *key, simdjson::dom::array &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    return !field.get_array().get(out);
}

static bool get_object(simdjson::dom::element &obj, const char *key, simdjson::dom::object &out)
{
    simdjson::dom::element field;
    if (obj[key].get(field))
        return false;
    return !field.get_object().get(out);
}

static bool passphrase_needed(const std::string &type)
{
    if (type.empty())
        return false;
    return type.find("okx") != std::string::npos ||
           type.find("coinbase") != std::string::npos ||
           type.find("kucoin") != std::string::npos;
}

bool load_dotenv_env()
{
    return dotenv::load();
}

static std::string normalize_symbol(const std::string &sym)
{
    std::string canon = sym_to_canonical(sym);
    if (!canon.empty())
        return canon;
    std::string cleaned = trim_copy(sym);
    if (cleaned.empty())
        return "";
    std::string out;
    out.reserve(cleaned.size());
    for (unsigned char c : cleaned)
    {
        if (std::isspace(c))
            continue;
        if (c == '-' || c == '_')
        {
            out.push_back('/');
            continue;
        }
        if (std::isalnum(c) || c == '/')
            out.push_back(static_cast<char>(std::toupper(c)));
    }
    if (out.find('/') == std::string::npos)
        return "";
    return out;
}

static std::vector<std::string> normalize_list(const std::vector<std::string> &list, size_t *invalid_count = nullptr)
{
    std::vector<std::string> out;
    out.reserve(list.size());
    size_t invalid = 0;
    for (const auto &s : list)
    {
        std::string canon = normalize_symbol(s);
        if (canon.empty())
        {
            ++invalid;
            continue;
        }
        out.push_back(std::move(canon));
    }
    if (invalid_count)
        *invalid_count = invalid;
    return uniq(out);
}

static std::filesystem::path resolve_instruments_path(const std::filesystem::path &base_dir,
                                                      const std::string &file)
{
    std::filesystem::path p(file);
    if (p.is_relative())
        p = base_dir / p;
    return p.lexically_normal();
}

// Metadata extracted from instrument list files via #!key: value lines
struct InstrumentFileMetadata {
    std::string start_ccy;  // #!start_ccy: USD
    int venue_id{0};        // #!venue_id: 6
    std::string name;       // #!name: coinbase
};

static bool load_instruments_file(const std::filesystem::path &path,
                                  std::vector<std::string> &out,
                                  std::string &err,
                                  InstrumentFileMetadata *meta = nullptr)
{
    std::ifstream f(path);
    if (!f.is_open())
    {
        err = "unable to open";
        return false;
    }
    std::string contents((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    std::string trimmed = trim_copy(contents);
    if (trimmed.empty())
        return true;

    if (!trimmed.empty() && trimmed.front() == '[')
    {
        simdjson::dom::parser parser;
        simdjson::padded_string padded(trimmed);
        simdjson::dom::element doc;
        if (parser.parse(padded).get(doc))
        {
            err = "invalid JSON";
            return false;
        }
        simdjson::dom::array arr;
        if (doc.get_array().get(arr))
        {
            err = "expected JSON array";
            return false;
        }
        for (simdjson::dom::element x : arr)
        {
            std::string_view sv;
            if (!x.get_string().get(sv))
                out.emplace_back(sv);
        }
        return true;
    }

    std::istringstream iss(contents);
    std::string line;
    while (std::getline(iss, line))
    {
        std::string work = line;

        // Check for metadata lines: #!key: value
        if (meta && work.size() > 2 && work[0] == '#' && work[1] == '!')
        {
            std::string meta_line = trim_copy(work.substr(2));
            size_t colon = meta_line.find(':');
            if (colon != std::string::npos)
            {
                std::string key = trim_copy(meta_line.substr(0, colon));
                std::string val = trim_copy(meta_line.substr(colon + 1));
                if (key == "start_ccy" && !val.empty())
                    meta->start_ccy = val;
                else if (key == "venue_id" && !val.empty())
                    meta->venue_id = std::stoi(val);
                else if (key == "name" && !val.empty())
                    meta->name = val;
            }
            continue;  // Don't process as instrument
        }

        size_t hash = work.find('#');
        size_t slash = work.find("//");
        size_t cut = std::min(hash == std::string::npos ? work.size() : hash,
                              slash == std::string::npos ? work.size() : slash);
        if (cut != work.size())
            work = work.substr(0, cut);
        work = trim_copy(work);
        if (work.empty())
            continue;
        for (auto &c : work)
        {
            if (c == ',')
                c = ' ';
        }
        std::istringstream ls(work);
        std::string tok;
        while (ls >> tok)
            out.push_back(tok);
    }
    return true;
}

static void apply_env_overrides(VenueConfig &v, const AppConfig &global_defaults)
{
    // Derive prefix from venue name (BINANCE, KRAKEN, COINBASE, …)
    std::string prefix = v.name;
    std::transform(prefix.begin(), prefix.end(), prefix.begin(), [](unsigned char c)
                   { return std::toupper(c); });

    auto env_s = [&](const std::string &suffix) -> const char *
    {
        std::string key = prefix + "_" + suffix;
        const char *val = getenv(key.c_str());
        return (val && *val) ? val : nullptr;
    };

    if (const char *p = env_s("API_KEY"))
        v.api_key = p;
    if (const char *p = env_s("API_SECRET"))
        v.api_secret = p;
    if (const char *p = env_s("API_PASSPHRASE"))
        v.api_passphrase = p;
    if (const char *p = env_s("ED25519_PRIVATE_KEY"))
        v.ed25519_private_key = p;

    // Inherit global risk if still unset
    if (v.max_notional_per_leg <= 0.0)
        v.max_notional_per_leg = global_defaults.max_notional_per_leg;
    if (v.max_concurrent_orders <= 0)
        v.max_concurrent_orders = global_defaults.max_concurrent_orders;
    if (v.max_slip_bps <= 0.0)
        v.max_slip_bps = global_defaults.max_slip_bps;
    if (v.ws_ping_interval_sec <= 0)
        v.ws_ping_interval_sec = global_defaults.ws_ping_interval_sec;
    if (v.time_sync_interval_ms <= 0)
        v.time_sync_interval_ms = global_defaults.time_sync_interval_ms;
    if (!v.log_time_drift)
        v.log_time_drift = global_defaults.log_time_drift;
    if (v.stale_timeout_ms <= 0)
        v.stale_timeout_ms = global_defaults.stale_timeout_ms;
}

static bool is_allowed_venue_type(const std::string& type)
{
    static const char* allowed[] = {
        "binance", "binance_native",
        "okx", "okx_native",
        "kraken", "kraken_native",
        "coinbase", "coinbase_native",
        nullptr
    };
    for (int i = 0; allowed[i]; ++i) {
        if (type == allowed[i])
            return true;
    }
    return false;
}

static bool parse_config_file(const char *path, AppConfig &cfg)
{
    if (!path)
        return false;
    std::ifstream f(path);
    if (!f.is_open())
        return false;
    std::filesystem::path base_dir = std::filesystem::path(path).parent_path();
    if (base_dir.empty())
        base_dir = ".";

    std::string contents((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    simdjson::dom::parser parser;
    simdjson::padded_string padded(contents);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc))
    {
        std::cerr << "Failed to parse config file " << path << ": invalid JSON\n";
        return false;
    }
    if (doc.type() != simdjson::dom::element_type::OBJECT)
    {
        std::cerr << "Failed to parse config file " << path << ": expected JSON object\n";
        return false;
    }

    // Parse trading mode (defaults to READONLY for safety)
    std::string mode;
    if (get_string(doc, "mode", mode))
        cfg.mode = parse_trading_mode(mode);
    bool confirm = false;
    if (get_bool(doc, "confirm_production", confirm))
        cfg.confirm_production = confirm;

    simdjson::dom::array instruments;
    if (get_array(doc, "instruments", instruments))
    {
        cfg.instruments.clear();
        for (simdjson::dom::element x : instruments)
        {
            std::string_view sv;
            if (!x.get_string().get(sv))
                cfg.instruments.emplace_back(sv);
        }
    }
    get_string(doc, "start_ccy", cfg.start_ccy);

    simdjson::dom::object risk;
    if (get_object(doc, "risk", risk))
    {
        simdjson::dom::element r = risk;
        get_double(r, "min_edge_bps", cfg.min_edge_bps);
        get_double(r, "max_edge_bps", cfg.max_edge_bps);
        get_double(r, "max_notional_per_leg", cfg.max_notional_per_leg);
        get_int(r, "max_concurrent_orders", cfg.max_concurrent_orders);
        get_double(r, "max_slip_bps", cfg.max_slip_bps);
        get_double(r, "max_snap_age_ms", cfg.max_snap_age_ms);
        get_double(r, "max_route_age_ms", cfg.max_route_age_ms);
        get_double(r, "max_ingest_to_decision_ms", cfg.max_ingest_to_decision_ms);
        get_double(r, "max_order_latency_ms", cfg.max_order_latency_ms);
        get_double(r, "max_data_gap_ms", cfg.max_data_gap_ms);
        double decision_min_ms = 0.0;
        if (get_double(r, "decision_min_interval_ms", decision_min_ms))
            cfg.decision_min_interval_ns = static_cast<uint64_t>(decision_min_ms * static_cast<double>(NS_PER_MS));
        get_bool(r, "print_decisions", cfg.print_decisions);
        get_bool(r, "print_leg_details", cfg.print_leg_details);
        get_double(r, "daily_loss_limit", cfg.daily_loss_limit);
        get_int(r, "max_consecutive_fails", cfg.max_consecutive_fails);
        get_int(r, "max_consecutive_slow", cfg.max_consecutive_slow);
        get_double(r, "max_exit_cost_bps", cfg.max_exit_cost_bps);
        get_double(r, "depth_factor", cfg.depth_factor);
        double order_timeout_ms = 0.0;
        if (get_double(r, "order_timeout_ms", order_timeout_ms))
            cfg.order_timeout_ns = static_cast<uint64_t>(order_timeout_ms * static_cast<double>(NS_PER_MS));
        get_double(r, "max_exit_slip_bps", cfg.max_exit_slip_bps);
        get_double(r, "min_order_size_usd", cfg.min_order_size_usd);
        get_double(r, "min_balance_buffer", cfg.min_balance_buffer);
    }

    get_int(doc, "ws_ping_interval_sec", cfg.ws_ping_interval_sec);
    get_bool(doc, "http_verify_tls", cfg.http_verify_tls);
    get_bool(doc, "http_verbose", cfg.http_verbose);
    get_int(doc, "time_sync_interval_ms", cfg.time_sync_interval_ms);
    get_bool(doc, "log_time_drift", cfg.log_time_drift);
    get_long(doc, "stale_timeout_ms", cfg.stale_timeout_ms);
    get_int(doc, "rest_rate_per_sec", cfg.rest_rate_per_sec);
    get_int(doc, "rest_burst", cfg.rest_burst);
    get_int(doc, "ingress_rate_per_sec", cfg.ingress_rate_per_sec);
    get_int(doc, "ingress_burst", cfg.ingress_burst);
    bool sync_eval = false;
    if (get_bool(doc, "sync_eval", sync_eval)) {
        cfg.sync_eval = sync_eval;
        cfg.sync_eval_set = true;
    }
    get_bool(doc, "staged_run", cfg.staged_run);
    get_int(doc, "staged_run_step_sec", cfg.staged_run_step_sec);
    get_int(doc, "staged_run_max_venues", cfg.staged_run_max_venues);

    // Parse pair arb detection config
    simdjson::dom::object pair_arb_detection;
    if (get_object(doc, "pair_arb_detection", pair_arb_detection)) {
        simdjson::dom::element pa = pair_arb_detection;
        get_double(pa, "min_spread_bps", cfg.pair_arb_detection.min_spread_bps);
        get_double(pa, "max_age_ms", cfg.pair_arb_detection.max_age_ms);
        get_double(pa, "max_skew_ms", cfg.pair_arb_detection.max_skew_ms);
        get_double(pa, "min_fill_ratio", cfg.pair_arb_detection.min_fill_ratio);
        get_bool(pa, "check_balance", cfg.pair_arb_detection.check_balance);
        get_double(pa, "balance_buffer", cfg.pair_arb_detection.balance_buffer);
        get_bool(pa, "use_expected_pnl", cfg.pair_arb_detection.use_expected_pnl);
    }

    simdjson::dom::object pair_arb_executor;
    if (get_object(doc, "pair_arb_executor", pair_arb_executor)) {
        simdjson::dom::element pe = pair_arb_executor;
        get_int(pe, "sender_core", cfg.pair_arb_executor.sender_core);
        get_int(pe, "reconciler_core", cfg.pair_arb_executor.reconciler_core);
        double leg_timeout_ms = 0.0;
        if (get_double(pe, "leg_timeout_ms", leg_timeout_ms))
            cfg.pair_arb_executor.leg_timeout_ns = static_cast<uint64_t>(leg_timeout_ms * params::timing::NS_PER_MS);
        double total_timeout_ms = 0.0;
        if (get_double(pe, "total_timeout_ms", total_timeout_ms))
            cfg.pair_arb_executor.total_timeout_ns = static_cast<uint64_t>(total_timeout_ms * params::timing::NS_PER_MS);
        get_double(pe, "max_imbalance_ratio", cfg.pair_arb_executor.max_imbalance_ratio);
        get_bool(pe, "use_market_exit", cfg.pair_arb_executor.use_market_exit);
        get_bool(pe, "log_all_orders", cfg.pair_arb_executor.log_all_orders);
        get_int(pe, "queue_size", cfg.pair_arb_executor.queue_size);
        get_int(pe, "max_active", cfg.pair_arb_executor.max_active);
    }

    simdjson::dom::array venues;
    if (get_array(doc, "venues", venues))
    {
        cfg.venues.clear();
        int auto_id = params::config::DEFAULT_VENUE_ID_START;
        for (simdjson::dom::element v : venues)
        {
            VenueConfig vc;
            int id_val = 0;
            if (get_int(v, "id", id_val)) {
                vc.id = id_val;
            } else {
                vc.id = auto_id++;
            }
            if (vc.id <= 0)
                vc.id = auto_id++;
            get_string(v, "name", vc.name);
            get_string(v, "type", vc.type);
            get_string(v, "rest_url", vc.rest_url);
            get_string(v, "ws_url", vc.ws_url);
            get_string(v, "api_key", vc.api_key);
            get_string(v, "api_secret", vc.api_secret);
            get_string(v, "api_passphrase", vc.api_passphrase);
            get_string(v, "start_ccy", vc.start_ccy);
            get_bool(v, "use_fix", vc.use_fix);
            std::vector<std::string> file_list;
            std::vector<std::string> config_list;
            bool instruments_file_present = false;
            bool instruments_array_present = false;
            {
                auto inst_file = v["instruments_file"];
                if (!inst_file.error())
                {
                    std::string_view sv;
                    if (inst_file.get_string().get(sv))
                    {
                        std::cerr << "Invalid instruments_file for venue in " << path << "\n";
                        return false;
                    }
                    vc.instruments_file.assign(sv.data(), sv.size());
                    if (vc.instruments_file.empty())
                    {
                        std::cerr << "Empty instruments_file for venue in " << path << "\n";
                        return false;
                    }
                    instruments_file_present = true;
                    std::filesystem::path resolved = resolve_instruments_path(base_dir, vc.instruments_file);
                    std::string err;
                    InstrumentFileMetadata file_meta;
                    if (!load_instruments_file(resolved, file_list, err, &file_meta))
                    {
                        std::cerr << "Failed to load instruments_file " << resolved.string()
                                  << ": " << err << "\n";
                        return false;
                    }
                    // Apply metadata from file (authoritative for start_ccy)
                    if (!file_meta.start_ccy.empty())
                    {
                        if (!vc.start_ccy.empty() && vc.start_ccy != file_meta.start_ccy)
                        {
                            std::cerr << "WARN: Venue '" << vc.name << "' start_ccy '"
                                      << vc.start_ccy << "' overridden by instruments_file start_ccy '"
                                      << file_meta.start_ccy << "'\n";
                        }
                        vc.start_ccy = file_meta.start_ccy;
                    }
                    else
                    {
                        std::cerr << "ERROR: instruments_file " << resolved.string()
                                  << " missing #!start_ccy header\n";
                        return false;
                    }
                    if (file_meta.venue_id > 0 && vc.id == 0)
                        vc.id = file_meta.venue_id;
                    size_t invalid = 0;
                    file_list = normalize_list(file_list, &invalid);
                    if (invalid > 0)
                    {
                        std::cerr << "WARN: skipped " << invalid
                                  << " invalid instruments in " << resolved.string() << "\n";
                    }
                }
            }
            {
                simdjson::dom::array inst_arr;
                if (get_array(v, "instruments", inst_arr))
                {
                    instruments_array_present = true;
                    for (simdjson::dom::element x : inst_arr)
                    {
                        std::string_view sv;
                        if (!x.get_string().get(sv))
                            config_list.emplace_back(sv);
                    }
                    size_t invalid = 0;
                    config_list = normalize_list(config_list, &invalid);
                    if (invalid > 0)
                    {
                        std::cerr << "WARN: skipped " << invalid
                                  << " invalid instruments in venue config\n";
                    }
                }
            }
            if (instruments_file_present)
            {
                vc.instruments = std::move(file_list);
                if (instruments_array_present)
                {
                    std::cerr << "WARN: Venue '" << vc.name
                              << "' ignores inline instruments[]; instruments_file is authoritative\n";
                }
            }
            else if (instruments_array_present)
            {
                vc.instruments = std::move(config_list);
            }
            vc.instruments_explicit = instruments_file_present || instruments_array_present;
            get_long(v, "snapshot_interval_ms", vc.snapshot_interval_ms);
            get_int(v, "ws_ping_interval_sec", vc.ws_ping_interval_sec);
            get_int(v, "time_sync_interval_ms", vc.time_sync_interval_ms);
            get_bool(v, "log_time_drift", vc.log_time_drift);
            get_bool(v, "use_depth", vc.use_depth);
            {
                simdjson::dom::element field;
                if (!v["http_verify_tls"].get(field))
                {
                    bool val = false;
                    if (parse_bool_value(field, val))
                    {
                        vc.http_verify_tls = val;
                        vc.http_verify_tls_set = true;
                    }
                }
            }
            {
                simdjson::dom::element field;
                if (!v["http_verbose"].get(field))
                {
                    bool val = false;
                    if (parse_bool_value(field, val))
                    {
                        vc.http_verbose = val;
                        vc.http_verbose_set = true;
                    }
                }
            }
            get_long(v, "stale_timeout_ms", vc.stale_timeout_ms);
            get_double(v, "max_notional_per_leg", vc.max_notional_per_leg);
            get_int(v, "max_concurrent_orders", vc.max_concurrent_orders);
            get_double(v, "max_slip_bps", vc.max_slip_bps);
            get_int(v, "rest_rate_per_sec", vc.rest_rate_per_sec);
            get_int(v, "rest_burst", vc.rest_burst);
            get_int(v, "ingress_rate_per_sec", vc.ingress_rate_per_sec);
            get_int(v, "ingress_burst", vc.ingress_burst);
            // Per-venue fee configuration
            simdjson::dom::object fees;
            if (get_object(v, "fees", fees)) {
                simdjson::dom::element f = fees;
                get_double(f, "taker_bps", vc.fees.taker_bps);
                get_double(f, "maker_bps", vc.fees.maker_bps);
            }
            cfg.venues.push_back(vc);
        }
    }
    return true;
}

int load_config(AppConfig &out, const char *path_opt)
{
    out = AppConfig(); // reset defaults

    const char *path = path_opt ? path_opt : getenv("CONFIG_PATH");
    if (!path || !*path)
    {
        dotenv::load();
        path = getenv("CONFIG_PATH");
    }
    if (!path || !*path)
    {
        std::cerr << "ERROR: Config file required (pass path or set CONFIG_PATH)\n";
        return 1;
    }
    if (!dotenv::is_loaded())
        dotenv::load_near_config(path);

    bool loaded_from_file = parse_config_file(path, out);
    if (!loaded_from_file)
    {
        std::cerr << "Failed to load config file " << path << "\n";
        return 1;
    }

    size_t global_invalid = 0;
    out.instruments = normalize_list(out.instruments, &global_invalid);
    if (global_invalid > 0)
    {
        std::cerr << "WARN: skipped " << global_invalid
                  << " invalid instruments in global list\n";
    }

    if (out.venues.empty())
    {
        std::cerr << "ERROR: Config file has no venues\n";
        return 1;
    }

    // Apply per-venue env overrides and inherit global defaults for unset risk/ping
    for (auto &v : out.venues)
    {
        apply_env_overrides(v, out);
        if (!v.http_verify_tls_set)
            v.http_verify_tls = out.http_verify_tls;
        if (!v.http_verbose_set)
            v.http_verbose = out.http_verbose;
    }

    if (dotenv::is_loaded())
    {
        fprintf(stderr, "✓ Loaded .env\n");
        fprintf(stderr, "Venue credential status:\n");
        for (const auto &v : out.venues)
        {
            const char *pass_status = "n/a";
            if (passphrase_needed(v.type))
                pass_status = v.api_passphrase.empty() ? "missing" : "set";
            size_t key_preview_len = static_cast<size_t>(params::config::API_KEY_PREVIEW_LEN);
            std::string api_prefix = key_prefix(v.api_key, key_preview_len);
            std::string api_suffix = key_suffix(v.api_key, key_preview_len);
            fprintf(stderr, "  %s: api_key=%s (prefix=%s suffix=%s) api_secret=%s passphrase=%s\n",
                    v.name.c_str(),
                    v.api_key.empty() ? "missing" : "set",
                    api_prefix.c_str(),
                    api_suffix.c_str(),
                    v.api_secret.empty() ? "missing" : "set",
                    pass_status);
        }
        fprintf(stderr, "\n");
    }

    if (loaded_from_file)
    {
        for (const auto &v : out.venues)
        {
            if (v.instruments_file.empty())
            {
                std::cerr << "ERROR: Venue '" << v.name
                          << "' missing instruments_file in config\n";
                return 1;
            }
            if (!v.instruments_explicit)
            {
                std::cerr << "ERROR: Venue '" << v.name
                          << "' missing instruments list\n";
                return 1;
            }
        }
    }

    if (!out.instruments.empty())
    {
        std::cerr << "WARN: Global instruments[] is ignored; using per-venue lists only\n";
    }
    {
        std::vector<std::string> union_list;
        for (const auto &v : out.venues)
        {
            for (const auto &s : v.instruments)
                union_list.push_back(s);
        }
        out.instruments = uniq(union_list);
        if (out.instruments.empty())
        {
            std::cerr << "ERROR: Per-venue instruments union is empty\n";
            return 1;
        }
        fprintf(stderr, "✓ Using union of per-venue instruments (%zu)\n", out.instruments.size());
    }

    if (loaded_from_file)
    {
        for (const auto &v : out.venues)
        {
            if (v.instruments.empty())
            {
                std::cerr << "ERROR: Venue '" << v.name
                          << "' has no instruments after filtering\n";
                return 1;
            }
        }
    }

    // Validate venue types - mainnet-only supported venues
    for (const auto &v : out.venues)
    {
        if (v.type.empty() || !is_allowed_venue_type(v.type))
        {
            std::cerr << "ERROR: Unsupported venue type '" << v.type << "' for venue '"
                      << v.name << "'. Allowed: binance, okx, kraken, coinbase.\n";
            return 1;
        }
    }

    return 0;
}
