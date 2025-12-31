#include "config/config.h"
#include "venue/venue_symbol_normalizer.h"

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

#include <nlohmann/json.hpp>

using nlohmann::json;

static bool g_dotenv_loaded = false;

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

static bool passphrase_needed(const std::string &type)
{
    if (type.empty())
        return false;
    return type.find("okx") != std::string::npos ||
           type.find("coinbase") != std::string::npos ||
           type.find("kucoin") != std::string::npos;
}

static std::string strip_quotes(const std::string &s)
{
    if (s.size() >= 2)
    {
        char a = s.front();
        char b = s.back();
        if ((a == '"' && b == '"') || (a == '\'' && b == '\''))
            return s.substr(1, s.size() - 2);
    }
    return s;
}

static bool parse_env_assignment(const std::string &line, std::string &key, std::string &value)
{
    std::string work = trim_copy(line);
    if (work.empty() || work[0] == '#')
        return false;
    if (work.rfind("export ", 0) == 0)
        work = trim_copy(work.substr(7));

    bool in_single = false;
    bool in_double = false;
    size_t comment_pos = std::string::npos;
    for (size_t i = 0; i < work.size(); ++i)
    {
        char c = work[i];
        if (c == '\'' && !in_double)
            in_single = !in_single;
        else if (c == '"' && !in_single)
            in_double = !in_double;
        if (!in_single && !in_double && c == '#')
        {
            comment_pos = i;
            break;
        }
    }
    if (comment_pos != std::string::npos)
        work = trim_copy(work.substr(0, comment_pos));
    if (work.empty())
        return false;

    size_t eq = work.find('=');
    if (eq == std::string::npos)
        return false;

    key = trim_copy(work.substr(0, eq));
    value = trim_copy(work.substr(eq + 1));
    if (key.empty())
        return false;
    value = strip_quotes(value);
    return true;
}

// Check if a line has an unclosed double quote (for multiline values)
static bool has_unclosed_quote(const std::string &line)
{
    std::string work = trim_copy(line);
    if (work.rfind("export ", 0) == 0)
        work = trim_copy(work.substr(7));

    size_t eq = work.find('=');
    if (eq == std::string::npos)
        return false;

    std::string val = work.substr(eq + 1);
    if (val.empty() || val[0] != '"')
        return false;

    // Count unescaped quotes
    int quote_count = 0;
    for (size_t i = 0; i < val.size(); ++i)
    {
        if (val[i] == '"' && (i == 0 || val[i - 1] != '\\'))
            ++quote_count;
    }
    return (quote_count % 2) != 0; // Odd number means unclosed
}

static void load_dotenv()
{
    const char *disable = getenv("DOTENV_DISABLE");
    if (disable && *disable)
        return;

    std::filesystem::path path(".env");
    std::ifstream f(path);
    if (!f.is_open())
        return;
    g_dotenv_loaded = true;

    std::string line;
    std::string accumulated;
    bool in_multiline = false;

    while (std::getline(f, line))
    {
        if (in_multiline)
        {
            // Continue accumulating multiline value
            accumulated += "\n" + line;

            // Check if this line ends the multiline (has closing quote)
            std::string trimmed = trim_copy(line);
            if (!trimmed.empty() && trimmed.back() == '"')
            {
                in_multiline = false;
                std::string key;
                std::string value;
                if (parse_env_assignment(accumulated, key, value))
                    setenv(key.c_str(), value.c_str(), 1);
                accumulated.clear();
            }
            continue;
        }

        // Check if this line starts a multiline value
        if (has_unclosed_quote(line))
        {
            in_multiline = true;
            accumulated = line;
            continue;
        }

        // Normal single-line assignment
        std::string key;
        std::string value;
        if (!parse_env_assignment(line, key, value))
            continue;
        setenv(key.c_str(), value.c_str(), 1);
    }
}

bool load_dotenv_env()
{
    load_dotenv();
    return g_dotenv_loaded;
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
        try
        {
            json j = json::parse(trimmed);
            if (!j.is_array())
            {
                err = "expected JSON array";
                return false;
            }
            for (const auto &x : j)
            {
                if (x.is_string())
                    out.push_back(x.get<std::string>());
            }
            return true;
        }
        catch (const std::exception &e)
        {
            err = e.what();
            return false;
        }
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

    json j;
    try
    {
        f >> j;
    }
    catch (const std::exception &e)
    {
        std::cerr << "Failed to parse config file " << path << ": " << e.what() << "\n";
        return false;
    }

    // Parse trading mode (defaults to READONLY for safety)
    if (j.contains("mode") && j["mode"].is_string())
        cfg.mode = parse_trading_mode(j["mode"].get<std::string>());
    if (j.contains("confirm_production"))
        cfg.confirm_production = j["confirm_production"].get<bool>();

    if (j.contains("instruments") && j["instruments"].is_array())
    {
        cfg.instruments.clear();
        for (const auto &x : j["instruments"])
        {
            if (x.is_string())
                cfg.instruments.push_back(x.get<std::string>());
        }
    }
    if (j.contains("start_ccy") && j["start_ccy"].is_string())
        cfg.start_ccy = j["start_ccy"].get<std::string>();

    if (j.contains("risk") && j["risk"].is_object())
    {
        const auto &r = j["risk"];
        if (r.contains("min_edge_bps"))
            cfg.min_edge_bps = r["min_edge_bps"].get<double>();
        if (r.contains("max_edge_bps"))
            cfg.max_edge_bps = r["max_edge_bps"].get<double>();
        if (r.contains("max_notional_per_leg"))
            cfg.max_notional_per_leg = r["max_notional_per_leg"].get<double>();
        if (r.contains("max_concurrent_orders"))
            cfg.max_concurrent_orders = r["max_concurrent_orders"].get<int>();
        if (r.contains("max_slip_bps"))
            cfg.max_slip_bps = r["max_slip_bps"].get<double>();
        if (r.contains("max_snap_age_ms"))
            cfg.max_snap_age_ms = r["max_snap_age_ms"].get<double>();
        if (r.contains("max_route_age_ms"))
            cfg.max_route_age_ms = r["max_route_age_ms"].get<double>();
        if (r.contains("max_ingest_to_decision_ms"))
            cfg.max_ingest_to_decision_ms = r["max_ingest_to_decision_ms"].get<double>();
        if (r.contains("max_order_latency_ms"))
            cfg.max_order_latency_ms = r["max_order_latency_ms"].get<double>();
        if (r.contains("max_data_gap_ms"))
            cfg.max_data_gap_ms = r["max_data_gap_ms"].get<double>();
        if (r.contains("decision_min_interval_ms"))
            cfg.decision_min_interval_ns = static_cast<uint64_t>(r["decision_min_interval_ms"].get<double>() * 1000000.0);
        if (r.contains("print_decisions"))
            cfg.print_decisions = r["print_decisions"].get<bool>();
        if (r.contains("daily_loss_limit"))
            cfg.daily_loss_limit = r["daily_loss_limit"].get<double>();
        if (r.contains("max_consecutive_fails"))
            cfg.max_consecutive_fails = r["max_consecutive_fails"].get<int>();
        if (r.contains("max_consecutive_slow"))
            cfg.max_consecutive_slow = r["max_consecutive_slow"].get<int>();
        if (r.contains("max_exit_cost_bps"))
            cfg.max_exit_cost_bps = r["max_exit_cost_bps"].get<double>();
        if (r.contains("depth_factor"))
            cfg.depth_factor = r["depth_factor"].get<double>();
        if (r.contains("order_timeout_ms"))
            cfg.order_timeout_ns = static_cast<uint64_t>(r["order_timeout_ms"].get<double>() * 1000000.0);
        if (r.contains("max_exit_slip_bps"))
            cfg.max_exit_slip_bps = r["max_exit_slip_bps"].get<double>();
        if (r.contains("min_order_size_usd"))
            cfg.min_order_size_usd = r["min_order_size_usd"].get<double>();
        if (r.contains("min_balance_buffer"))
            cfg.min_balance_buffer = r["min_balance_buffer"].get<double>();
    }
    if (j.contains("ws_ping_interval_sec"))
        cfg.ws_ping_interval_sec = j["ws_ping_interval_sec"].get<int>();
    if (j.contains("http_verify_tls"))
        cfg.http_verify_tls = j["http_verify_tls"].get<bool>();
    if (j.contains("http_verbose"))
        cfg.http_verbose = j["http_verbose"].get<bool>();
    if (j.contains("time_sync_interval_ms"))
        cfg.time_sync_interval_ms = j["time_sync_interval_ms"].get<int>();
    if (j.contains("log_time_drift"))
        cfg.log_time_drift = j["log_time_drift"].get<bool>();
    if (j.contains("stale_timeout_ms"))
        cfg.stale_timeout_ms = j["stale_timeout_ms"].get<long>();
    if (j.contains("rest_rate_per_sec"))
        cfg.rest_rate_per_sec = j["rest_rate_per_sec"].get<int>();
    if (j.contains("rest_burst"))
        cfg.rest_burst = j["rest_burst"].get<int>();
    if (j.contains("ingress_rate_per_sec"))
        cfg.ingress_rate_per_sec = j["ingress_rate_per_sec"].get<int>();
    if (j.contains("ingress_burst"))
        cfg.ingress_burst = j["ingress_burst"].get<int>();
    if (j.contains("manual_fee_bps"))
        cfg.manual_fee_bps = j["manual_fee_bps"].get<double>();
    if (j.contains("sync_eval")) {
        cfg.sync_eval = j["sync_eval"].get<bool>();
        cfg.sync_eval_set = true;
    }
    if (j.contains("staged_run"))
        cfg.staged_run = j["staged_run"].get<bool>();
    if (j.contains("staged_run_step_sec"))
        cfg.staged_run_step_sec = j["staged_run_step_sec"].get<int>();
    if (j.contains("staged_run_max_venues"))
        cfg.staged_run_max_venues = j["staged_run_max_venues"].get<int>();

    // Parse pair arb detection config
    if (j.contains("pair_arb_detection") && j["pair_arb_detection"].is_object()) {
        const auto& pa = j["pair_arb_detection"];
        if (pa.contains("min_spread_bps"))
            cfg.pair_arb_detection.min_spread_bps = pa["min_spread_bps"].get<double>();
        if (pa.contains("max_age_ms"))
            cfg.pair_arb_detection.max_age_ms = pa["max_age_ms"].get<double>();
        if (pa.contains("max_skew_ms"))
            cfg.pair_arb_detection.max_skew_ms = pa["max_skew_ms"].get<double>();
        if (pa.contains("min_fill_ratio"))
            cfg.pair_arb_detection.min_fill_ratio = pa["min_fill_ratio"].get<double>();
        if (pa.contains("check_balance"))
            cfg.pair_arb_detection.check_balance = pa["check_balance"].get<bool>();
        if (pa.contains("balance_buffer"))
            cfg.pair_arb_detection.balance_buffer = pa["balance_buffer"].get<double>();
        if (pa.contains("use_expected_pnl"))
            cfg.pair_arb_detection.use_expected_pnl = pa["use_expected_pnl"].get<bool>();
    }

    // Parse pair arb executor config
    if (j.contains("pair_arb_executor") && j["pair_arb_executor"].is_object()) {
        const auto& pe = j["pair_arb_executor"];
        if (pe.contains("sender_core"))
            cfg.pair_arb_executor.sender_core = pe["sender_core"].get<int>();
        if (pe.contains("reconciler_core"))
            cfg.pair_arb_executor.reconciler_core = pe["reconciler_core"].get<int>();
        if (pe.contains("leg_timeout_ms"))
            cfg.pair_arb_executor.leg_timeout_ns = static_cast<uint64_t>(pe["leg_timeout_ms"].get<double>() * 1e6);
        if (pe.contains("total_timeout_ms"))
            cfg.pair_arb_executor.total_timeout_ns = static_cast<uint64_t>(pe["total_timeout_ms"].get<double>() * 1e6);
        if (pe.contains("max_imbalance_ratio"))
            cfg.pair_arb_executor.max_imbalance_ratio = pe["max_imbalance_ratio"].get<double>();
        if (pe.contains("use_market_exit"))
            cfg.pair_arb_executor.use_market_exit = pe["use_market_exit"].get<bool>();
        if (pe.contains("log_all_orders"))
            cfg.pair_arb_executor.log_all_orders = pe["log_all_orders"].get<bool>();
        if (pe.contains("queue_size"))
            cfg.pair_arb_executor.queue_size = pe["queue_size"].get<int>();
        if (pe.contains("max_active"))
            cfg.pair_arb_executor.max_active = pe["max_active"].get<int>();
    }

    // Parse burst executor config
    if (j.contains("burst_executor") && j["burst_executor"].is_object()) {
        const auto& be = j["burst_executor"];
        if (be.contains("sender_core"))
            cfg.burst_executor.sender_core = be["sender_core"].get<int>();
        if (be.contains("reconciler_core"))
            cfg.burst_executor.reconciler_core = be["reconciler_core"].get<int>();
        if (be.contains("leg_timeout_ms"))
            cfg.burst_executor.leg_timeout_ns = static_cast<uint64_t>(be["leg_timeout_ms"].get<double>() * 1e6);
        if (be.contains("burst_timeout_ms"))
            cfg.burst_executor.burst_timeout_ns = static_cast<uint64_t>(be["burst_timeout_ms"].get<double>() * 1e6);
        if (be.contains("unwind_timeout_ms"))
            cfg.burst_executor.unwind_timeout_ns = static_cast<uint64_t>(be["unwind_timeout_ms"].get<double>() * 1e6);
        if (be.contains("min_fill_ratio"))
            cfg.burst_executor.min_fill_ratio = be["min_fill_ratio"].get<double>();
        if (be.contains("max_imbalance_ratio"))
            cfg.burst_executor.max_imbalance_ratio = be["max_imbalance_ratio"].get<double>();
        if (be.contains("max_exit_slippage_bps"))
            cfg.burst_executor.max_exit_slippage_bps = be["max_exit_slippage_bps"].get<double>();
        if (be.contains("use_market_exit"))
            cfg.burst_executor.use_market_exit = be["use_market_exit"].get<bool>();
        if (be.contains("enable_partial_unwind"))
            cfg.burst_executor.enable_partial_unwind = be["enable_partial_unwind"].get<bool>();
        if (be.contains("log_all_bursts"))
            cfg.burst_executor.log_all_bursts = be["log_all_bursts"].get<bool>();
        if (be.contains("queue_size"))
            cfg.burst_executor.queue_size = be["queue_size"].get<int>();
        if (be.contains("max_active"))
            cfg.burst_executor.max_active = be["max_active"].get<int>();
    }

    if (j.contains("venues") && j["venues"].is_array())
    {
        cfg.venues.clear();
        int auto_id = 1;
        for (const auto &v : j["venues"])
        {
            VenueConfig vc;
            vc.id = v.contains("id") ? v["id"].get<int>() : auto_id++;
            if (vc.id <= 0)
                vc.id = auto_id++;
            if (v.contains("name"))
                vc.name = v["name"].get<std::string>();
            if (v.contains("type"))
                vc.type = v["type"].get<std::string>();
            if (v.contains("rest_url"))
                vc.rest_url = v["rest_url"].get<std::string>();
            if (v.contains("ws_url"))
                vc.ws_url = v["ws_url"].get<std::string>();
            if (v.contains("api_key"))
                vc.api_key = v["api_key"].get<std::string>();
            if (v.contains("api_secret"))
                vc.api_secret = v["api_secret"].get<std::string>();
            if (v.contains("api_passphrase"))
                vc.api_passphrase = v["api_passphrase"].get<std::string>();
            if (v.contains("start_ccy"))
                vc.start_ccy = v["start_ccy"].get<std::string>();
            if (v.contains("use_fix"))
                vc.use_fix = v["use_fix"].get<bool>();
            std::vector<std::string> file_list;
            std::vector<std::string> config_list;
            bool instruments_file_present = false;
            bool instruments_array_present = false;
            if (v.contains("instruments_file"))
            {
                if (!v["instruments_file"].is_string())
                {
                    std::cerr << "Invalid instruments_file for venue in " << path << "\n";
                    return false;
                }
                vc.instruments_file = v["instruments_file"].get<std::string>();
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
            if (v.contains("instruments") && v["instruments"].is_array())
            {
                instruments_array_present = true;
                for (const auto &x : v["instruments"])
                    if (x.is_string())
                        config_list.push_back(x.get<std::string>());
                size_t invalid = 0;
                config_list = normalize_list(config_list, &invalid);
                if (invalid > 0)
                {
                    std::cerr << "WARN: skipped " << invalid
                              << " invalid instruments in venue config\n";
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
            if (v.contains("snapshot_interval_ms"))
                vc.snapshot_interval_ms = v["snapshot_interval_ms"].get<long>();
            if (v.contains("ws_ping_interval_sec"))
                vc.ws_ping_interval_sec = v["ws_ping_interval_sec"].get<int>();
            if (v.contains("time_sync_interval_ms"))
                vc.time_sync_interval_ms = v["time_sync_interval_ms"].get<int>();
            if (v.contains("log_time_drift"))
                vc.log_time_drift = v["log_time_drift"].get<bool>();
            if (v.contains("use_depth"))
                vc.use_depth = v["use_depth"].get<bool>();
            if (v.contains("http_verify_tls"))
            {
                vc.http_verify_tls = v["http_verify_tls"].get<bool>();
                vc.http_verify_tls_set = true;
            }
            if (v.contains("http_verbose"))
            {
                vc.http_verbose = v["http_verbose"].get<bool>();
                vc.http_verbose_set = true;
            }
            if (v.contains("stale_timeout_ms"))
                vc.stale_timeout_ms = v["stale_timeout_ms"].get<long>();
            if (v.contains("max_notional_per_leg"))
                vc.max_notional_per_leg = v["max_notional_per_leg"].get<double>();
            if (v.contains("max_concurrent_orders"))
                vc.max_concurrent_orders = v["max_concurrent_orders"].get<int>();
            if (v.contains("max_slip_bps"))
                vc.max_slip_bps = v["max_slip_bps"].get<double>();
            if (v.contains("rest_rate_per_sec"))
                vc.rest_rate_per_sec = v["rest_rate_per_sec"].get<int>();
            if (v.contains("rest_burst"))
                vc.rest_burst = v["rest_burst"].get<int>();
            if (v.contains("ingress_rate_per_sec"))
                vc.ingress_rate_per_sec = v["ingress_rate_per_sec"].get<int>();
            if (v.contains("ingress_burst"))
                vc.ingress_burst = v["ingress_burst"].get<int>();
            // Per-venue fee configuration
            if (v.contains("fees")) {
                auto& f = v["fees"];
                if (f.contains("taker_bps"))
                    vc.fees.taker_bps = f["taker_bps"].get<double>();
                if (f.contains("maker_bps"))
                    vc.fees.maker_bps = f["maker_bps"].get<double>();
            }
            cfg.venues.push_back(vc);
        }
    }
    return true;
}

int load_config(AppConfig &out, const char *path_opt)
{
    load_dotenv();
    out = AppConfig(); // reset defaults

    const char *path = path_opt ? path_opt : getenv("CONFIG_PATH");
    if (!path || !*path)
    {
        std::cerr << "ERROR: Config file required (pass path or set CONFIG_PATH)\n";
        return 1;
    }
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

    if (g_dotenv_loaded)
    {
        fprintf(stderr, "✓ Loaded .env\n");
        fprintf(stderr, "Venue credential status:\n");
        for (const auto &v : out.venues)
        {
            const char *pass_status = "n/a";
            if (passphrase_needed(v.type))
                pass_status = v.api_passphrase.empty() ? "missing" : "set";
            std::string api_prefix = key_prefix(v.api_key, 4);
            std::string api_suffix = key_suffix(v.api_key, 4);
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
