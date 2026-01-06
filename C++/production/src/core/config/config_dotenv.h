#pragma once
/**
 * Dotenv File Loader
 *
 * Loads environment variables from .env files.
 * Supports:
 * - Single-line assignments: KEY=value
 * - Quoted values: KEY="value with spaces"
 * - Multiline values: KEY="line1\nline2"
 * - Comments: # this is ignored
 * - Export prefix: export KEY=value
 */

#include <filesystem>
#include <string>

namespace dotenv {

/**
 * Load .env file from current directory.
 * Respects DOTENV_DISABLE environment variable.
 *
 * @return true if a .env file was loaded
 */
bool load();

/**
 * Load .env file from directory containing config file.
 * Falls back to parent directory if not found.
 *
 * @param config_path  Path to config file
 */
void load_near_config(const char* config_path);

/**
 * Load a specific .env file.
 *
 * @param path  Path to .env file
 * @return true if file was loaded successfully
 */
bool load_file(const std::filesystem::path& path);

/**
 * Check if any .env file has been loaded.
 *
 * @return true if loaded
 */
bool is_loaded();

/**
 * Get path to loaded .env file.
 *
 * @return path string, empty if not loaded
 */
const std::string& loaded_path();

} // namespace dotenv
