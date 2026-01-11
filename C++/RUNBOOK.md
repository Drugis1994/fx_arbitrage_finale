**Coinbase Usocket Runbook**
- Ensure `.env` contains `COINBASE_API_KEY` and `COINBASE_API_SECRET` (EC key); run from repo root so `load_dotenv_env()` picks it up.
- Configure build (once): `cmake -S . -B build-production -DBUILD_RUN_BOT_COINBASE_USOCKET=ON`
- Build `coinbase_rest_smoke`: `cmake --build build-production --target coinbase_rest_smoke -j`
- Run REST smoke (60s loop): `./build-production/coinbase_rest_smoke`
- Run engine READONLY with one triangle: `./build-production/run_bot_coinbase_usocket production/config/config_coinbase_usocket_triangle.json`
- Run engine with full universe: `./build-production/run_bot_coinbase_usocket production/config/config_coinbase_usocket_prod.json`
