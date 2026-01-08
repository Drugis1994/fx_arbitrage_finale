# =============================================================================
# Dockerfile - HFT Crypto Arbitrage Trading Bot
# =============================================================================
# Multi-stage build for minimal production image
#
# Build:
#   docker build -t arb-bot .
#
# Run:
#   docker run --env-file .env --network host arb-bot
# =============================================================================

# Stage 1: Runtime image
FROM ubuntu:22.04

# Install runtime dependencies
RUN apt-get update && apt-get install -y --no-install-recommends \
    libssl3 \
    ca-certificates \
    curl \
    && rm -rf /var/lib/apt/lists/*

# Create non-root user for security
RUN useradd -m -s /bin/bash arb

# Create app directory
WORKDIR /app

# Copy the pre-built binary (build on host for performance)
COPY --chown=arb:arb build-production/run_bot /app/run_bot

# Copy configuration files
COPY --chown=arb:arb production/config/ /app/configs/

# Create logs directory
RUN mkdir -p /app/logs && chown arb:arb /app/logs

# Switch to non-root user
USER arb

# Environment variables
ENV CONFIG_PATH=/app/configs/config.sample.json

# Expose metrics port
EXPOSE 9090

# Health check
HEALTHCHECK --interval=10s --timeout=3s --start-period=5s --retries=3 \
    CMD curl -sf http://localhost:9090/health/live || exit 1

# Run the bot
ENTRYPOINT ["/app/run_bot"]
