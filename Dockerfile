# syntax = docker/dockerfile:1.4
# Build stage - Haskell with GHC 9.6
FROM haskell:9.6-slim AS builder

WORKDIR /app

# Install system dependencies
RUN apt-get update && apt-get install -y \
    libgmp-dev \
    libffi-dev \
    && rm -rf /var/lib/apt/lists/*

# Copy cabal file FIRST (cache layer)
COPY matchmaking-api.cabal ./

# Update package index and install dependencies EXPLICITLY
# Using v2- commands (new-style) with cache mounts
RUN --mount=type=cache,target=/root/.cabal \
    --mount=type=cache,target=/root/.ghc \
    cabal v2-update && \
    cabal v2-build --only-dependencies --enable-tests --enable-benchmarks

# Copy source code LAST
COPY src ./src

# Build the application with cached dependencies
RUN --mount=type=cache,target=/root/.cabal \
    --mount=type=cache,target=/root/.ghc \
    cabal v2-build --enable-tests --enable-benchmarks

# Copy built executable from known dist-newstyle path (avoids cabal list-bin needing deps)
RUN cp dist-newstyle/build/x86_64-linux/ghc-9.6.7/matchmaking-api-0.1.0.0/x/matchmaking-api/build/matchmaking-api/matchmaking-api /app/matchmaking-api

# Runtime stage - minimal debian
FROM debian:bookworm-slim

WORKDIR /app

# Install runtime dependencies only (wget for healthcheck)
RUN apt-get update && apt-get install -y \
    libgmp10 \
    libffi8 \
    ca-certificates \
    wget \
    && rm -rf /var/lib/apt/lists/*

# Copy built executable from builder
COPY --from=builder /app/matchmaking-api /app/matchmaking-api

# Expose port
EXPOSE 8080

# Run the application
CMD ["./matchmaking-api"]