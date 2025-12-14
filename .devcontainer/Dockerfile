FROM debian:bookworm-slim

# Build arguments for tool versions
ARG GHC_VERSION=9.12.2
ARG CABAL_VERSION=3.14
ARG HLS_VERSION=2.12.0.0

# Install system dependencies required by ghcup and Haskell toolchain
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    ca-certificates \
    curl \
    libffi-dev \
    libgmp-dev \
    libncurses-dev \
    zlib1g-dev \
    git \
    && rm -rf /var/lib/apt/lists/*

# Environment variables for ghcup non-interactive installation
ENV GHCUP_INSTALL_BASE_PREFIX=/usr/local \
    PATH="/usr/local/.ghcup/bin:$PATH" \
    BOOTSTRAP_HASKELL_NONINTERACTIVE=1 \
    BOOTSTRAP_HASKELL_MINIMAL=1 \
    BOOTSTRAP_HASKELL_GHC_VERSION=${GHC_VERSION} \
    BOOTSTRAP_HASKELL_CABAL_VERSION=${CABAL_VERSION} \
    GHCUP_SKIP_UPDATE_CHECK=1

# Download and run ghcup bootstrap script
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh

# Install specific versions of GHC, Cabal, and HLS
RUN ghcup install ghc ${GHC_VERSION}
RUN ghcup install cabal ${CABAL_VERSION}
RUN ghcup install hls
RUN ghcup set ghc ${GHC_VERSION}
RUN ghcup set cabal ${CABAL_VERSION}

# Debug: Check what was installed and list ghcup bin directory
RUN echo "=== Checking ghcup bin directory ===" && \
    ls -la /usr/local/.ghcup/bin/ && \
    echo "=== Checking PATH ===" && \
    echo $PATH && \
    echo "=== Finding haskell-language-server ===" && \
    find /usr/local -name "*haskell-language-server*" 2>/dev/null || echo "Not found in /usr/local"

# Create symlinks for easier access - HLS is versioned by GHC version
RUN ln -sf /usr/local/.ghcup/bin/ghc /usr/local/bin/ghc && \
    ln -sf /usr/local/.ghcup/bin/cabal /usr/local/bin/cabal && \
    ln -sf /usr/local/.ghcup/bin/haskell-language-server-${GHC_VERSION} /usr/local/bin/hls && \
    ln -sf /usr/local/.ghcup/bin/haskell-language-server-wrapper /usr/local/bin/hls-wrapper

# Verify all installations
RUN ghc --version && \
    cabal --version && \
    hls --version

WORKDIR /app
