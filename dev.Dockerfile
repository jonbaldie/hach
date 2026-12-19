# syntax=docker/dockerfile:1

FROM debian:bookworm-slim

RUN apt-get update && \
    apt-get install -y --no-install-recommends \
        build-essential \
        ca-certificates \
        curl \
        gh \
        git \
        libffi-dev \
        libgmp-dev \
        libncurses-dev \
        libnotify-bin \
        libnuma-dev \
        netbase \
        pkg-config \
        procps \
        python3 \
        ripgrep \
        sudo \
        tini \
        xz-utils \
        zlib1g-dev && \
    rm -rf /var/lib/apt/lists/*

ARG TARGETARCH
RUN set -eux; \
    case "$TARGETARCH" in \
        amd64) \
            ghc_dist=x86_64-deb12-linux; \
            ghc_sha256=2ac4edd78d0a1e0d3b9b961e03fbde51e3012f5a4a1c524557d919edbde3b828; \
            cabal_dist=x86_64-linux-glibc; \
            cabal_sha256=bbc0ce17dea6600d44293be8f74e14ddca833a24a4bcbf56f8bd11962c09ff4c ;; \
        arm64) \
            ghc_dist=aarch64-deb12-linux; \
            ghc_sha256=c5416f383f27815060f6a1940d6afe1b6544168d7bd63f75c9052bd98cef4af5; \
            cabal_dist=aarch64-linux-deb10; \
            cabal_sha256=0f60a0f5941ce2eae4ebe759344d3b1f664893de7e42527fad8b5017e887c035 ;; \
        *) echo "Unsupported architecture: $TARGETARCH" >&2; exit 1 ;; \
    esac; \
    mkdir -p /tmp/haskell/ghc; \
    cd /tmp/haskell; \
    curl -fsSL --retry 3 -o ghc.tar.xz "https://downloads.haskell.org/~ghc/9.12.1/ghc-9.12.1-$ghc_dist.tar.xz"; \
    echo "$ghc_sha256  ghc.tar.xz" | sha256sum -c -; \
    tar -xJf ghc.tar.xz -C ghc --strip-components=1; \
    rm ghc.tar.xz; \
    cd ghc; \
    ./configure --prefix=/usr/local; \
    make install; \
    cd /tmp/haskell; \
    rm -rf ghc; \
    curl -fsSL --retry 3 -o cabal.tar.xz "https://downloads.haskell.org/~ghcup/unofficial-bindists/cabal/3.18.1.0/cabal-install-3.18.1.0-$cabal_dist.tar.xz"; \
    echo "$cabal_sha256  cabal.tar.xz" | sha256sum -c -; \
    tar -xJf cabal.tar.xz -C /usr/local/bin cabal; \
    cd /; \
    rm -rf /tmp/haskell; \
    test "$(ghc --numeric-version)" = 9.12.1; \
    test "$(cabal --numeric-version)" = 3.18.1.0

ENV LANG=C.UTF-8 \
    LC_ALL=C.UTF-8 \
    TERM=xterm-256color

RUN git config --system --add safe.directory '*'

RUN useradd -m -u 1000 -U -s /bin/bash hach && \
    install -d -o hach -g hach /workspace && \
    echo "hach ALL=(ALL) NOPASSWD:ALL" >> /etc/sudoers

USER hach
WORKDIR /workspace

COPY --chown=hach:hach hach.cabal cabal.project cabal.project.freeze ./
RUN cabal user-config init --augment='optimization: False' --augment='jobs: 2' && \
    cabal update && \
    cabal build --only-dependencies all

ENV PATH=/home/hach/.local/bin:$PATH
COPY --chown=hach:hach --parents ./LICENSE ./app ./cbits ./src ./test ./test-integration ./scripts/check-complexity.hs ./
RUN --network=none cabal build all --offline && \
    mkdir -p /home/hach/.local/bin && \
    hach_bin="$(cabal list-bin --offline exe:hach)" && \
    ln -s "$hach_bin" /home/hach/.local/bin/hach && \
    GHCRTS=-N2 hach --version
COPY --chown=hach:hach --exclude=.hach --exclude=cabal.project.local . .
VOLUME /workspace/dist-newstyle

ENTRYPOINT ["/usr/bin/tini", "--"]
CMD ["/bin/bash"]
