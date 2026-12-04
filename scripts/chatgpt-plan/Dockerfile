ARG UBUNTU_VERSION=26.04
FROM ubuntu:${UBUNTU_VERSION}

RUN apt-get update && apt-get install -y --no-install-recommends \
    fish git libffi8 libgmp10 libnuma1 libtinfo6 openssl python3 tmux zlib1g \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --uid 10001 --create-home hach-fixture

COPY --chmod=755 journey.py /opt/hach-fixture.py
RUN mkdir -p /input /etc/hach /etc/ssl/certs && touch /input/hach \
    && ln -s /opt/hach-fixture.py /usr/bin/xdg-open \
    && ln -s /opt/hach-fixture.py /usr/bin/secret-tool

ENTRYPOINT ["/opt/hach-fixture.py"]
