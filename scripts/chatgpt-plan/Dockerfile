FROM ubuntu:24.04

RUN apt-get update && apt-get install -y --no-install-recommends \
    git libffi8 libgmp10 libnuma1 libtinfo6 openssl python3 zlib1g \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --uid 10001 --create-home hach-fixture

COPY --chmod=755 journey.py /opt/hach-fixture.py
RUN mkdir -p /input /etc/ssl/certs && touch /input/hach \
    && ln -s /opt/hach-fixture.py /usr/bin/xdg-open \
    && ln -s /opt/hach-fixture.py /usr/bin/secret-tool

ENTRYPOINT ["/opt/hach-fixture.py"]
