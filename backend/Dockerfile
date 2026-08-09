FROM debian:trixie-slim AS build

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    ca-certificates \
    cmake \
    git \
    libasio-dev \
    libssl-dev \
    pkg-config \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /src

COPY . .
RUN cmake -B /build --preset release
RUN cmake --build /build -- -j$(nproc)

FROM debian:trixie-slim

RUN apt-get update && apt-get install -y --no-install-recommends \
    libgmp10 ca-certificates unixodbc libaio1t64 \
    && rm -rf /var/lib/apt/lists/*

RUN ln -s libaio.so.1t64 /usr/lib/x86_64-linux-gnu/libaio.so.1
COPY vendor/instantclient /opt/oracle/instantclient
COPY odbcinst.ini /etc/odbcinst.ini
ENV LD_LIBRARY_PATH=/opt/oracle/instantclient

COPY --from=build /build/backwasm /usr/local/bin/backwasm

EXPOSE 8080

CMD ["backwasm"]
