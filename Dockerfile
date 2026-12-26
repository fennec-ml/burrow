# The server in an image of its own, and in one with MongoDB's shell for health checks and scripts:
#
#   docker build -t burrow .
#   docker build -t burrow:mongosh --target mongosh .
#
# And the program by itself, which needs nothing but Linux:
#
#   docker build --target program --output . .

FROM ocaml/opam:alpine-ocaml-5.4 AS build
WORKDIR /home/opam/burrow
# this version of GNU MP, for bin/NOTICES speaks of it and the release has its source
RUN sudo apk add --no-cache gmp-dev 'gmp-static~6.3.0'
COPY --chown=opam burrow.opam .
RUN opam update --quiet && opam install --yes --confirm-level=unsafe-yes --deps-only ./burrow.opam
COPY --chown=opam . .
ARG VERSION
RUN if [ -n "$VERSION" ]; then echo "(version $VERSION)" >> dune-project; fi \
 && opam exec -- dune build --root . --workspace release.workspace --profile static bin/main.exe \
 && mkdir out && cp _build/default/bin/main.exe out/burrow && chmod u+w out/burrow && strip out/burrow \
 && if ldd out/burrow 2>/dev/null; then echo "it is not static" >&2; exit 1; fi \
 && out/burrow --version && sudo mv out /out

FROM scratch AS program
COPY --from=build /out/burrow /

# what the server finds around it: the names under which others look for it, a user, the time zones, room for the data, and the licenses
FROM alpine:3 AS around
COPY LICENSE bin/NOTICES /image/usr/share/doc/burrow/
RUN apk add --no-cache tzdata \
 && mkdir -p /image/usr/bin /image/usr/local/bin /image/usr/share /image/etc /image/data/db /image/data/configdb /image/docker-entrypoint-initdb.d \
 && ln -s /usr/local/bin/burrow /image/usr/bin/mongod && ln -s /usr/local/bin/burrow /image/usr/local/bin/docker-entrypoint.sh \
 && echo 'mongodb:x:999:999:mongodb:/tmp:/sbin/nologin' > /image/etc/passwd && echo 'mongodb:x:999:' > /image/etc/group \
 && cp -r /usr/share/zoneinfo /image/usr/share && rm -rf /image/usr/share/zoneinfo/right \
 && mkdir -m 1777 /image/tmp && chown -R 999:999 /image/data

FROM node:24-alpine AS mongosh
# 2.14.4 lacks a package that it needs
ARG MONGOSH=2.14.3
RUN apk add --no-cache bash openssl tzdata && npm install --global --no-fund --no-audit mongosh@$MONGOSH && npm cache clean --force \
 && ln -s "$(command -v mongosh)" /usr/local/bin/mongo && ln -sf /usr/local/bin/burrow /usr/local/bin/docker-entrypoint.sh \
 && ln -s /usr/local/bin/burrow /usr/bin/mongod && mkdir /docker-entrypoint-initdb.d
COPY --from=around /image/data /data
COPY --from=around /image/usr/share/doc /usr/share/doc
COPY --from=build /out/burrow /usr/local/bin/
LABEL org.opencontainers.image.source=https://github.com/fennec-ml/burrow
VOLUME ["/data/db", "/data/configdb"]
EXPOSE 27017
ENTRYPOINT ["/usr/local/bin/burrow", "container"]
CMD ["mongod"]

FROM scratch AS server
COPY --from=around /image /
COPY --from=build /out/burrow /usr/local/bin/
LABEL org.opencontainers.image.source=https://github.com/fennec-ml/burrow
ENV PATH=/usr/local/bin:/usr/bin
VOLUME ["/data/db", "/data/configdb"]
EXPOSE 27017
ENTRYPOINT ["/usr/local/bin/burrow", "container"]
CMD ["mongod"]
