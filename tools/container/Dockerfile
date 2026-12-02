# tools/container/Dockerfile — clxv/sbcl:2.6.9: SBCL at the version the host
# and the gate run, for FOCUSED checks in a resource-capped container
# (tools/container/check.sh; narrative engine-gaps-2026-10, 2026-10-03).
#
# WHY BUILT, NOT PULLED. The stock clfoundation/sbcl image is 2.6.1, and the
# project does not compile on it (a compile-time report formats an improper
# list with ~{, which 2.6.1 refuses) — a container check is only comparable
# with the gate when it runs the gate's SBCL. SourceForge publishes no arm64
# Linux binary for 2.6.9, so it is built from the source release, with the
# base image's own SBCL as the host Lisp. The base already carries gcc,
# make, zlib and bzip2: nothing else is fetched. tools/container/build.sh
# supplies the tarball (checksum-verified) in the build context.
FROM clfoundation/sbcl:latest AS build
COPY sbcl-2.6.9-source.tar.bz2 /tmp/
RUN cd /tmp && tar xjf sbcl-2.6.9-source.tar.bz2 && cd sbcl-2.6.9 \
 && sh make.sh --prefix=/usr/local/sbcl-2.6.9 > /tmp/make.log 2>&1 \
 && sh install.sh > /tmp/install.log 2>&1

FROM clfoundation/sbcl:latest
COPY --from=build /usr/local/sbcl-2.6.9 /usr/local/sbcl-2.6.9
ENV PATH=/usr/local/sbcl-2.6.9/bin:$PATH SBCL_HOME=/usr/local/sbcl-2.6.9/lib/sbcl
