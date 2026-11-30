FROM rocker/r2u@sha256:cf1c8151046db092ec3d4c45bdc67488f0221263f9e857390f367a41b20c953c
RUN apt-get update -y && apt-get install -y libudunits2-dev curl pandoc
COPY setup.R /tmp/setup.R
COPY PACKAGES.rds /tmp/PACKAGES.rds
ARG REVDEP_SCOPE=targeted
ENV REVDEP_SCOPE=${REVDEP_SCOPE}
RUN Rscript /tmp/setup.R
