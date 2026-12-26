# Set up like the Spaces Galapagos_ENSO_Tracker and wildlife-mortality-watch (Hugging Face, port 7860).
FROM quay.io/jupyter/minimal-notebook:ubuntu-24.04

USER root
SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# R and ready-made Ubuntu packages (r2u, bspm), with Carl Boettiger's installer
RUN curl -fsSL https://raw.githubusercontent.com/boettiger-lab/repo2docker-r/refs/heads/main/install_r.sh -o /tmp/install_r.sh \
    && bash /tmp/install_r.sh && Rscript -e 'stopifnot(requireNamespace("bspm", quietly=TRUE))' \
    && rm /tmp/install_r.sh

WORKDIR /code
COPY install.r ./
RUN Rscript install.r

ENV LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 TZ=UTC
COPY --chown=1000:100 . .
# The app saves its data updates here
RUN chown 1000:100 /code
USER 1000
EXPOSE 7860
CMD ["Rscript", "-e", "shiny::runApp('.', host='0.0.0.0', port=7860, launch.browser=FALSE)"]
