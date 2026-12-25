# Multi-stage build for zamlbie server
# Stage 1: Build the application
FROM ocaml/opam:debian-12-opam AS builder

# OxCaml overlay commit; pinned because OxCaml makes no stability promises
# between releases. Bump it deliberately to move to a newer compiler.
ARG OXCAML_REPO_REV=5ff118a6d20fc726ca45ec51f8b2d72428c096dd

ENV OPAMYES=1

# System dependencies (autoconf is needed to build the OxCaml compiler)
RUN sudo ln -f /usr/bin/opam-2.6 /usr/bin/opam && \
    sudo apt-get update && \
    sudo apt-get install -y autoconf pkg-config libgmp-dev

# Build the OxCaml compiler. This is the slow layer, so keep it free of
# anything that depends on the project. The image's own opam root predates
# opam 2.6 and has an old package snapshot, so start from a fresh one.
RUN rm -rf ~/.opam && \
    opam init --bare --disable-sandboxing --no-setup && \
    opam switch create 5.4.0+ox \
      --repos "ox=git+https://github.com/oxcaml/opam-repository.git#${OXCAML_REPO_REV},default" && \
    opam clean

WORKDIR /app

# Copy opam files first for better caching
COPY --chown=opam:opam zamlbie.opam dune-project ./
RUN opam install --deps-only .

# Copy source code
COPY --chown=opam:opam . .

# Build the project
RUN opam exec -- dune build bin/main_server.exe --release

# Stage 2: Runtime image
FROM debian:12-slim

# Install runtime dependencies (the server itself is pure OCaml; certs are
# only needed if it ever makes outbound TLS connections)
RUN apt-get update && \
    apt-get install -y ca-certificates && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# Create non-root user
RUN useradd -m -u 1000 zamlbie

# Set working directory
WORKDIR /app

# Copy the built executable from builder stage
COPY --from=builder /app/_build/default/bin/main_server.exe /app/server

# Change ownership
RUN chown -R zamlbie:zamlbie /app

# Switch to non-root user
USER zamlbie

# Expose port (default 7777, can be overridden by ZAMLBIE_SERVER_PORT env var)
EXPOSE 7777

# Environment variables with defaults (can be overridden by Render.com)
ENV ZAMLBIE_SERVER_PORT=7777
ENV ZAMLBIE_SERVER_INTERFACE=0.0.0.0

# Run the server
CMD ["/app/server"]
