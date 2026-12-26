# Running atima as a shared server

The files here start atima behind Caddy with a nightly backup, in Docker.
The guide is the article
[Running a shared server](../vignettes/articles/server.Rmd)
(published at <https://cmmr.github.io/atima/articles/server.html>): what
you need, every setting, accounts, a proxy in front, backups, upgrades.
Read it before changing anything here. Nothing in this folder is specific
to one server, and no server's own names, addresses or secrets belong in
the repository.

| File | What it is |
|---|---|
| `compose.yaml` | The three containers: `atima`, `caddy`, `backup`. |
| `.env.example` | Every setting, with comments. Copy it to `.env` (not in git) and edit the copy. |
| `compose.legacy.yaml` | Added when people may import from an older atima. |
| `Dockerfile`, `entrypoint.sh`, `backup.R` | The atima image. |
| `caddy/` | Caddy with the rate-limit module, and its configuration. |
| `geo/` | Where lookup files for the Usage page go (not in git). |

A server's own additions (build options, log limits) go in
`compose.override.yaml` in this folder, which Docker Compose reads by
itself and which is not in git.

## The commands, in short

First install:

```sh
cp .env.example .env        # then edit .env
docker compose up -d --build
docker compose ps           # atima should be "healthy"
```

Update after atima changed:

```sh
git pull
docker compose up -d --build
```

Update after only mieco, rbiom or h5lite changed (a plain rebuild reuses the step
that installed them and keeps the old ones):

```sh
docker compose build --no-cache
docker compose up -d
```

Which versions are running:

```sh
docker compose exec atima Rscript -e 'for (p in c("atima", "mieco", "rbiom", "h5lite")) cat(p, as.character(packageVersion(p)), "\n")'
```

Back up now, list the backups, restore one (the server must be stopped,
and `--no-deps` keeps Compose from starting it again):

```sh
docker compose run --rm backup backup
docker compose run --rm backup backups
docker compose stop atima
docker compose run --rm --no-deps backup restore <name>
docker compose start atima
```

Logs: `docker compose logs -f atima`.

The article explains each of these, and what to do on a host with an old
kernel, behind an institution's proxy, or without containers.
