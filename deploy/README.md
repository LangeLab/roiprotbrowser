# Running the app on a server

The app runs in Docker, with Caddy in front of it for https (Let's Encrypt
certificate, renewed automatically).

- `../Dockerfile`, `../.dockerignore`: the image (R 4.6.1, the packages the
  app imports, at the versions in `renv.lock`, and the app).
- `install-packages.R`: installs those packages during the build.
- `compose.yaml`: the app and Caddy. Only ports 80 and 443 are open.
- `Caddyfile`: serves the app at `APP_DOMAIN`.
- `.env`: settings for the server, not in git:

  ```
  APP_DOMAIN=app.example.org
  APP_USER=...
  APP_PASSWORD=...
  DEMO_DATA_DIR=/srv/roiprot-demo
  ```

  `APP_DOMAIN` has to point to the server, and ports 80 and 443 have to be
  open. `APP_USER` and `APP_PASSWORD` are optional; with both set, the app
  asks for a shared login. `DEMO_DATA_DIR` is optional too: a folder on the
  server with demo data and its `demo.txt` (see `?run_app`). The app sees
  it, read-only, as `/demo`, and "Home" gets a "Try it with demo data"
  button. The folder has to be readable by everyone (`chmod -R a+rX`),
  because the app runs as its own user.

On the server, from this folder:

| | |
| --- | --- |
| Start, or update after `git pull` | `docker compose up -d --build` |
| Logs | `docker compose logs -f app` |
| Restart the app | `docker compose restart app` |
| Stop | `docker compose down` |
| Memory and CPU | `docker stats` |
| Remove old images | `docker image prune` |
