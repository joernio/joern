# Server mode requires authentication (December 2026)

Issue: https://github.com/joernio/joern/issues/6645

## Summary

`joern --server` evaluates arbitrary Scala code that clients send to its HTTP API. Up to now it accepted requests
without any authentication by default, and it didn't check where requests came from. A website opened in the
user's browser could therefore make the browser send queries to a locally running Joern server (cross-site request
forgery, DNS rebinding) and run code on the user's machine.

As of this version, the server (implemented in [scala-repl-pp](https://github.com/mpollmeier/scala-repl-pp)) refuses
every request that doesn't pass all of these checks:

| Check | Default | Protects against |
|-------|---------|------------------|
| Authentication: `Authorization: Bearer <token>`, or basic auth | always required. If no credentials are configured, a random token is generated and printed at startup. | anyone who can reach the port |
| `Host` header | loopback names and `--server-host` | DNS rebinding |
| `Origin` / `Sec-Fetch-Site` headers | no browser origin allowed | websites in the user's browser sending queries or opening the websocket |
| `Content-Type: application/json` for `POST` | required | browser requests that skip the CORS preflight |

Non-browser clients (curl, scripts, the python client) don't send `Origin` headers, so only the authentication and the
`Content-Type` changes affect them.

## What you need to change

### Configure a token

If you start the server without any credentials, it generates a token and prints it:

```
$ joern --server
REPL server: no credentials configured, generated an authentication token for this session:

    5rPq...

Send it with each request as `Authorization: Bearer <token>`, or as the basic auth password (any username).
```

For scripts it's easier to choose the token yourself. Use the environment variable or a file, rather than a command
line argument, because command line arguments are visible to other users of the machine (e.g. via `ps`):

```bash
export JOERN_SERVER_AUTH_TOKEN=$(openssl rand -hex 32)
joern --server

# or
joern --server --server-auth-token-file /path/to/token
```

`--server-auth-username` and `--server-auth-password` keep working as before.

### curl

Send the token, and declare the body as JSON (`curl -d` sends `application/x-www-form-urlencoded` by default):

```bash
curl http://localhost:8080/query-sync \
  -H "Authorization: Bearer $JOERN_SERVER_AUTH_TOKEN" \
  -H 'Content-Type: application/json' \
  -d '{"query": "cpg.method.name.l"}'
```

The same applies to `/query` and `/result/<uuid>`. The websocket (`/connect`) doesn't require authentication, because it
only broadcasts the UUIDs of finished queries. You still need the token to fetch their results.

### Python client (cpgqls-client)

The server also accepts the token as basic auth password with any username, so the python client works as is:

```python
import os
from cpgqls_client import CPGQLSClient

client = CPGQLSClient("localhost:8080", auth_credentials=("joern", os.environ["JOERN_SERVER_AUTH_TOKEN"]))
```

Newer versions of the client also accept `auth_token="<token>"`, read `JOERN_SERVER_AUTH_TOKEN` if no credentials are
given, and support `https://` endpoints for servers behind a TLS reverse proxy.

### Browser-based frontends

The server refuses requests from browser origins unless you allow them with `--server-allowed-origin`, e.g.
`--server-allowed-origin https://joern.example.com`. The server doesn't send CORS headers, so a browser frontend has to
be served from the same origin as the API, e.g. via a reverse proxy, and its origin has to be allowed.

### Remote access and Docker

The server speaks plain HTTP, so tokens and basic auth credentials are sent unencrypted. Keep the default
`--server-host localhost` where possible. For remote access, put a TLS-terminating reverse proxy in front of the server
and allow the host name that clients use with `--server-allowed-host`.

If you bind to all interfaces (`--server-host 0.0.0.0`), clients can use any host name, so the `Host` check is
disabled unless you configure `--server-allowed-host`. Authentication is still required. For example, in Docker:

```bash
export JOERN_SERVER_AUTH_TOKEN=$(openssl rand -hex 32)
docker run --rm -it -p 127.0.0.1:8080:8080 -e JOERN_SERVER_AUTH_TOKEN \
  -v /tmp:/tmp -v $(pwd):/app:rw -w /app -t ghcr.io/joernio/joern:master \
  joern --server --server-host 0.0.0.0 --server-allowed-host localhost
```

### Disabling authentication

`--server-no-auth` restores the old behavior of not requiring authentication. Only use it in isolated environments:
anyone who can connect to the server can run arbitrary code as the user running Joern. The `Host`, `Origin` and
`Content-Type` checks stay active.

## New command line options

| Option | Description |
|--------|-------------|
| `--server-auth-token-file <file>` | Read the auth token from a file. Alternatively, set `JOERN_SERVER_AUTH_TOKEN`. |
| `--server-no-auth` | Disable authentication (dangerous). |
| `--server-allowed-host <host>` | Additional host name accepted in the `Host` header, `*` accepts any. May be given multiple times. |
| `--server-allowed-origin <origin>` | Browser origin allowed to send requests, e.g. `http://localhost:3000`. May be given multiple times. |
