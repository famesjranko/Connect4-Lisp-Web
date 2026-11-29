# Lisp web server reference

The Lisp web app uses SBCL, Hunchentoot, and Redis. The
[root README](../README.md) has the Compose quick start.

## Configuration

These are the defaults in [the server](../web-server.lisp) and
[the Redis adapter](../src/redis.lisp). The
[Compose file](../docker-compose.yml) overrides some values.

| Variable | Default | Purpose |
| --- | --- | --- |
| `PORT` | 8080 | HTTP port |
| `LISP_AI_DEPTH` | 3 | Default search depth |
| `LISP_AI_MAX_DEPTH` | 6 | Maximum requested search depth |
| `LISP_AI_THREADS` | 4 | Parallel search worker count |
| `REDIS_HOST` | redis | Redis hostname |
| `REDIS_PORT` | 6379 | Redis port |
| `MAX_GAME_SLOTS` | 4 | Maximum concurrent games |
| `HEARTBEAT_TTL_SECONDS` | 90 | Game key lifetime, refreshed by heartbeats |
| `INACTIVITY_TTL_SECONDS` | 1800 | Browser idle timeout, after which the browser stops sending heartbeats |
| `RATE_LIMIT_REQUESTS` | 10 | Requests allowed per rate limit window |
| `RATE_LIMIT_WINDOW` | 10 | Rate limit window in seconds |

## API

Send request bodies as JSON. Create a game first and use its returned token
to identify it in later requests. Columns are numbered 0–6 in the API.

| Route | Method | Request fields |
| --- | --- | --- |
| `/api/new-game` | POST | Optional `depth` and `aiFirst` |
| `/api/move` | POST | `token`, `column` |
| `/api/game` | DELETE or POST | `token` |
| `/api/heartbeat` | POST | `token` |
| `/api/debug` | POST | `token` |
| `/api/health` | GET | None |

For example, send `{"depth":4,"aiFirst":false}` to `/api/new-game`,
then send `{"token":"<returned token>","column":3}` to `/api/move`.
The create response includes `token`, `board`, `status`, and `turn`. A move
response includes the updated `board` and `status`. When the computer replies
it also includes `aiMove`, `aiScores`, and `evaluations`.

The health endpoint reports `status`, `version`, the Redis connection
status, active and maximum game counts, and the heartbeat and inactivity
settings.

| HTTP status | Error code | Meaning |
| --- | --- | --- |
| 400 | `invalid_column`, `column_full` | The requested drop is invalid. |
| 404 | `game_not_found` | The token is missing, invalid, or expired. |
| 405 | `method_not_allowed` | The route rejects the request method. |
| 409 | `game_over` | The game has already ended. |
| 429 | `rate_limited` | The request limit for this IP has been reached. |
| 503 | `slots_full` | All game slots are in use. |

Redis stores game boards and metadata in hashes under `game:{token}`.
The `games:active` set tracks allocated slots. Slot allocation cleans stale
entries, checks capacity, and claims a slot in one Redis script.
Redis key expiry follows the heartbeat TTL once heartbeats stop.
