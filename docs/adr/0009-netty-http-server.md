---
status: accepted
---

# The HTTP server is our own adapter over Netty

An app's HTTP server is `NettyServer`, which runs http4s routes over Netty. It
replaces http4s Ember. Routes, middleware and apps do not change: they still see
http4s requests and responses.

Recorded for FEL-789.

## Why

Ember used about 60% of the CPU of a query that does nothing. HTTP is only the
transport of commands and queries, so that CPU is better left to handlers.

On December 31, 2026, prototypes ran the same app with one CPU and
`-XX:TieredStopAtLevel=1`, as the app image does. Requests per second:

| | empty query | read one row | command |
| --- | --- | --- | --- |
| Ember 0.23.38 | 3,071 | 2,243 | 855 |
| http4s-netty 0.7.5 | 1,747 | 1,478 | 746 |
| Helidon 4.3.2, own adapter | 3,775 | 2,694 | 1,047 |
| Blaze 0.23.19 | 4,095 | 2,764 | 980 |
| Netty, own adapter | 4,876 | 3,101 | 1,091 |

**An adapter of our own.** http4s-netty runs on the same Netty and was the
slowest: it turns each message into reactive streams. Blaze is the fastest
server to use as it comes, but lost up to a quarter of the commands with two
CPUs.

**Netty was already in every app**, through the AWS SDK. The adapter uses the
version that the SDK brings, for all of Netty's modules.

## Consequences

- We own the code between Netty and http4s: framing, timeouts, shutdown and
  WebSockets. `NettyServerSpec` checks it on raw sockets.
- A Netty security release matters to every app, not only to those that use S3.
- A request with a body of up to 64 KB reaches the app, and the log, once the
  body is in. An upload cut off before that leaves no `in-request` line.
- The server speaks HTTP/1.1 and WebSocket. The proxy in front of an app speaks
  TLS and HTTP/2.
- `AppWebSocket` is in an `org.http4s` package, because http4s shows the
  WebSocket in a response only to its own code. An http4s upgrade may break it,
  and then it does not compile.
