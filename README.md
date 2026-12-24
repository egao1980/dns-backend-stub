# dns-backend-stub

A pure-Lisp DNS stub resolver for
[dns-protocol](https://github.com/egao1980/dns-protocol): it asks the
configured name servers over UDP ([io-socket](https://github.com/egao1980/io-protocol)),
and over TCP when an answer comes back truncated. Loading it sets
`dns-protocol:*dns-resolver*` to a resolver that reads the system settings on
first use.

```lisp
(asdf:load-system "dns-backend-stub")
(dns-protocol:resolve "example.com" :mx)
(dns-protocol:resolve "example.com" :a
                      :resolver (dns-backend-stub:make-stub-resolver
                                 :nameservers '("9.9.9.9" ("192.0.2.53" . 5353))
                                 :timeout 2 :attempts 3))
```

## Settings

| OS | Source |
|----|--------|
| Linux, macOS, BSD | `/etc/resolv.conf` (`nameserver`, `search`, `domain`, `options ndots: timeout: attempts: rotate use-vc`) |
| Windows | `GetNetworkParams` (iphlpapi): DNS servers and the primary domain |

`system-resolver-config`, `read-resolv-conf`, `parse-resolv-conf` return a
`resolver-config`. With no server listed, 127.0.0.1 is used, as the C library
does. Link-local servers with a zone index (`fe80::1%en0`) are skipped.

`make-stub-resolver` takes `:config` and overrides: `:nameservers :search
:ndots :timeout :attempts :rotate :use-tcp`, plus `:edns` (default T),
`:udp-size` (1232), `:lifetime` (a bound for one query, all tries included) and
`:cache` (`nil`, `t` or a `dns-protocol:dns-cache`, *0.3.0*). `:search`,
`:rotate` and `:use-tcp` win when given, NIL included (`:search nil` drops the
resolv.conf search list). `:edns` and `:udp-size` apply to every query
`resolve` sends (through dns-protocol's `resolver-make-query`).

## Behaviour

A `stub-resolver` is a dns-protocol `server-resolver` *(0.3.0)*: the failover,
retries, rotation, lifetime, search list, the response check and the
`dns-exchange-failed` restarts are dns-protocol's; this backend reads them
from its config and does the exchange (UDP, TCP fallback, EDNS-less retry).

- Each attempt goes through the server list; `timeout` bounds one try,
  `lifetime` the whole query.
- The UDP socket is connected to the server and the reply must match the
  query id and question; anything else (spoofed, stale, garbage) is dropped.
  A reply without a question is taken only with FORMERR, NOTIMP, SERVFAIL or
  REFUSED and no answer or authority records.
- Query ids come from a CSPRNG (dns-protocol 0.4.0, secrets-protocol); loading
  the stub loads `crypto-backend-ironclad`, the secrets backend.
- TC set → the same query over TCP. A query over 512 octets goes over TCP.
- SERVFAIL, REFUSED, NOTIMP, FORMERR → the next server; that server is not
  asked again. If no server gives a usable answer, the last error response is
  returned and `resolve` signals its condition.
- FORMERR / NOTIMP to an EDNS query → asked once more without EDNS.
- Nothing answered → `dns-timeout`; other failures → `dns-no-nameservers`
  with each server's error.
- Search list as resolv.conf: a name with a final dot is tried alone; with at
  least `ndots` dots it is tried first, then with each search domain.

Runs on SBCL, CCL, ECL and ABCL (io-socket 0.9.1 has UDP on all four); CI tests each. ECL: IPv4 servers only (no IPv6 datagram sockets there). On Windows the adapter configuration is read on SBCL only.

## Tests

A loopback server in the tests (UDP and TCP on one port of 127.0.0.1) serves a
small zone and misbehaves on purpose: drops, truncation, wrong ids, garbage,
SERVFAIL, no EDNS. Live queries through the system settings run only with
`DNS_LIVE_TESTS=1`.

## Not yet

- An OS resolver backend (getaddrinfo / res_query / DnsQuery_W), DoH / DoT.
- Windows: per-adapter servers and the search list from the registry.

## Changes

- 0.3.0: on dns-protocol's `server-resolver`; own failover loop and response check dropped; `stub-resolver-lifetime` gone, use `resolver-lifetime` (#7). `:cache` (#12). Needs dns-protocol 0.9.0.
- 0.2.0: a reply with no question section is no longer accepted with NOERROR, NXDOMAIN or records (#8). Needs dns-protocol 0.4.0; depends on `crypto-backend-ironclad` for query ids.
- 0.1.2: CCL, ECL, ABCL (needs io-socket 0.9.1); resolv.conf read as ISO-8859-1 by its portable name (ABCL has no `:latin-1`).
- 0.1.1: `resolve` uses the resolver's `:edns` / `:udp-size` (#3); an explicit NIL for `:search`, `:rotate`, `:use-tcp` overrides resolv.conf (#4). Needs dns-protocol 0.2.0.
- 0.1.0: first release.
