# Deploying the RunInformath server on Ubuntu

These files put the server of `RunInformath -server` (see `doc/server.md`) on the internet on an
Ubuntu machine (22.04 or 24.04):

| file | what it is |
|---|---|
| `pack.sh` | run on your own machine: makes `out/informath-deploy.tar.gz` of the committed source, the compiled grammars, and extra symbol tables |
| `install.sh` | run on the server as root: installs or updates everything below |
| `informath.service` | the systemd service, with few rights (see Security) |
| `nginx.conf` | nginx in front of the server: HTTPS (certbot), size and rate limits, timeouts, security headers |

The service reads its flags from `/etc/default/informath`, which `install.sh` writes at the first install.

## What you need

- An Ubuntu machine with a public address, which you reach with ssh and sudo. The server takes about
  500 MB of memory when it runs, but building it takes 4 GB and some GB of disk (GHC and the libraries).
  On a smaller machine, add swap for the build, or build elsewhere (see Building elsewhere).
- A DNS name (e.g. `informath.example.org`) pointing to the machine, for the HTTPS certificate.
- Ports 80 and 443 open to the internet (in the cloud provider's firewall too, if it has one).

## Installing

On your own machine, in the Informath directory, after committing what you want to deploy (`pack.sh`
takes `HEAD`) and with up-to-date grammars (`make full_grammar`):

```
deploy/pack.sh                                   # only the tables of share/
deploy/pack.sh ../mathlib-informath/definitions.dkgf ../mathlib-informath/mathlib.dkgf
scp out/informath-deploy.tar.gz you@server:
```

The tables given to `pack.sh` are added to the page's menu, where anyone can read and search them.

On the server:

```
tar xzf informath-deploy.tar.gz
sudo informath/deploy/install.sh --domain=informath.example.org --email=you@example.org
```

The first time takes long: stack installs GHC and builds the libraries (about 30 to 60 minutes). At the
end, the script sends a translation through nginx and prints the page's address.

To try it before the DNS name works, use `--no-tls` and the machine's address in place of the name
(`--domain=203.0.113.5`); then run `install.sh` again with the name and `--email`.

## If the first install fails

These files were written on macOS and have not yet been tried on Ubuntu (the archive's build and the
server's run from the installed files were tested on macOS). Where to look:

- `journalctl -u informath -n 50`: why the service does not start. The likeliest cause is a restriction of
  `informath.service` that the program does not get along with; a system call refused by
  `SystemCallFilter` shows as an "Operation not permitted" error. Comment the line out in
  `/etc/systemd/system/informath.service`, then `sudo systemctl daemon-reload && sudo systemctl restart informath`,
  and tell what the error was, so that `deploy/informath.service` can be fixed.
- `sudo nginx -t`: errors in the nginx configuration.
- certbot's errors: mostly the DNS name not yet pointing to the machine, or port 80 closed in the cloud
  provider's firewall.
- The build: memory (add swap) or missing system libraries (`apt-get install` the one named in the error).

## Updating

The same again: `deploy/pack.sh`, `scp`, unpack, `install.sh` with the same options. GHC and the
libraries are kept, so only Informath is built again (some minutes); then it replaces the files and
restarts the service. `/etc/default/informath` is kept: if the new
archive has new tables, add them to `-symboltable-menu` there.

## Settings

`/etc/default/informath` (after a change: `sudo systemctl restart informath`):

```
INFORMATH_FLAGS="-port=8080 -timeout=15 -max-jobs=2 -max-input=250000 -formalisms=none -public-url=https://informath.example.org -symboltable-menu=..."
```

- `-timeout=15`: the time limit of a request, in seconds; nginx waits 30 at most.
- `-max-jobs=2`: translations at a time; more get "the server is busy". With more processor cores, more
  jobs can run (the service may use two cores: `CPUQuota=200%`).
- `-max-input=250000`: the largest request, in characters of the request (in nginx: `client_max_body_size 256k`).
- `-formalisms=none`: no Agda, Lean or Rocq input; see below before enabling it.
- Any flag of `RunInformath` given here holds for all requests (e.g. `-to-lang=Fre` as the default language,
  `-base-menu=...`).

The limits of nginx are in `/etc/nginx/sites-available/informath` (rewritten by `install.sh`, so change
`deploy/nginx.conf` instead): 20 translations a minute per client address (more in bursts of 10), 120 other
requests a minute, 8 connections at a time.

## Looking at it

```
systemctl status informath
journalctl -u informath -f              # the requests: method, path, flags (not the input)
sudo tail -f /var/log/nginx/access.log  # with the client addresses
```

The log of the service has the flags and entries of each request, but not the input. nginx's log has the
client addresses; Ubuntu's logrotate deletes it after 14 days.

## Security

What anyone on the internet can do is run translations with the grammar: the server accepts only the
flags of `RunInformath` that do not read or write files, and the symbol tables and base modules of its
menus. Against what remains:

- **The service** (`informath.service`) runs as a user made at each start (`DynamicUser`), who can write
  nothing but its own `/tmp`, sees no home directories, has no capabilities, cannot make connections
  outside this machine (`IPAddressDeny=any`), and has at most 3 GB of memory, two cores, and 64 processes.
  If a request makes it use more memory, the kernel kills it and systemd starts it again (in some seconds).
- **The server** listens on 127.0.0.1 only, accepts only requests of its own page (`-public-url`, Origin
  and Host checks), limits time, size and jobs, and keeps no data between requests.
- **nginx** adds HTTPS, limits the size of requests and their rate per client, closes slow connections
  (10 seconds for the request), and sends security headers (a Content Security Policy that allows scripts
  from the page itself, and MathJax from cdn.jsdelivr.net for `-to-html-doc` output).
- **The firewall** (ufw) lets in ssh, 80 and 443 only. `install.sh` allows ssh at the ports where `sshd`
  listens, and 22; if you use another port with socket activation, allow it first (`sudo ufw allow <port>/tcp`).
- Ubuntu installs its security updates by itself (unattended-upgrades); certbot renews the certificate.
- **What the page shows:** the server's request for the page's settings (`/info`) gives the paths of the
  symbol table files (`/opt/informath/app/...`), and the tables given to `pack.sh` can be read and searched
  by anyone.
- **The program itself** is not hardened against every input: a request could find a parse that takes
  long (cut by the time limit) or much memory (cut by the service's limit). Rate limits keep one client
  from doing it often.

### Agda, Lean and Rocq input

It is off (`-formalisms=none`), and it is better kept off on a public server: checking a source file
runs the type checker, which can be made to use any amount of time and memory, and in Lean and Rocq it can
run programs; the server's filter of keywords (`doc/server.md`, Safety) is a denylist, not a proof. If
you still want it, for a small group of users:

- install the tools as on your own machine (Python 3, and Agda, Lean or Rocq with what `scripts/agda`,
  `scripts/lean`, `scripts/rocq` need), where the service can read and run them;
- copy `scripts/` to `/opt/informath/app/` (`install.sh` does not), and give the service a writable home
  for the tools' caches in `informath.service`: `CacheDirectory=informath` and
  `Environment=HOME=/var/cache/informath PATH=<the tools>:/usr/bin:/bin`;
- add `-formalisms=lean` (or `agda`, `rocq`) to `/etc/default/informath`, and better protect the page with
  a password in nginx (`auth_basic`).

The service's limits (no network, memory, processes, time) hold for the tools too.

## Building elsewhere

To build on another machine with the same Ubuntu version (e.g. a larger one, or in a container):

```
stack build informath:exe:RunInformath --copy-bins --local-bin-path .
```

and then on the server `install.sh --binary=<that RunInformath> ...`, which needs no build tools. A
binary built on macOS does not run on Linux.

## Taking it away

```
sudo systemctl disable --now informath
sudo rm /etc/systemd/system/informath.service /etc/default/informath
sudo rm /etc/nginx/sites-enabled/informath /etc/nginx/sites-available/informath && sudo systemctl reload nginx
sudo rm -r /opt/informath && sudo userdel informath-build
```
