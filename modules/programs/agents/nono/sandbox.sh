HERE="$(realpath .)"
# Paseo's global provider-snapshot probe starts an RPC session
# from $HOME (and its --version probe from /). Refusing those
# cwds killed the probe; granting them via --allow-cwd would
# hand the sandbox the whole home (workdir is readwrite).
# Instead, sandbox without --allow-cwd: the profile's own
# grants (~/.pi, /tmp) still cover a catalog/state probe.
broad=0
if [ "$HERE" = "/" ] || [ "$HERE" = "$HOME" ]; then
    broad=1
    echo "warning: sandboxing $HERE without --allow-cwd (too broad to grant)" >&2
fi

# Expose git metadata for linked worktrees, where .git is a
# file pointing outside $HERE (e.g. Paseo worktrees under
# ~/.paseo/worktrees). Grant the worktree-specific gitdir and
# the shared commondir read-write so status/commit/push work.
# Note: commondir/objects is shared by design across worktrees;
# other worktrees' checkouts, indexes and HEADs stay ungranted.
# No-op for plain checkouts / non-repos.
extra_args=()
if [ -f "$HERE/.git" ]; then
    gitdir="$(sed -n 's/^gitdir: *//p' "$HERE/.git" | head -1)"
    case "$gitdir" in /*) ;; *) gitdir="$HERE/$gitdir" ;; esac
    gitdir="$(realpath -m "$gitdir")"
    if [ -d "$gitdir" ]; then
        extra_args+=(--allow "$gitdir")
        if [ -f "$gitdir/commondir" ]; then
            common="$(sed -n '1p' "$gitdir/commondir")"
            case "$common" in /*) ;; *) common="$gitdir/$common" ;; esac
            common="$(realpath -m "$common")"
            [ -d "$common" ] && [ "$common" != "$gitdir" ] \
                && extra_args+=(--allow "$common")
        fi
    fi
fi

# Localhost services handed to pi by the daemon: generated
# --extension files (e.g. the Paseo tool bridge, when
# daemon.tools.enabled, embedding a baseUrl + bearer token)
# and --mcp-config files (http MCP servers carry a url).
# Extract every localhost port from those argv-supplied
# files, host-side, and grant connect to just those ports
# for this run (kernel Landlock V4+). Only argv-supplied
# files are scanned, not extensions pi discovers itself.
# No-op when no localhost URL is present. Never log the
# files: they may contain tokens.
# Outbound connect only; a service needing to listen or
# connect back would need --listen-port/--open-port.
granted_ports=()
prev=""
for arg in "$@"; do
    case "$arg" in
        --extension=*|--mcp-config=*) cand="${arg#*=}" ;;
        *) if [ "$prev" = "--extension" ] || [ "$prev" = "--mcp-config" ]; then cand="$arg"; else cand=""; fi ;;
    esac
    if [ -n "$cand" ] && [ -f "$cand" ]; then
        while IFS= read -r port; do
            case "$port" in ''|*[!0-9]*) continue ;; esac
            seen=0
            for p in "${granted_ports[@]:-}"; do [ "$p" = "$port" ] && seen=1; done
            if [ "$seen" -eq 0 ]; then
                granted_ports+=("$port")
                extra_args+=(--allow-connect-port "$port")
            fi
        done < <(grep -oE '(https?|wss?)://(127\.0\.0\.1|localhost):[0-9]+' "$cand" | cut -d: -f3 | sort -u)
    fi
    prev="$arg"
done

# Banner to stderr: stdout carries the child's protocol
# (e.g. pi's JSONL RPC), where a stray line is an invalid frame.
echo "Entering nono sandbox for $HERE" >&2
nono_args=(run --profile @PROFILE@)
[ "$broad" -eq 0 ] && nono_args+=(--allow-cwd)
exec nono "${nono_args[@]}" "${extra_args[@]}" -- \
    @TARGET@ "$@"
