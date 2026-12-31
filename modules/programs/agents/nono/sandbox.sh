HERE="$(realpath .)"
if [ "$HERE" = "/" ] || [ "$HERE" = "$HOME" ]; then
    echo "refusing to sandbox $HERE (too broad)"; exit 1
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

echo "Entering nono sandbox for $HERE"
exec nono run --profile @PROFILE@ --allow-cwd "${extra_args[@]}" -- \
    @TARGET@ "$@"
