function kill-port --description "Kill the process(es) listening on a given TCP port"
    if test (count $argv) -eq 0
        echo "Usage: kill-port <PORT>" >&2
        return 1
    end

    set -l port $argv[1]
    set -l pids (lsof -ti tcp:$port)

    if test -z "$pids"
        echo "No process listening on port $port" >&2
        return 1
    end

    echo "Killing process(es) on port $port: $pids"
    kill $pids
end
