function personal-services
  pushd ~/etc
  switch $argv[1]
    case attach
      # Check if Overmind is running before trying to connect
      if not test -e .overmind.sock
        echo "Overmind is not running. Start it first." >&2
        return 1
      end
      overmind connect

    case quit stop
      # Check if Overmind is running before trying to connect
      if not test -e .overmind.sock
        echo "Overmind is not running. Start it first." >&2
        return 1
      end
      overmind quit

    case start '' # Default action (no args or 'start'): ensure Overmind is running
      if not test -e .overmind.sock
        overmind start -D
      end
    case '*' # Handle unknown arguments
      echo "Usage: personal-services [start | attach | quit]" >&2
      return 1
  end
  popd
end
