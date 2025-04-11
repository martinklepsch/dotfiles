function cmd-duration
    # Get the duration in milliseconds from $CMD_DURATION
    set -l duration $CMD_DURATION
    
    # If no duration is provided, exit early
    if test -z "$duration"
        echo "No command duration available"
        return 1
    end
    
    # Convert to different units
    set -l ms (math $duration % 1000)
    set -l s (math "floor($duration / 1000) % 60")
    set -l m (math "floor($duration / 60000) % 60")
    set -l h (math "floor($duration / 3600000)")
    
    # Build the human-readable string
    set -l result ""
    
    # Only include hours if there are any
    if test $h -gt 0
        set result "$h"h
    end
    
    # Only include minutes if there are any or if hours are shown
    if test $m -gt 0 -o $h -gt 0
        set result "$result$m"m
    end
    
    # Only include seconds if there are any or if higher units are shown
    if test $s -gt 0 -o $m -gt 0 -o $h -gt 0
        set result "$result$s"s
    end
    
    # Always include milliseconds if this is the only unit
    if test -z "$result"
        echo "$ms"ms
    else
        echo "$result $ms"ms
    end
end
