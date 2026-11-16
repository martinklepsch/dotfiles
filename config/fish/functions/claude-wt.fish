function claude-wt --description 'Create a dated git worktree for Claude Code'
    if test (count $argv) -lt 1
        echo "Usage: claude-wt <slug>"
        return 1
    end

    set -l slug $argv[1]
    set -l date_prefix (date +%Y-%m-%d)
    set -l branch_name "$date_prefix-$slug"
    set -l git_root (git rev-parse --show-toplevel)
    set -l worktree_path (dirname $git_root)/$branch_name
    set -l source_dir (pwd)

    git worktree add -b $branch_name $worktree_path
    or return 1

    echo "Created worktree at $worktree_path on branch $branch_name"

    # Copy .env and .env.local files preserving relative paths
    for env_file in (find . -name ".env" -o -name ".env.local" 2>/dev/null | grep -v node_modules)
        set -l target_file "$worktree_path/$env_file"
        mkdir -p (dirname $target_file)
        cp $env_file $target_file
        echo "Copied $env_file"
    end

    cd $worktree_path
    echo "Installing dependencies..."
    bun install
    
    echo "Starting Claude..."
    claude
end
