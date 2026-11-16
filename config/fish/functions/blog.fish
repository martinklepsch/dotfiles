function blog
  # Get current date in YYYY-MM-DD format
set current_date (date "+%Y-%m-%d")

# Define the file path using the current date
set file_path "/Users/martinklepsch/code/03-personal/martinklepsch.org/src/content/posts/$current_date.md"

# Check if the directory exists and create it if needed
set dir_path (dirname $file_path)
if not test -d $dir_path
    mkdir -p $dir_path
end

# Open the file in VS Code
cursor -n "/Users/martinklepsch/code/03-personal/martinklepsch.org" $file_path
end
