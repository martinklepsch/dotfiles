# Telegram Obsidian Bot

This bot listens to messages from a specific Telegram user, processes text and audio messages (transcribing audio with Whisper), classifies and tags the content using OpenAI's Chat Completions API, and saves the results as Markdown files with YAML frontmatter in a local directory.

## Setup

1.  Clone the repository.
2.  Install dependencies: `bun install`
3.  Create a `.env` file based on `.env.example` and fill in your API keys, user ID, and desired configuration.
4.  Create the notes directory specified in your `.env` file (e.g., `mkdir notes`).
5.  Run the bot: `bun run src/index.ts`
