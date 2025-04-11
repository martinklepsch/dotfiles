import { config } from "./config"; // Load config early to catch missing env vars
import { startPolling } from "./telegram";
import { logError, logInfo } from "./utils";
import fs from "fs/promises";

async function initialize() {
  logInfo("Initializing Telegram Bot...");

  // Ensure the save directory exists before starting polling
  try {
    await fs.access(config.saveDirectory);
    logInfo(`Save directory found: ${config.saveDirectory}`);
  } catch (error: any) {
    if (error.code === "ENOENT") {
      logInfo(
        `Save directory not found, attempting to create: ${config.saveDirectory}`,
      );
      try {
        await fs.mkdir(config.saveDirectory, { recursive: true });
        logInfo(`Successfully created save directory: ${config.saveDirectory}`);
      } catch (mkdirError) {
        logError(
          `FATAL: Failed to create save directory: ${config.saveDirectory}. Please check permissions and path.`,
          mkdirError,
        );
        process.exit(1);
      }
    } else if (error.code === "EACCES") {
      logError(
        `FATAL: No write permission for save directory: ${config.saveDirectory}. Please check permissions.`,
        error,
      );
      process.exit(1);
    } else {
      logError(
        `FATAL: Error accessing save directory: ${config.saveDirectory}`,
        error,
      );
      process.exit(1);
    }
  }

  // Start the bot's polling mechanism
  await startPolling();
}

initialize().catch((error) => {
  logError("Unhandled error during initialization or polling:", error);
  process.exit(1);
});
