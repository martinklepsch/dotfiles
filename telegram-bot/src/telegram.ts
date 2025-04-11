import TelegramBot from "node-telegram-bot-api";
import fs from "fs/promises"; // Keep for mkdtemp
import path from "path";
import os from "os"; // Keep for tmpdir
import { config } from "./config";
import { handleUpdate } from "./messageHandler";
import { logError, logInfo, delay } from "./utils";

const bot = new TelegramBot(config.telegramBotToken);

// Keep track of the last processed update ID
let lastUpdateId = 0;

/**
 * Downloads a file from Telegram given its file_id.
 * @param fileId The file_id of the file to download.
 * @returns The path to the temporarily downloaded file.
 */
export async function downloadFile(fileId: string): Promise<string> {
  try {
    logInfo(`Getting file path for file_id: ${fileId}`);
    const file = await bot.getFile(fileId);
    if (!file.file_path) {
      throw new Error("File path not available from Telegram API.");
    }
    logInfo(`File path received: ${file.file_path}`);

    const downloadUrl = `https://api.telegram.org/file/bot${config.telegramBotToken}/${file.file_path}`;
    logInfo(`Downloading file from: ${downloadUrl}`);

    const response = await fetch(downloadUrl);
    if (!response.ok || !response.body) {
      // Include status code for better debugging
      throw new Error(
        `Failed to download file: ${response.status} ${response.statusText}`,
      );
    }

    // Create a unique temporary file path using Node's fs for mkdtemp
    const tempDir = await fs.mkdtemp(path.join(os.tmpdir(), "telegram-bot-"));
    const originalFileName = path.basename(file.file_path);
    // Try to keep the original extension if possible, otherwise default to .ogg (common for voice)
    const extension = path.extname(originalFileName) || ".ogg";
    const tempFilePath = path.join(tempDir, `audio_${Date.now()}${extension}`);

    logInfo(`Reading response body into buffer...`);
    // Read the response body as an ArrayBuffer first
    const fileBuffer = await response.arrayBuffer();

    logInfo(
      `Saving downloaded file (${fileBuffer.byteLength} bytes) temporarily to: ${tempFilePath}`,
    );

    // Write the buffer to the file
    await Bun.write(tempFilePath, fileBuffer);

    logInfo(`File downloaded successfully to ${tempFilePath}`);
    return tempFilePath;
  } catch (error) {
    logError(`Error downloading file ID ${fileId}:`, error);
    // Re-throw a more specific error message
    throw new Error(`Failed to download file from Telegram. Cause: ${error}`);
  }
}

/**
 * Starts the polling loop to fetch updates from Telegram.
 */
export async function startPolling(): Promise<void> {
  logInfo(
    `Starting Telegram polling for user ID: ${config.allowedTelegramUserId} with interval: ${config.telegramPollingIntervalMs}ms`,
  );

  while (true) {
    try {
      const updates = await bot.getUpdates({
        offset: lastUpdateId + 1,
        timeout: config.telegramPollingIntervalMs / 1000 - 5, // Use long polling, timeout slightly less than interval
        allowed_updates: ["message"], // Only interested in messages
      });

      if (updates.length > 0) {
        logInfo(`Received ${updates.length} new update(s).`);
        for (const update of updates) {
          // Process update
          await handleUpdate(update);
          // Add reaction to the message if it exists
          if (update.message) {
            const chatId = update.message.chat.id;
            const messageId = update.message.message_id;
            try {
              const reaction = [{ type: "emoji", emoji: "👍" }];
              // @ts-ignore
              await bot.setMessageReaction(chatId, messageId, {
                reaction: JSON.stringify(reaction),
              });
            } catch (error) {
              logError("Failed to send chat action:", error);
            }
          }

          // Update lastUpdateId to the highest ID processed
          lastUpdateId = Math.max(lastUpdateId, update.update_id);
        }
      } else {
        // Optional: Log when no updates are received during a poll cycle
        logInfo("No new updates.");
      }
    } catch (error: any) {
      logError("Error during Telegram polling:", error?.message || error);
      // Avoid spamming logs on persistent errors, wait before retrying
      await delay(5000); // Wait 5 seconds before the next poll attempt on error
    }

    // Wait for the configured interval before the next poll
    // Note: Long polling timeout handles waiting if no messages, but we still need
    // a delay between polls if messages *were* received or if an error occurred.
    // A small delay ensures we don't immediately poll again after processing.
    await delay(1000); // Short delay after processing or error before next poll cycle
  }
}

// Graceful shutdown handling (optional but recommended)
process.on("SIGINT", () => {
  logInfo("SIGINT received. Shutting down bot...");
  // Perform any cleanup here if necessary
  process.exit(0);
});

process.on("SIGTERM", () => {
  logInfo("SIGTERM received. Shutting down bot...");
  // Perform any cleanup here if necessary
  process.exit(0);
});
