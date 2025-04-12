import TelegramBot from "node-telegram-bot-api";
import fs from "fs/promises";
import path from "path";
import os from "os";
import { config } from "./config";
import { classifyAndTagText, transcribeAudio } from "./openai";
import { saveNoteToFile } from "./fileSaver";
import type { NoteData } from "./types";
import { formatDate, formatTime, logError, logInfo } from "./utils";
import { downloadFile } from "./telegram";

async function handleTextMessage(
  message: TelegramBot.Message,
  text: string,
): Promise<void> {
  logInfo(`Processing text message ID: ${message.message_id}`);
  const messageDate = new Date(message.date * 1000);

  try {
    const classificationResult = await classifyAndTagText(text);

    const noteData: NoteData = {
      date: formatDate(messageDate),
      time: formatTime(messageDate),
      type: "text",
      summary: classificationResult.summary,
      category: classificationResult.category,
      telegram_message_id: message.message_id,
      content: text,
    };

    await saveNoteToFile(noteData);
    logInfo(
      `Successfully processed and saved text message ID: ${message.message_id}`,
    );
  } catch (error) {
    logError(`Failed to process text message ID: ${message.message_id}`, error);
    console.error(error);
    // Save with fallback data if classification failed (handled in classifyAndTagText)
    // If saving failed, the error is thrown by saveNoteToFile
  }
}

async function handleAudioMessage(
  message: TelegramBot.Message,
  voice: TelegramBot.Voice,
): Promise<void> {
  logInfo(`Processing audio message ID: ${message.message_id}`);
  const messageDate = new Date(message.date * 1000);
  let tempAudioPath: string | null = null;

  try {
    // 1. Download audio file
    logInfo(`Downloading audio file for message ID: ${message.message_id}`);
    const fileId = voice.file_id;
    const downloadedFilePath = await downloadFile(fileId); // Assumes downloadFile returns the path
    tempAudioPath = downloadedFilePath;
    logInfo(`Audio file downloaded to: ${tempAudioPath}`);

    // 2. Transcribe audio
    const transcribedText = await transcribeAudio(tempAudioPath);
    logInfo(
      `Transcription result for message ID ${message.message_id}: ${transcribedText.substring(0, 50)}...`,
    );

    // 3. Classify transcribed text
    const classificationResult = await classifyAndTagText(transcribedText);

    // 4. Format and save note
    const noteData: NoteData = {
      date: formatDate(messageDate),
      time: formatTime(messageDate),
      type: "audio",
      summary: classificationResult.summary,
      category: classificationResult.category,
      telegram_message_id: message.message_id,
      content: transcribedText,
    };

    await saveNoteToFile(noteData);
    logInfo(
      `Successfully processed and saved audio message ID: ${message.message_id}`,
    );
  } catch (error) {
    logError(
      `Failed to process audio message ID: ${message.message_id}`,
      error,
    );

    // Attempt to save with fallback if transcription/classification failed
    const fallbackContent =
      error instanceof Error &&
      error.message.includes("Failed to transcribe audio")
        ? `Transcription failed: ${error.message}`
        : "Processing failed";

    const noteData: NoteData = {
      date: formatDate(messageDate),
      time: formatTime(messageDate),
      type: "audio",
      summary: "error, audio", // Fallback tags
      category: ["error"], // Fallback category
      telegram_message_id: message.message_id,
      content: fallbackContent,
    };

    try {
      await saveNoteToFile(noteData);
      logInfo(
        `Saved audio message ID ${message.message_id} with error information.`,
      );
    } catch (saveError) {
      logError(
        `Failed even to save fallback error note for message ID: ${message.message_id}`,
        saveError,
      );
    }
  } finally {
    // 5. Delete temporary audio file
    if (tempAudioPath) {
      try {
        await fs.unlink(tempAudioPath);
        logInfo(`Deleted temporary audio file: ${tempAudioPath}`);
      } catch (unlinkError) {
        logError(
          `Failed to delete temporary audio file: ${tempAudioPath}`,
          unlinkError,
        );
      }
    }
  }
}

export async function handleUpdate(update: TelegramBot.Update): Promise<void> {
  if (!update.message) {
    // Ignore updates that are not messages (e.g., channel posts, edited messages)
    return;
  }

  const message = update.message;

  // Ignore messages from other users
  if (message.from?.id !== config.allowedTelegramUserId) {
    logInfo(
      `Ignoring message from user ${message.from?.id} (allowed: ${config.allowedTelegramUserId})`,
    );
    return;
  }

  if (message.text) {
    await handleTextMessage(message, message.text);
  } else if (message.voice) {
    await handleAudioMessage(message, message.voice);
  } else {
    logInfo(
      `Ignoring non-text/non-voice message type for message ID: ${message.message_id}`,
    );
  }
}
