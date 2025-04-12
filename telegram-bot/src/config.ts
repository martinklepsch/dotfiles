import type { Config } from "./types";

function getEnvVariable(key: string, defaultValue?: string): string {
  const value = process.env[key] || defaultValue;
  if (value === undefined) {
    throw new Error(`Missing environment variable: ${key}`);
  }
  return value;
}

function getEnvVariableAsInt(key: string, defaultValue?: number): number {
  const valueStr = getEnvVariable(key, defaultValue?.toString());
  const valueInt = parseInt(valueStr, 10);
  if (isNaN(valueInt)) {
    throw new Error(`Invalid integer value for environment variable: ${key}`);
  }
  return valueInt;
}

function getSaveDirectory(): string {
  if (process.env.OBSIDIAN_DIR) {
    return `${process.env.OBSIDIAN_DIR}/_memos`;
  } else {
    return "./notes";
  }
}

export const config: Config = {
  telegramBotToken: getEnvVariable("TELEGRAM_BOT_TOKEN"),
  openaiApiKey: getEnvVariable("OPENAI_API_KEY"),
  allowedTelegramUserId: getEnvVariableAsInt("ALLOWED_TELEGRAM_USER_ID"),
  telegramPollingIntervalMs: getEnvVariableAsInt(
    "TELEGRAM_POLLING_INTERVAL_MS",
    30000,
  ),
  saveDirectory: getSaveDirectory(),
  openaiClassificationModel: getEnvVariable(
    "OPENAI_CLASSIFICATION_MODEL",
    "gpt-4o",
  ),
  openaiTranscriptionModel: getEnvVariable(
    "OPENAI_TRANSCRIPTION_MODEL",
    "whisper-1",
  ),
  classificationPrompt: `Analyze the following text and generate relevant categories and a summary.
    Output ONLY a JSON object with 'summary' and 'category' keys.`,
  openaiApiTimeoutMs: getEnvVariableAsInt("OPENAI_API_TIMEOUT_MS", 60000),
};

// Basic validation
if (!config.telegramBotToken) throw new Error("TELEGRAM_BOT_TOKEN is required");
if (!config.openaiApiKey) throw new Error("OPENAI_API_KEY is required");
if (!config.allowedTelegramUserId)
  throw new Error("ALLOWED_TELEGRAM_USER_ID is required");

console.log("Configuration loaded successfully.");
