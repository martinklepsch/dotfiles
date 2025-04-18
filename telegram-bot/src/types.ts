export interface AIClassificationResult {
  summary: string;
  category: string[];
}

export interface NoteData {
  date: string;
  time: string;
  type: "text" | "audio";
  summary: string;
  category: string[];
  telegram_message_id: number;
  content: string;
}

export interface Config {
  telegramBotToken: string;
  openrouterApiKey: string;
  openaiApiKey: string;
  allowedTelegramUserId: number;
  telegramPollingIntervalMs: number;
  saveDirectory: string;
  openaiClassificationModel: string;
  openaiTranscriptionModel: string;
  classificationPrompt: string; // Content read from prompt.md
  openaiApiTimeoutMs: number;
}
