import OpenAI from "openai";
import { config } from "./config";
import { AIClassificationResult } from "./types";
import { logError, logInfo, retryAsync } from "./utils";
import fs from "fs";
import { is } from "date-fns/locale";

const openai = new OpenAI({
  apiKey: config.openaiApiKey,
});

const openrouter = new OpenAI({
  baseURL: "https://openrouter.ai/api/v1",
  apiKey: config.openrouterApiKey,
});

export async function transcribeAudio(audioFilePath: string): Promise<string> {
  logInfo(`Transcribing audio file: ${audioFilePath}`);
  try {
    const transcription = await retryAsync(
      async () => {
        // Ensure the file exists before attempting to create a read stream
        if (!fs.existsSync(audioFilePath)) {
          throw new Error(`Audio file not found at path: ${audioFilePath}`);
        }
        const fileStream = fs.createReadStream(audioFilePath);
        return await openai.audio.transcriptions.create(
          {
            file: fileStream,
            model: config.openaiTranscriptionModel,
          },
          {
            timeout: config.openaiApiTimeoutMs,
          },
        );
      },
      { retries: 3, delayMs: 1000 }, // Retry 3 times with exponential backoff starting at 1s
    );
    logInfo("Audio transcription successful.");
    return transcription.text;
  } catch (error: any) {
    logError(
      "Audio transcription failed after retries.",
      error?.message || error,
    );
    throw new Error(
      `Failed to transcribe audio: ${error?.message || "Unknown error"}`,
    ); // Re-throw a clean error
  }
}

export async function classifyAndTagText(
  text: string,
): Promise<AIClassificationResult> {
  logInfo("Classifying and tagging text...");
  try {
    const completion = await retryAsync(
      async () =>
        openrouter.chat.completions.create(
          {
            model: config.openaiClassificationModel,
            messages: [
              { role: "system", content: config.classificationPrompt },
              { role: "user", content: text },
            ],
            response_format: { type: "json_object" }, // Ensure response is JSON
            temperature: 0.2, // Lower temperature for more deterministic output
          },
          {
            timeout: config.openaiApiTimeoutMs,
          },
        ),
      { retries: 3, delayMs: 1000 }, // Retry 3 times with exponential backoff starting at 1s
    );

    const content = completion.choices[0]?.message?.content;
    if (!content) {
      throw new Error("OpenAI classification returned empty content.");
    }

    logInfo("Raw classification response: " + content); // Log the raw response

    try {
      let temp = JSON.parse(content);
      const isShortNote = text.length < 200;
      const result: AIClassificationResult = {
        summary: isShortNote ? text : temp.summary,
        category: Array.isArray(temp.category)
          ? temp.category
          : [temp.category],
      };
      logInfo(
        `Classification successful. Summary: ${result.summary}, Category: ${result.category}`,
      );
      return result;
    } catch (parseError) {
      logError(
        "Failed to parse OpenAI classification JSON response.",
        parseError,
      );
      logError("Raw response content:", content); // Log the problematic content
      throw new Error("Failed to parse classification response from OpenAI.");
    }
  } catch (error: any) {
    logError(
      "AI classification and tagging failed after retries.",
      error?.message || error,
    );
    // Return fallback values as per spec
    return {
      summary: "not available",
      category: ["uncategorized"],
    };
  }
}
