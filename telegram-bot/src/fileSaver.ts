import fs from "fs/promises";
import path from "path";
import yaml from "js-yaml";
import { NoteData } from "./types";
import { config } from "./config";
import { formatDateTimeForFilename, logError, logInfo } from "./utils";
import { sub } from "date-fns/fp";

async function ensureDirectoryExists(dirPath: string): Promise<void> {
  try {
    await fs.access(dirPath);
    logInfo(`Directory already exists: ${dirPath}`);
  } catch (error: any) {
    if (error.code === "ENOENT") {
      logInfo(`Directory not found, creating: ${dirPath}`);
      try {
        await fs.mkdir(dirPath, { recursive: true });
        logInfo(`Successfully created directory: ${dirPath}`);
      } catch (mkdirError) {
        logError(`Failed to create directory: ${dirPath}`, mkdirError);
        throw new Error(`Could not create save directory: ${dirPath}`);
      }
    } else {
      logError(`Error accessing directory: ${dirPath}`, error);
      throw new Error(`Could not access save directory: ${dirPath}`);
    }
  }
}

export async function saveNoteToFile(noteData: NoteData): Promise<void> {
  const { date, time, summary, category, telegram_message_id, content } =
    noteData;

  // Ensure the save directory exists and is writable before proceeding
  await ensureDirectoryExists(config.saveDirectory);

  const wikilinkCategories = category.map((cat) => `[[${cat}]]`);

  const frontmatter = {
    summary,
    timestamp: `${date}T${time}`,
    category: wikilinkCategories,
    telegram_message_id,
  };

  const yamlFrontmatter = yaml.dump(frontmatter);
  const fileContent = `---
${yamlFrontmatter}---

${content}`;

  const timestamp = new Date(); // Use current time for filename generation
  const filename = `${formatDateTimeForFilename(timestamp)}.md`;
  const filePath = path.join(config.saveDirectory, filename);

  try {
    await fs.writeFile(filePath, fileContent, "utf8");
    logInfo(`Successfully saved note to: ${filePath}`);
    return filePath;
  } catch (error) {
    logError(`Failed to save note to file: ${filePath}`, error);
    // Decide if this error should propagate or be handled differently
    throw new Error(`Failed to write note file: ${error}`);
  }
}
