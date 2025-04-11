import { format } from "date-fns"; // Assuming date-fns is installed or available

export function getTimestamp(): string {
  const date = new Date();
  return format(date, "yyyy-MM-dd HH:mm:ss.SSS");
}

export function logError(message: string, error?: any): void {
  console.error(
    `[${getTimestamp()}] ERROR: ${message}`,
    error
      ? `
Details: ${JSON.stringify(error, null, 2)}`
      : "",
  );
}

export function logInfo(message: string): void {
  console.log(`[${getTimestamp()}] INFO: ${message}`);
}

export function delay(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

export function formatDate(date: Date): string {
  return format(date, "yyyy-MM-dd");
}

export function formatTime(date: Date): string {
  return format(date, "HH:mm:ss");
}

export function formatDateTimeForFilename(date: Date): string {
  return format(date, "yyyy-MM-dd 'at' HH.mm");
}

export async function retryAsync<T>(
  fn: () => Promise<T>,
  options: { retries: number; delayMs: number },
): Promise<T> {
  let lastError: any;
  for (let i = 0; i < options.retries; i++) {
    try {
      return await fn();
    } catch (error) {
      lastError = error;
      logInfo(
        `Operation failed. Retrying in ${options.delayMs * 2 ** i}ms... (Attempt ${i + 1}/${options.retries})`,
      );
      await delay(options.delayMs * 2 ** i);
    }
  }
  logError(`Operation failed after ${options.retries} retries.`);
  throw lastError; // Rethrow the last error encountered
}
