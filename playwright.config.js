import { defineConfig, devices } from "@playwright/test";

const url = "http://localhost:4173/letterclear/";

export default defineConfig({
  testDir: "e2e",
  use: {
    baseURL: url,
    // 別に用意した Chromium を使うときだけ指定する
    launchOptions: { executablePath: process.env.CHROMIUM_PATH },
  },
  webServer: { command: "vite preview --port 4173 --strictPort", url },
  projects: [
    { name: "phone", use: { ...devices["Pixel 7"], viewport: { width: 360, height: 640 } } },
    { name: "desktop", use: { ...devices["Desktop Chrome"] } },
  ],
});
