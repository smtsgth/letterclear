// 駒以外の文字に使う丸ゴシックから、画面に出る文字だけを取り出し、小さなフォントを作る。
import { mkdir, readdir, readFile, writeFile } from "node:fs/promises";
import subsetFont from "subset-font";

const config = "public/config/";
const source = "node_modules/@expo-google-fonts/zen-maru-gothic/";
const target = "src/fonts/";

const range = (first, last) => Array.from({ length: last - first + 1 }, (_, n) => String.fromCodePoint(first + n)).join("");

const texts = await Promise.all((await readdir(config)).map((name) => readFile(config + name, "utf8")));
// 英数字と記号、かな。漢字は設定ファイルにあるものだけ
const letters = range(0x20, 0x7e) + range(0x3000, 0x30ff) + texts.join("");

await mkdir(target, { recursive: true });
for (const [weight, file] of [
  ["500", "500Medium/ZenMaruGothic_500Medium.ttf"],
  ["700", "700Bold/ZenMaruGothic_700Bold.ttf"],
]) {
  const font = await subsetFont(await readFile(source + file), letters, { targetFormat: "woff2" });
  await writeFile(`${target}maru-${weight}.woff2`, font);
}
