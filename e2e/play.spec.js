import { expect, test } from "@playwright/test";

// 「ね」と「こ」だけの盤面にして、必ず「ねこ」を作れるようにする
async function openWithCats(page, rules = (value) => value) {
  await page.route("**/config/tiles.json", (route) =>
    route.fulfill({
      json: {
        script: "ひらがな",
        tiles: [
          { letter: "ね", weight: 1 },
          { letter: "こ", weight: 1 },
        ],
        enlarge: {},
      },
    }),
  );
  await page.route("**/dict/sample.txt", (route) => route.fulfill({ body: "ねこ\n" }));
  await page.route("**/config/rules.json", async (route) => {
    const response = await route.fetch();
    await route.fulfill({ json: rules(await response.json()) });
  });
  await page.goto("./");
  await expect(page.locator("#restart")).toBeEnabled();
}

// 「ね」と、その右隣か上隣の「こ」の、画面上の中心
async function findCat(page) {
  await page.waitForFunction(() => document.getAnimations().length === 0);
  return page.evaluate(() => {
    const tiles = [...document.querySelectorAll(".tile")].map((element) => {
      const box = element.getBoundingClientRect();
      return {
        letter: element.textContent,
        column: Number(element.dataset.column),
        row: Number(element.dataset.row),
        x: box.x + box.width / 2,
        y: box.y + box.height / 2,
      };
    });
    for (const from of tiles.filter((tile) => tile.letter === "ね"))
      for (const to of tiles.filter((tile) => tile.letter === "こ"))
        if (Math.abs(from.column - to.column) + Math.abs(from.row - to.row) === 1) return [from, to];
    throw new Error("ねこ がない");
  });
}

test("マウスでなぞって単語を消すと、得点が入り、駒が補充される", async ({ page }) => {
  await openWithCats(page);
  const [from, to] = await findCat(page);
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y);
  await expect(page.locator("#word")).toHaveText("ねこ");
  await page.mouse.up();
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#refill")).toHaveText("補充 残り28個");
  await expect(page.locator(".tile")).toHaveCount(30);
});

test("指でなぞって単語を消せる", async ({ page, isMobile }) => {
  test.skip(!isMobile, "タッチのある端末だけ");
  await openWithCats(page);
  const [from, to] = await findCat(page);
  const session = await page.context().newCDPSession(page);
  const touch = (type, points) => session.send("Input.dispatchTouchEvent", { type, touchPoints: points });
  await touch("touchStart", [{ x: from.x, y: from.y }]);
  await touch("touchMove", [{ x: (from.x + to.x) / 2, y: (from.y + to.y) / 2 }]);
  await touch("touchMove", [{ x: to.x, y: to.y }]);
  await touch("touchEnd", []);
  await expect(page.locator("#score")).toHaveText("40点");
});

test("タップで選んで単語を消せる。同じ単語は2度使えない", async ({ page }) => {
  await openWithCats(page);
  for (const message of ["「ねこ」 +40点", "「ねこ」は使用済みです"]) {
    const [from, to] = await findCat(page);
    await page.mouse.click(from.x, from.y);
    await page.mouse.click(to.x, to.y);
    await page.mouse.click(to.x, to.y);
    await expect(page.locator("#message")).toHaveText(message);
    await expect(page.locator("#restart")).toBeEnabled();
  }
  await expect(page.locator("#score")).toHaveText("40点");
});

test("盤面の大きさ、得点の係数、補充の有無を、設定ファイルだけで変えられる", async ({ page }) => {
  await openWithCats(page, (rules) => ({
    ...rules,
    defaults: { ...rules.defaults, board: { columns: 4, rows: 4 }, refill: 0 },
    score: { exponent: 1, coefficient: 7 },
  }));
  await expect(page.locator(".tile")).toHaveCount(16);
  const [from, to] = await findCat(page);
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y);
  await page.mouse.up();
  await expect(page.locator("#score")).toHaveText("14点");
  await expect(page.locator(".tile")).toHaveCount(14);
});

test("設定に誤りがあれば、始めずにファイル名と項目名を出す", async ({ page }) => {
  await page.route("**/config/ui.json", (route) => route.fulfill({ json: { vanishMs: "速い" } }));
  await page.goto("./");
  await expect(page.locator("#failure")).toContainText("config/ui.json の vanishMs");
  await expect(page.locator("#board")).toHaveCount(0);
});

test("横スクロールなしで収まり、駒は48px以上", async ({ page }) => {
  await page.goto("./");
  await expect(page.locator(".tile")).toHaveCount(30);
  const size = await page.evaluate(() => ({
    overflow: document.documentElement.scrollWidth - document.documentElement.clientWidth,
    tile: document.querySelector(".tile").offsetWidth,
  }));
  expect(size.overflow).toBe(0);
  expect(size.tile).toBeGreaterThanOrEqual(48);
});
