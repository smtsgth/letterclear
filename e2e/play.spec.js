import { expect, test } from "@playwright/test";

// 使う文字と単語を絞って、狙った単語を必ず作れるようにする
async function open(page, { letters, words, rules = (value) => value }) {
  await page.route("**/config/tiles.json", (route) =>
    route.fulfill({
      json: {
        script: "ひらがな",
        tiles: letters.map((letter) => ({ letter, weight: 1 })),
        enlarge: {},
      },
    }),
  );
  await page.route("**/dict/words.txt", (route) => route.fulfill({ body: words.join("\n") }));
  await page.route("**/config/rules.json", async (route) => {
    const response = await route.fetch();
    await route.fulfill({ json: rules(await response.json()) });
  });
  await page.goto("./");
}

async function openWithCats(page, rules) {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"], rules });
  await page.locator("#start").click();
  await expect(page.locator("#restart")).toBeEnabled();
}

const settled = (page) => page.waitForFunction(() => document.getAnimations().length === 0);

const readTiles = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".tile")].map((element) => {
      const box = element.getBoundingClientRect();
      return {
        letter: element.textContent,
        column: Number(element.dataset.column),
        row: Number(element.dataset.row),
        x: box.x + box.width / 2,
        y: box.y + box.height / 2,
      };
    }),
  );

const isNext = (a, b) => Math.abs(a.column - b.column) + Math.abs(a.row - b.row) === 1;

// 上下左右に隣り合う「ね」と「こ」
async function findCat(page) {
  await settled(page);
  const tiles = await readTiles(page);
  for (const from of tiles.filter((tile) => tile.letter === "ね"))
    for (const to of tiles.filter((tile) => tile.letter === "こ")) if (isNext(from, to)) return [from, to];
  throw new Error("ねこ がない");
}

async function drag(page, from, to) {
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y);
  await page.mouse.up();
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

test("操作を自動判定に変え、入れ替えて単語を消せる", async ({ page }) => {
  await open(page, { letters: ["ね", "こ", "と"], words: ["ねこと"] });
  await page.locator("#open-rules").click();
  await page.getByLabel("自動判定").check();
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("自動判定");
  await page.locator("#start").click();
  await settled(page);

  // 隣と入れ替えると、一直線に「ねこと」が並ぶ2つの駒を探す
  const tiles = await readTiles(page);
  const at = (column, row) => tiles.find((tile) => tile.column === column && tile.row === row);
  const lined = (a, b) => {
    const letter = (tile) => (tile === a ? b.letter : tile === b ? a.letter : tile?.letter);
    return tiles.some(({ column, row }) =>
      [[1, 0], [0, -1]].some(([dx, dy]) =>
        [..."ねこと"].every((wanted, n) => letter(at(column + dx * n, row + dy * n)) === wanted),
      ),
    );
  };
  const [from, to] = tiles
    .flatMap((a) => tiles.filter((b) => isNext(a, b)).map((b) => [a, b]))
    .find(([a, b]) => lined(a, b));
  await drag(page, from, to);
  await expect(page.locator("#score")).toHaveText("90点");
  // 使える単語は1つだけなので、もう作れる入れ替えはない
  await expect(page.getByRole("dialog")).toContainText("もう作れません");
  await expect(page.getByRole("dialog")).toContainText("ねこと");
});

test("操作を置くに変え、タップでも引きずっても置ける", async ({ page }) => {
  await open(page, { letters: ["ね"], words: ["ねねね"], rules: (rules) => ({
    ...rules,
    modes: { ...rules.modes, place: { ...rules.modes.place, filledRatio: 0 } },
  }) });
  await page.locator("#open-rules").click();
  await page.getByLabel("置く", { exact: true }).check();
  await page.locator("#close-rules").click();
  await page.locator("#start").click();
  const board = await page.locator("#board").boundingBox();
  const cell = (column) => ({ x: board.x + (board.width / 5) * (column + 0.5), y: board.y + 10 });
  const hand = page.locator(".hand-tile");
  await expect(hand).toHaveCount(5);

  await hand.nth(1).click();
  await page.mouse.click(cell(0).x, cell(0).y);
  await expect(page.locator(".tile")).toHaveCount(1);
  await expect(page.locator("#restart")).toBeEnabled();

  for (const column of [1, 2]) {
    const box = await hand.nth(0).boundingBox();
    await drag(page, { x: box.x + 20, y: box.y + 20 }, cell(column));
    await expect(page.locator("#restart")).toBeEnabled();
  }
  await expect(page.locator("#score")).toHaveText("90点");
  await expect(page.locator(".tile")).toHaveCount(0);
  await expect(hand).toHaveCount(5);
  await expect(page.locator("#refill")).toHaveText("補充 残り27個");
});

test("自分で終わると結果が出て、タイトルへ戻れる", async ({ page }) => {
  await openWithCats(page);
  const [from, to] = await findCat(page);
  await drag(page, from, to);
  await expect(page.locator("#restart")).toBeEnabled();
  await page.locator("#quit").click();
  await page.locator("#no").click();
  await page.locator("#quit").click();
  await page.locator("#yes").click();
  await expect(page.locator("#result")).toHaveText("40点");
  await page.locator("#to-title").click();
  await expect(page.locator("#start")).toBeVisible();
});

test("設定に誤りがあれば、始めずにファイル名と項目名を出す", async ({ page }) => {
  await page.route("**/config/ui.json", (route) => route.fulfill({ json: { moveMs: "速い" } }));
  await page.goto("./");
  await expect(page.locator("#failure")).toContainText("config/ui.json の moveMs");
  await expect(page.locator("#board")).toHaveCount(0);
});

for (const control of ["なぞる", "自動判定", "置く"])
  test(`${control}の画面が、スクロールなしで収まり、駒は48px以上`, async ({ page }) => {
    await page.goto("./");
    await page.locator("#open-rules").click();
    await page.getByLabel(control, { exact: true }).check();
    await page.locator("#close-rules").click();
    await page.locator("#start").click();
    await expect(page.locator(".tile").first()).toBeVisible();
    const size = await page.evaluate(() => {
      const root = document.documentElement;
      return {
        overflowX: root.scrollWidth - root.clientWidth,
        overflowY: root.scrollHeight - root.clientHeight,
        tile: document.querySelector(".tile").offsetWidth,
      };
    });
    expect(size.overflowX).toBe(0);
    expect(size.overflowY).toBe(0);
    expect(size.tile).toBeGreaterThanOrEqual(48);
  });
