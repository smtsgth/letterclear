import { expect, test } from "@playwright/test";

// 使う文字と単語を絞って、狙った単語を必ず作れるようにする
async function open(page, { letters, words, rules = (value) => value }) {
  await page.route("**/config/tiles.json", (route) =>
    route.fulfill({
      json: {
        script: "ひらがな",
        tiles: letters.map((letter) => ({ letter, weight: 1 })),
        enlarge: {},
        keyboard: [{ label: "すべて", rows: [letters.join("")] }],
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

// 初めての操作なら、先に遊び方が開く
async function begin(page) {
  await page.locator("#start").click();
  await page.locator("#close").click();
}

const choose = (page, group, label) =>
  page.getByRole("group", { name: group }).getByLabel(label, { exact: true }).check();

const press = async (page, ...ids) => {
  for (const id of ids) await page.locator(`#${id}`).click();
};

async function makeCat(page) {
  const [from, to] = await findCat(page);
  await drag(page, from, to);
}

async function openWithCats(page, rules) {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"], rules });
  await begin(page);
  await expect(page.locator("#pause")).toBeEnabled();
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
    await expect(page.locator("#pause")).toBeEnabled();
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
  await page.getByLabel("自動判定", { exact: true }).check();
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("自動判定");
  await begin(page);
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
  await begin(page);
  const board = await page.locator("#board").boundingBox();
  const cell = (column) => ({ x: board.x + (board.width / 5) * (column + 0.5), y: board.y + 10 });
  const hand = page.locator(".hand-tile");
  await expect(hand).toHaveCount(5);

  await hand.nth(1).click();
  await page.mouse.click(cell(0).x, cell(0).y);
  await expect(page.locator(".tile")).toHaveCount(1);
  await expect(page.locator("#pause")).toBeEnabled();

  for (const column of [1, 2]) {
    const box = await hand.nth(0).boundingBox();
    await drag(page, { x: box.x + 20, y: box.y + 20 }, cell(column));
    await expect(page.locator("#pause")).toBeEnabled();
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
  await expect(page.locator("#pause")).toBeEnabled();
  await press(page, "pause", "quit", "no", "quit", "yes");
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
    await choose(page, "操作", control);
    await choose(page, "制限時間", "3分");
    await page.locator("#close-rules").click();
    await begin(page);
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

test("時間切れになると、なぞっている途中の文字列を1度だけ判定して終わる", async ({ page }) => {
  await openWithCats(page, (rules) => ({
    ...rules,
    defaults: { ...rules.defaults, timeLimitSeconds: 3, refill: "unlimited" },
    choices: { ...rules.choices, timeLimitSeconds: [null, 3] },
  }));
  await expect(page.locator("#time")).toContainText("残り 0:0");
  await expect(page.locator("#refill")).toHaveText("補充 無制限");
  const [from, to] = await findCat(page);
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y);
  await expect(page.getByRole("dialog")).toContainText("時間切れです");
  await expect(page.locator("#result")).toHaveText("40点");
  await page.mouse.up();
  await expect(page.locator("#result")).toHaveText("40点");
});

test("中断している間は、時計が止まり、盤面が見えない", async ({ page }) => {
  await openWithCats(page, (rules) => ({ ...rules, defaults: { ...rules.defaults, timeLimitSeconds: 60 } }));
  await page.locator("#pause").click();
  const left = await page.locator("#time").textContent();
  await page.waitForTimeout(1300);
  await expect(page.locator("#time")).toHaveText(left);
  await expect(page.locator(".cover")).toHaveCSS("background-color", "rgb(125, 26, 34)");
  await page.locator("#back").click();
  await expect(page.locator("#time")).not.toHaveText(left);
});

test("別のアプリに切り替えると、時間のあるプレイは中断する", async ({ page }) => {
  await openWithCats(page, (rules) => ({ ...rules, defaults: { ...rules.defaults, timeLimitSeconds: 60 } }));
  await page.evaluate(() => {
    Object.defineProperty(document, "visibilityState", { value: "hidden" });
    document.dispatchEvent(new Event("visibilitychange"));
  });
  await expect(page.getByRole("dialog")).toContainText("中断しています");
});

test("補充の無制限は、制限時間があるときだけ選べる", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-rules").click();
  const unlimited = page.getByRole("group", { name: "駒の補充" }).getByLabel("無制限");
  await expect(unlimited).toBeDisabled();
  await expect(page.locator("#refill")).toContainText("制限時間があるときだけ");
  await choose(page, "制限時間", "2分");
  await unlimited.check();
  await expect(page.locator("#summary")).toContainText("駒の補充 無制限");
  await choose(page, "制限時間", "なし");
  await expect(page.locator("#summary")).toContainText("駒の補充 30個");
  await choose(page, "盤面", "4×4");
  await page.reload();
  await expect(page.locator("#summary")).toContainText("4×4");
});

test("ヒントは作れる単語の最初の2文字を光らせ、使うと回数が減る", async ({ page }) => {
  await openWithCats(page);
  await expect(page.locator("#hint")).toHaveText("ヒント(3)");
  await page.locator("#hint").click();
  await expect(page.locator("#hint")).toHaveText("ヒント(2)");
  expect((await page.locator(".tile.hinted").allTextContents()).sort()).toEqual(["こ", "ね"]);
  await expect(page.locator("#hint")).toBeDisabled();
  await makeCat(page);
  await expect(page.locator("#hint")).toBeEnabled();
  await expect(page.locator(".tile.hinted")).toHaveCount(0);
});

test("閉じて開き直しても、続きから遊べる。新しく始めるときは確かめる", async ({ page }) => {
  await openWithCats(page);
  await makeCat(page);
  // 駒が動いている間に閉じても、消した単語は残る
  await page.reload();
  await page.locator("#resume").click();
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#refill")).toHaveText("補充 残り28個");
  await press(page, "pause", "to-title", "start", "no", "start", "yes");
  await expect(page.locator("#score")).toHaveText("0点");
});

test("記録は、終わると残り、開き直しても見え、設定から消せる", async ({ page }) => {
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#pause")).toBeEnabled();
  await press(page, "pause", "quit", "yes");
  await expect(page.locator("#new-best")).toBeVisible();
  await page.locator("#again").click();
  await expect(page.locator("#best")).toHaveText("最高 40点");
  // 最初からやり直した分は、記録しない
  await makeCat(page);
  await expect(page.locator("#pause")).toBeEnabled();
  await press(page, "pause", "restart", "yes");
  await expect(page.locator("#score")).toHaveText("0点");
  await page.reload();
  await expect(page.locator("#records li")).toHaveCount(1);
  await expect(page.locator("#records li")).toContainText("40点(1語、最長は「ねこ」)");
  await press(page, "open-prefs", "clear-records", "no", "clear-records", "yes");
  await expect(page.getByRole("dialog")).toContainText("記録を消しました");
  await page.locator("#close").click();
  await expect(page.locator("#records li")).toHaveCount(0);
});

test("遊び方は、その操作で初めて遊ぶときだけ自動で開く。プレイ中に開くと中断に戻る", async ({ page }) => {
  await openWithCats(page);
  await press(page, "pause", "how-to");
  await expect(page.getByRole("dialog").last()).toContainText("なぞって単語を作ります");
  await press(page, "close", "to-title", "start", "yes");
  await expect(page.locator("#pause")).toBeVisible();
  await expect(page.getByRole("dialog")).toHaveCount(0);
});

// 鳴らした音の数を window.notes に数える
const countNotes = (page) =>
  page.addInitScript(() => {
    window.notes = 0;
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...rest) {
      window.notes++;
      return start.apply(this, rest);
    };
  });
const notes = (page) => page.evaluate(() => window.notes);

test("効果音の入と切を覚える", async ({ page }) => {
  await page.addInitScript(() => localStorage.getItem("letterclear.prefs") ?? localStorage.setItem("letterclear.prefs", '{"settings":null,"sound":true,"seenHowTo":[],"music":"off"}'));
  await countNotes(page);
  await openWithCats(page);
  const before = await notes(page);
  expect(before).toBeGreaterThan(0);
  await makeCat(page);
  await expect(page.locator("#pause")).toBeEnabled();
  const after = await notes(page);
  expect(after).toBeGreaterThan(before);
  await press(page, "pause", "prefs");
  await choose(page, "効果音", "切");
  await press(page, "close", "restart", "yes");
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
  expect(await notes(page)).toBe(after);
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: "効果音" }).getByLabel("切")).toBeChecked();
});

test("曲は最初に触れたときに始まり、選んだ曲を覚える", async ({ page }) => {
  await countNotes(page);
  await page.goto("./");
  await expect(page.getByRole("heading", { name: "ことばつなぎ" })).toBeVisible();
  expect(await notes(page)).toBe(0);
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: "音楽" }).getByLabel("順に流す")).toBeChecked();
  await expect.poll(() => notes(page)).toBeGreaterThan(0);
  await choose(page, "音楽", "切");
  const stopped = await notes(page);
  // 曲の続きを予約する間隔より長く待つ
  await page.waitForTimeout(1200);
  expect(await notes(page)).toBe(stopped);
  await choose(page, "音楽", "祭りばやし");
  await expect.poll(() => notes(page)).toBeGreaterThan(stopped);
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: "音楽" }).getByLabel("祭りばやし")).toBeChecked();
});

test("保存できない環境や、壊れた保存があっても遊べる", async ({ page }) => {
  await page.addInitScript(() => {
    localStorage.setItem("letterclear.prefs", "{");
    localStorage.setItem("letterclear.game", '{"state":1}');
    Storage.prototype.setItem = () => {
      throw new Error("保存できない");
    };
  });
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
});

test("盤面の形を選ぶと、欠けたマスは描かれず、駒も入らない", async ({ page }) => {
  await open(page, { letters: ["ね", "こ"], words: ["ねこ"] });
  await page.locator("#open-rules").click();
  await choose(page, "盤面の形", "凸");
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("5×6 凸");
  await begin(page);
  await settled(page);
  // 上の2段は、左右の端が欠けている
  const corners = (list) => list.filter(({ column, row }) => (column === 0 || column === 4) && row >= 4);
  const tiles = await readTiles(page);
  expect(tiles).toHaveLength(26);
  expect(corners(tiles)).toHaveLength(0);
  await expect(page.locator(".cell")).toHaveCount(26);
});

async function openFree(page, rules) {
  await open(page, { letters: ["ね", "こ"], words: ["ねねね"], rules });
  await page.locator("#open-rules").click();
  await choose(page, "操作", "置く");
  await choose(page, "駒の補充", "なし");
  await choose(page, "制限時間", "3分");
  await page.locator("#close-rules").click();
  await begin(page);
}

test("補充なしの置く操作は、好きな文字を選び直して置け、単語になると消える", async ({ page }) => {
  await openFree(page, (rules) => ({
    ...rules,
    modes: { ...rules.modes, place: { ...rules.modes.place, filledRatio: 0, lettersPerGap: 0.2 } },
  }));
  await expect(page.locator(".hand-tile")).toHaveCount(0);
  await expect(page.locator("#refill")).toHaveText("あと6個");
  const board = await page.locator("#board").boundingBox();
  const write = async (column, ...letters) => {
    await page.mouse.click(board.x + (board.width / 5) * (column + 0.5), board.y + 10);
    await expect(page.locator("#confirm")).toBeDisabled();
    for (const letter of letters) await page.locator(".key", { hasText: letter }).click();
    await expect(page.locator(".draft")).toHaveText(letters.at(-1));
    await page.locator("#confirm").click();
    await expect(page.locator("#keys")).toHaveCount(0);
  };
  await write(0, "こ", "ね");
  await expect(page.locator(".tile")).toHaveText(["ね"]);
  await expect(page.locator("#pause")).toBeEnabled();
  await write(1, "ね");
  await expect(page.locator("#pause")).toBeEnabled();
  await write(2, "ね");
  await expect(page.locator("#score")).toHaveText("90点");
  await expect(page.locator(".tile")).toHaveCount(0);
  await expect(page.locator("#refill")).toHaveText("あと3個");
  // 使った単語は、もう消えない。決めた数を置くと終わる
  for (const column of [0, 1, 2]) {
    await expect(page.locator("#pause")).toBeEnabled();
    await write(column, "ね");
  }
  await expect(page.locator("#result")).toHaveText("90点");
});

test("文字の一覧は、選んだマスを隠さず、スクロールなしで収まり、濁点の文字に切り替えられる", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-rules").click();
  await choose(page, "操作", "置く");
  await choose(page, "駒の補充", "なし");
  await choose(page, "制限時間", "3分");
  await page.locator("#close-rules").click();
  await begin(page);
  await expect(page.locator("#refill")).toHaveText("あと15個");
  const taken = new Set((await readTiles(page)).map(({ column, row }) => `${column},${row}`));
  const board = await page.locator("#board").boundingBox();
  for (let row = 0; row < 6; row++) {
    const column = [0, 1, 2, 3, 4].find((n) => !taken.has(`${n},${row}`));
    if (column === undefined) continue;
    const point = { x: board.x + (board.width / 5) * (column + 0.5), y: board.y + (board.height / 6) * (5.5 - row) };
    await page.mouse.click(point.x, point.y);
    const keys = await page.locator("#keys").boundingBox();
    const cell = await page.locator(".draft").boundingBox();
    expect(cell.y + cell.height <= keys.y + 1 || cell.y >= keys.y + keys.height - 1).toBe(true);
    await page.locator("#stop-writing").click();
    await expect(page.locator("#keys")).toHaveCount(0);
  }
  const [column, row] = [0, 1, 2, 3, 4].flatMap((c) => [0, 1, 2, 3, 4, 5].map((r) => [c, r])).find((p) => !taken.has(p.join()));
  await page.mouse.click(board.x + (board.width / 5) * (column + 0.5), board.y + (board.height / 6) * (5.5 - row));
  await expect(page.locator(".key")).toHaveCount(45);
  await page.locator(".turn").click();
  await expect(page.locator(".key")).toHaveCount(25);
  await page.locator(".key", { hasText: "ぱ" }).click();
  await expect(page.locator(".draft")).toHaveText("ぱ");
  const overflow = await page.evaluate(() => [document.documentElement.scrollHeight - innerHeight, document.documentElement.scrollWidth - innerWidth]);
  expect(overflow).toEqual([0, 0]);
});

test("背景を選ぶと変わり、開き直しても残る", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-prefs").click();
  await expect(page.locator("#background input")).toHaveCount(11);
  const picture = () => page.locator("#backdrop").evaluate((element) => getComputedStyle(element).backgroundImage);
  expect(await picture()).toBe("none");
  await choose(page, "背景", "青海波");
  expect(await picture()).toContain("data:image/svg+xml");
  await expect(page.locator("#backdrop")).toHaveCSS("background-color", "rgb(23, 64, 107)");
  await page.reload();
  await expect(page.locator("#backdrop")).toHaveCSS("background-color", "rgb(23, 64, 107)");
});

test("駒の柄を選ぶと変わり、開き直しても残る。取り混ぜでは駒ごとに違う", async ({ page }) => {
  await openWithCats(page);
  const faces = () =>
    page.locator(".tile > span").evaluateAll((all) => [...new Set(all.map((one) => getComputedStyle(one).backgroundImage))]);
  const first = await faces();
  expect(first).toHaveLength(1);
  await press(page, "pause", "prefs");
  await expect(page.locator("#design input")).toHaveCount(6);
  await choose(page, "駒の柄", "波");
  const second = await faces();
  expect(second).toHaveLength(1);
  expect(second).not.toEqual(first);
  await choose(page, "駒の柄", "取り混ぜ");
  expect(await faces()).toHaveLength(5);
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: "駒の柄" }).getByLabel("取り混ぜ")).toBeChecked();
});

test("音楽と効果音の音量を変えられ、開き直しても残る", async ({ page }) => {
  await page.addInitScript(() => {
    window.gains = [];
    const connect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function (...rest) {
      if (this instanceof GainNode) window.gains.push(this);
      return connect.apply(this, rest);
    };
  });
  await countNotes(page);
  await page.goto("./");
  await page.locator("#open-prefs").click();
  // 最初につながる GainNode が、曲全体の音量
  const music = () => page.evaluate(() => window.gains[0].gain.value);
  await expect.poll(music).toBeCloseTo(0.3);
  await page.getByLabel("音楽の音量").fill("0");
  await expect.poll(music).toBeCloseTo(0);
  await page.getByLabel("音楽の音量").fill("10");
  await expect.poll(music).toBeCloseTo(0.6);
  await choose(page, "音楽", "切");
  const before = await notes(page);
  await page.getByLabel("効果音の音量").fill("9");
  await expect.poll(() => notes(page)).toBeGreaterThan(before);
  const after = await notes(page);
  await page.getByLabel("効果音の音量").fill("0");
  await page.waitForTimeout(100);
  expect(await notes(page)).toBe(after);
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByLabel("音楽の音量")).toHaveValue("10");
  await expect(page.getByLabel("効果音の音量")).toHaveValue("0");
});

test("駒は明朝体、それ以外は丸ゴシックで出る", async ({ page }) => {
  await openWithCats(page);
  const family = (selector) => page.locator(selector).first().evaluate((element) => getComputedStyle(element).fontFamily);
  expect(await family("#score")).toContain("Zen Maru Gothic");
  expect(await family("#word")).toContain("Zen Maru Gothic");
  expect(await family("#pause")).toContain("Zen Maru Gothic");
  expect(await family(".tile > span")).not.toContain("Zen Maru Gothic");
  const loaded = await page.evaluate(async () => {
    await document.fonts.ready;
    return [...document.fonts].map((font) => font.status);
  });
  expect(loaded).toEqual(["loaded", "loaded"]);
});
