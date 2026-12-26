# letterclear
単語を作り消すパズル「ことばつなぎ」

盤面のひらがなの駒で単語を作り、得点を競うブラウザゲームです。PureScript と Halogen で作っています。

操作は「ルールの設定」で3つから選べます。

- **なぞる:** 縦横斜めに隣り合う駒をつないで単語を作る
- **自動判定:** 上下左右の隣の駒と入れ替え、縦か横に3文字以上の単語を並べる。落ちてきた駒でも単語が並べば続けて消える
- **置く:** 手持ちの5個から1つ選んで空きマスに置き、縦か横に3文字以上の単語を作る。補充を「なし」にすると、手持ちの代わりに、好きなひらがなを選んで決まった数だけ置ける

制限時間、駒の補充、盤面の大きさと形(長方形、凸、凹、でこぼこ)、単語の最短の長さ、ヒントの回数も選べます。記録(ルールの組み合わせごとに上位5回)、途中の状態、設定は、ブラウザの中だけに保存します。

## 動かし方

Node.js 22.12 以上が必要です。

```sh
npm ci
npm run dev      # 開発サーバー
npm run build    # dist/ に公開用のファイルを作る
npm test         # ルールのテスト
npm run e2e      # 画面のテスト(先に npm run build が必要)
npm run format   # 整形
npm run simulate -- trace 100   # 自動で100回遊び、手数と得点を測る(trace、swap、place)
npm run simulate -- swap 100 1 bumpy 2 30   # 最初の種、形、大きさ(choices.board の番号)、補充の数
```

## 値の調整

調整する値は `public/config/` の JSON にあります。変えても PureScript の再コンパイルは要りません。誤りがあると、ゲームは始まらず、ファイル名と項目名が画面に出ます。

| ファイル | 入れるもの |
| --- | --- |
| `rules.json` | 盤面の大きさと形、補充の数、単語の長さ、得点の係数、残す記録の数、操作ごとの決まり。`defaults` が初期値、`choices` が選べる値 |
| `tiles.json` | 駒の文字と出やすさ、小さい文字から大きい文字への対応表、文字を選ぶ一覧の並び |
| `ui.json` | 動きの時間、駒の大きさ、なぞったときに反応する範囲 |
| `sound.json` | 楽器の音色、効果音、曲、音量。`musicVolume` と `effectVolume` はつまみを最大にしたときの大きさ、`musicStep` と `effectStep` はつまみの初期値 |
| `backgrounds.json` | 背景の名前、色、絵柄のファイル。先頭が初期値。絵柄は `public/backgrounds/` の SVG |
| `designs.json` | 駒の柄の名前、地の色、絵柄のファイル。先頭が初期値。絵柄は `public/designs/` の SVG |
| `text.json` | 画面に出す文言 |
| `dictionary.json` | 単語の一覧の場所と、その情報 |

盤面の形は `rules.json` の `shapes` に、上の段から「/」で区切り、マスを「#」、欠けた所を「.」で描きます。`choices.board` の大きさごとに1つ要ります。

`modes.place.lettersPerGap` は、補充なしの「置く」で置ける文字の数を、最初の空きマス1つ当たりで決めます。1 なら空きマスと同じ数です。

色と余白は `src/style.css` の先頭に、題名、ボタン、盤面の飾りは `src/decor/` の SVG にあります。

### 書体

駒の文字は明朝体、それ以外は丸ゴシックの Zen Maru Gothic です。`npm run dev` と `npm run build` は、`public/config/` にある文字だけを取り出した小さなフォントを `src/fonts/` に作ります。公開した後の `dist/config/` だけを書き換えて新しい漢字を足すと、その字は端末の書体で出ます。

### 音

音のファイルはなく、`sound.json` の譜面と音色から計算で作ります。譜面の書き方は次のとおりです。

- `A4:2` は A4(440Hz)を2拍。長さを省くと1拍。`C#5` や `Eb4` のように半音も書ける
- `A4+E5` は和音、`-` は休み、`|` は読みやすくするための区切り
- 短いパートは、最も長いパートが終わるまで繰り返す。長さがちょうど割り切れないと誤りになる

曲の `repeat` は、順に流すときに続けて繰り返す回数です。「さくらさくら」は日本古謡、ほかの9曲はこのゲームのために作ったものです。音色の `kind` は、弦(`string`)、笛(`wind`)、皮(`drum`)、木と金属(`struck`)で、計算は `src/UI/Synth.js` にあります。

## 構成

- `src/Core/` ゲームのルール。画面、時計、ファイルを使わない純粋な関数だけで作る
- `src/App/` 設定と単語の一覧の読み込み、ブラウザへの保存
- `src/UI/` 画面と操作
- `src/Tools/` 単語の一覧の作成と、自動プレイ
- `public/dict/` 単語の一覧と、元の辞書のライセンス。1行1語で、文字コード順に並べる。`easy.txt` は、ヒントで先に選ぶやさしい語で、手で選んでいる
- `dict/exclude.txt` 単語の一覧に入れない語

## 単語の一覧

[SudachiDict](https://github.com/WorksApplications/SudachiDict) core の普通名詞の読みから作っています。ライセンスと加工の内容は [NOTICE](NOTICE) にあります。

除外する語を足したときや、辞書の版を変えるときは、SudachiDict の `small_lex.csv` と `core_lex.csv` を用意して作り直します。

```sh
npm run dict -- small_lex.csv core_lex.csv
```

最後に出る文字ごとの回数は、`tiles.json` の `weight` に使います。
