# letterclear
単語を作り消すパズル

盤面のひらがなの駒で単語を作り、得点を競うブラウザゲームです。PureScript と Halogen で作っています。

操作は「ルールの設定」で3つから選べます。

- **なぞる:** 縦横斜めに隣り合う駒をつないで単語を作る
- **自動判定:** 上下左右の隣の駒と入れ替え、縦か横に3文字以上の単語を並べる。落ちてきた駒でも単語が並べば続けて消える
- **置く:** 手持ちの5個から1つ選んで空きマスに置き、縦か横に3文字以上の単語を作る

制限時間、駒の補充、盤面の大きさ、単語の最短の長さ、ヒントの回数も選べます。記録(ルールの組み合わせごとに上位5回)、途中の状態、設定は、ブラウザの中だけに保存します。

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
```

## 値の調整

調整する値は `public/config/` の JSON にあります。変えても PureScript の再コンパイルは要りません。誤りがあると、ゲームは始まらず、ファイル名と項目名が画面に出ます。

| ファイル | 入れるもの |
| --- | --- |
| `rules.json` | 盤面の大きさ、補充の数、単語の長さ、得点の係数、残す記録の数、操作ごとの決まり。`defaults` が初期値、`choices` が選べる値 |
| `tiles.json` | 駒の文字と出やすさ、小さい文字から大きい文字への対応表 |
| `ui.json` | 動きの時間、駒の大きさ、なぞったときに反応する範囲、効果音の高さと音量 |
| `text.json` | 画面に出す文言 |
| `dictionary.json` | 単語の一覧の場所と、その情報 |

色と余白は `src/style.css` の先頭にあります。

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
