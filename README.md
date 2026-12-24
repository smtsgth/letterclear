# letterclear
単語を作り消すパズル

盤面のひらがなの駒をなぞって単語を作り、得点を競うブラウザゲームです。PureScript と Halogen で作っています。

今は最初の段階で、単語を消すと駒が落ちて補充され、得点が増えるところまで動きます。単語の一覧は仮のものです。作れる単語がなくなったときの自動終了、制限時間、ヒント、ルールの設定画面はまだありません。`rules.json` の `timeLimitSeconds` と `hints` は、書いてもまだ効きません。

## 動かし方

Node.js 22.12 以上が必要です。

```sh
npm ci
npm run dev      # 開発サーバー
npm run build    # dist/ に公開用のファイルを作る
npm test         # ルールのテスト
npm run e2e      # 画面のテスト(先に npm run build が必要)
npm run format   # 整形
```

## 値の調整

調整する値は `public/config/` の JSON にあります。変えても PureScript の再コンパイルは要りません。誤りがあると、ゲームは始まらず、ファイル名と項目名が画面に出ます。

| ファイル | 入れるもの |
| --- | --- |
| `rules.json` | 盤面の大きさ、補充の数、単語の長さ、得点の係数。`defaults` が初期値、`choices` が選べる値 |
| `tiles.json` | 駒の文字と出やすさ、小さい文字から大きい文字への対応表 |
| `ui.json` | 動きの時間、駒の大きさ、なぞったときに反応する範囲 |
| `text.json` | 画面に出す文言 |
| `dictionary.json` | 単語の一覧の場所と、その情報 |

色と余白は `src/style.css` の先頭にあります。

## 構成

- `src/Core/` ゲームのルール。画面、時計、ファイルを使わない純粋な関数だけで作る
- `src/App/` 設定と単語の一覧の読み込み
- `src/UI/` 画面と操作
- `public/dict/` 単語の一覧。1行1語で、文字コード順に並べる
