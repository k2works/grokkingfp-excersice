# Grokking Functional Programming - TypeScript Effect 版

本シリーズは「Grokking Functional Programming」（Michał Płachta 著）の学習コンパニオンとして、関数型プログラミングの概念を TypeScript と [Effect](https://effect.website/) を使って解説します。コードは Effect 4.x を対象にしています。

---

## 対象読者

- JavaScript/TypeScript の経験があり、関数型プログラミングに興味がある開発者
- Effect を学びたいが、FP の概念から理解したい方
- 型安全な FP の適用方法を知りたいフロントエンド/バックエンドエンジニア

---

## なぜ TypeScript と Effect か？

```plantuml
@startuml
!theme plain

rectangle "TypeScript + Effect の利点" {
  card "静的型付け" as t1
  card "型付きエラー" as t2
  card "依存の型表現" as t3
  card "構造化並行性" as t4
}

note right of t1
  コンパイル時エラー検出
end note

note right of t2
  Effect<A, E, R> の E
end note

note right of t3
  Effect<A, E, R> の R
end note

note right of t4
  Fiber と Scope
end note

@enduml
```

Effect は、型安全なアプリケーションを組み立てるための TypeScript ライブラリです。中心にある `Effect<A, E, R>` 型は「`R` を必要とし、`E` で失敗するか `A` で成功する計算の記述」を表します。データ型（`Option`、`Result`）、`Stream`、並行処理、リソース管理、依存性注入が 1 つのパッケージ `effect` にまとまっています。

---

## 記事一覧

### [Part I: 関数型プログラミングの基礎](part-1.md)

関数型プログラミングの基本概念を学びます。

| 章 | トピック |
|----|----------|
| 第1章 | 命令型 vs 関数型、TypeScript 基本構文 |
| 第2章 | 純粋関数、副作用の排除、テストの容易さ |

**キーワード**: 純粋関数、参照透過性、副作用、`pipe`

---

### [Part II: 関数型スタイルのプログラミング](part-2.md)

イミュータブルなデータ操作と高階関数を学びます。

| 章 | トピック |
|----|----------|
| 第3章 | イミュータブルデータ、readonly な配列 |
| 第4章 | 高階関数、Array の map/filter/reduce、Order |
| 第5章 | flatMap、Option.all |

**キーワード**: イミュータブル、高階関数、`Order`、`flatMap`

---

### [Part III: エラーハンドリングと Option/Result](part-3.md)

型安全なエラーハンドリングを学びます。

| 章 | トピック |
|----|----------|
| 第6章 | Option 型、some/none、Option.gen |
| 第7章 | Result 型、ADT、パターンマッチング（Data.taggedEnum） |

**キーワード**: `Option`、`Result`、`$match`、代数的データ型（ADT）

---

### [Part IV: Effect と Stream](part-4.md)

Effect 型による副作用の管理とストリーム処理を学びます。

| 章 | トピック |
|----|----------|
| 第8章 | Effect<A, E, R>、型付きエラー、リトライ |
| 第9章 | Stream、無限ストリーム |

**キーワード**: `Effect`、`Effect.gen`、`Stream`、遅延評価

---

### [Part V: 並行処理](part-5.md)

関数型プログラミングにおける並行処理を学びます。

| 章 | トピック |
|----|----------|
| 第10章 | Ref、Fiber、並列実行、タイムアウト、Semaphore |

**キーワード**: 並行処理、`Fiber`、`Ref`、`Effect.all`

---

### [Part VI: 実践的なアプリケーション構築とテスト](part-6.md)

実践的なアプリケーション構築とテスト戦略を学びます。

| 章 | トピック |
|----|----------|
| 第11章 | TravelGuide アプリ、Context.Service、Layer、リソース管理 |
| 第12章 | テスト戦略、TestClock、プロパティベーステスト（fast-check） |

**キーワード**: `Layer`、`Scope`、`TestClock`、fast-check

---

## 学習パス

```plantuml
@startuml
!theme plain
left to right direction

rectangle "学習の流れ" {
  card "Part I\n基礎" as p1
  card "Part II\nイミュータブル操作" as p2
  card "Part III\n型による安全性" as p3
  card "Part IV\nEffect/Stream" as p4
  card "Part V\n並行処理" as p5
  card "Part VI\n実践" as p6
}

p1 --> p2
p2 --> p3
p3 --> p4
p4 --> p5
p5 --> p6

@enduml
```

---

## Scala vs TypeScript Effect 対応表

| Scala (cats / cats-effect) | TypeScript (Effect) | 説明 |
|--------------|-------------------|------|
| `Option[A]` | `Option<A>` | 値の有無を表現 |
| `Either[E, A]` | `Result<A, E>` | 成功/失敗を表現（型引数の順が逆） |
| `IO[A]` | `Effect<A, E, R>` | 同期・非同期の副作用 |
| `EitherT[IO, E, A]` | `Effect<A, E>` | 副作用 + 型付きエラー |
| `Reader[R, A]` | `Effect<A, E, R>` + `Layer` | 依存性注入 |
| `for` 内包表記 | `Effect.gen` / `Option.gen` / `Result.gen` | モナドの連鎖 |
| `flatMap` | `flatMap` | Monad 操作 |
| `traverse` / `parTraverse` | `Effect.forEach`（`concurrency` で並列化） | 効果の反転 |
| `sequence` | `Effect.all` / `Option.all` / `Result.all` | 効果のリスト変換 |
| `Ref` / `Fiber` | `Ref` / `Fiber` | 並行処理 |
| `Resource` | `Effect.acquireRelease` + `Scope` | リソース管理 |
| `fs2.Stream` | `Stream<A, E, R>` | ストリーム処理 |

---

## 使用ライブラリ

| ライブラリ | 用途 | 対応章 |
|------------|------|--------|
| TypeScript 5.9 以降 | 言語 | 全章 |
| effect 4.x | 関数型プログラミング基盤 | 全章 |
| fast-check | プロパティベーステスト | 第12章 |
| vitest | テストフレームワーク | 全章 |

---

## リポジトリ構成

```
grokkingfp-examples/
├── app/typescript/src/          # TypeScript のサンプルコード
│   ├── ch01_intro.ts
│   ├── ch02_pure_functions.ts
│   ├── ch03_immutable_data.ts
│   ├── ch04_higher_order.ts
│   ├── ch05_flatmap.ts
│   ├── ch06_error_handling.ts
│   ├── ch07_result.ts
│   ├── ch08_io.ts
│   ├── ch09_streams.ts
│   ├── ch10_concurrent.ts
│   ├── ch11_application.ts      # 第11章・第12章
│   └── index.ts                 # 章ごとの名前空間で公開
├── app/typescript/tests/        # テストコード
└── docs/article/typescript/     # 解説記事（本ディレクトリ）
    ├── index.md                 # この記事
    ├── part-1.md                # Part I
    ├── part-2.md                # Part II
    ├── part-3.md                # Part III
    ├── part-4.md                # Part IV
    ├── part-5.md                # Part V
    └── part-6.md                # Part VI
```

### 実行方法

```bash
cd app/typescript
npm install
npm test
npm run typecheck
```

---

## Effect の基本パターン

### pipe による関数合成

```typescript
import { Option, pipe } from 'effect'

const result = pipe(
  Option.some(5),
  Option.map((x) => x * 2),
  Option.filter((x) => x > 5),
  Option.getOrElse(() => 0)
)
// result: 10
```

### flatMap によるモナド連鎖

```typescript
import { Result, pipe } from 'effect'

const divide = (a: number, b: number): Result.Result<number, string> =>
  b === 0 ? Result.fail('Division by zero') : Result.succeed(a / b)

const result = pipe(
  divide(10, 2),
  Result.flatMap((x) => divide(x, 0)),
  Result.getOrElse(() => -1)
)
// result: -1 (エラー)
```

### Effect.gen による逐次処理

```typescript
import { Effect } from 'effect'

const program = Effect.gen(function* () {
  const a = yield* Effect.succeed(1)
  const b = yield* Effect.succeed(2)
  return a + b
})

// program は「記述」であり、run するまで実行されません
const result = Effect.runSync(program)
// result: 3
```

---

## 関数型プログラミングの利点

本シリーズを通じて、以下の利点を実感できます:

1. **予測可能性** - 純粋関数は同じ入力に対して常に同じ出力
2. **テスト容易性** - 副作用がないためテストが簡単
3. **合成可能性** - pipe と Effect.gen で小さな処理を組み合わせて複雑な処理を構築
4. **並行安全性** - イミュータブルデータは競合状態を防ぐ
5. **型安全性** - Option、Result、Effect のエラー型で null や例外を型で表現

---

## 参考資料

- [Grokking Functional Programming](https://www.manning.com/books/grokking-functional-programming) - 原著
- [Effect 公式サイト](https://effect.website/)
- [Effect ドキュメント (v4)](https://effect.website/docs/v4)
- [fast-check ドキュメント](https://fast-check.dev/)
