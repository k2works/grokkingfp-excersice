# Part II: 関数型スタイルのプログラミング

本章では、関数型プログラミングの核心となるテクニックを学びます。イミュータブルなデータ操作、高階関数、そして `flatMap` による複雑なデータ変換を習得します。コード例では [Effect](https://effect.website/) v4 を使います。

---

## 第3章: イミュータブルなデータ操作

### 3.1 イミュータブルとは

イミュータブル（不変）とは、一度作成されたデータが変更されないことを意味します。データを「変更」する代わりに、新しいデータを「作成」します。

```plantuml
@startuml
!theme plain

rectangle "ミュータブル（可変）" as mut {
  card "list = [A, B]" as m1
  card "list.push(C)" as m2
  card "list = [A, B, C]" as m3
  m1 --> m2 : 変更
  m2 --> m3 : 同じ配列が変わる
}

rectangle "イミュータブル（不変）" as immut {
  card "list1 = [A, B]" as i1
  card "list2 = [...list1, C]" as i2
  card "list1 = [A, B]\nlist2 = [A, B, C]" as i3
  i1 --> i2 : 新規作成
  i2 --> i3 : 両方が存在
}

@enduml
```

TypeScript では `readonly` 修飾子と Effect の [`Array` モジュール](https://effect.website/docs/v4/api/effect/Array) を使ってイミュータブルなデータを扱います。

### 3.2 配列の基本操作

**ソースファイル**: `app/typescript/src/ch03_immutable_data.ts`

#### appended - 要素の追加

```typescript
// スプレッド演算子を使ったイミュータブルな追加
const appended = <T>(lst: readonly T[], element: T): readonly T[] =>
  [...lst, element]

const appleBook = ['Apple', 'Book'] as const
const appleBookMango = appended(appleBook, 'Mango')

// appleBook.length === 2       // 元のリストは変わらない
// appleBookMango.length === 3  // 新しいリストが作成される
// appleBookMango === ['Apple', 'Book', 'Mango']
```

#### slice - リストの切り出し

```typescript
const firstN = <T>(lst: readonly T[], n: number): readonly T[] =>
  lst.slice(0, n)

const firstTwo = <T>(lst: readonly T[]): readonly T[] =>
  firstN(lst, 2)

const lastN = <T>(lst: readonly T[], n: number): readonly T[] =>
  lst.length < n ? [...lst] : lst.slice(-n)

const lastTwo = <T>(lst: readonly T[]): readonly T[] =>
  lastN(lst, 2)

// firstTwo(['a', 'b', 'c']) === ['a', 'b']
// lastTwo(['a', 'b', 'c']) === ['b', 'c']
```

```plantuml
@startuml
!theme plain

rectangle "slice(start, end)" {
  card "['a', 'b', 'c', 'd']" as orig
  card "slice(1, 3)" as op
  card "['b', 'c']" as result

  orig --> op
  op --> result
}

note bottom of result
  インデックス 1 から 3 の手前まで
  (end は含まない)
end note

@enduml
```

### 3.3 リストの変換例

**ソースファイル**: `app/typescript/src/ch03_immutable_data.ts`

```typescript
// 最初の2要素を末尾に移動
const moveFirstTwoToEnd = <T>(lst: readonly T[]): readonly T[] => {
  const first = lst.slice(0, 2)
  const rest = lst.slice(2)
  return [...rest, ...first]
}

// moveFirstTwoToEnd(['a', 'b', 'c']) === ['c', 'a', 'b']

// 最後の要素の前に挿入
const insertBeforeLast = <T>(lst: readonly T[], element: T): readonly T[] => {
  if (lst.length === 0) return [element]
  return [...lst.slice(0, -1), element, ...lst.slice(-1)]
}

// insertBeforeLast(['a', 'b'], 'c') === ['a', 'c', 'b']
```

### 3.4 旅程の再計画

**ソースファイル**: `app/typescript/src/ch03_immutable_data.ts`

旅行の計画変更をイミュータブルに行う例です。

```typescript
const replan = (
  plan: readonly string[],
  newCity: string,
  beforeCity: string
): readonly string[] => {
  const index = plan.indexOf(beforeCity)
  if (index === -1) return [...plan, newCity]
  return [...plan.slice(0, index), newCity, ...plan.slice(index)]
}

const planA = ['Paris', 'Berlin', 'Kraków']
const planB = replan(planA, 'Vienna', 'Kraków')

// planB === ['Paris', 'Berlin', 'Vienna', 'Kraków']
// planA === ['Paris', 'Berlin', 'Kraków']  // 元の計画は変わらない!
```

```plantuml
@startuml
!theme plain

rectangle "旅程の再計画" {
  card "Plan A:\nParis → Berlin → Kraków" as planA
  card "replan(planA, 'Vienna', 'Kraków')" as op
  card "Plan B:\nParis → Berlin → Vienna → Kraków" as planB

  planA --> op
  op --> planB
}

note right of planA
  Plan A は変更されない
  (イミュータブル)
end note

@enduml
```

### 3.5 イミュータブルなオブジェクト

TypeScript では `readonly` 修飾子を使ってイミュータブルな型を定義します。

```typescript
interface Point {
  readonly x: number
  readonly y: number
}

const createPoint = (x: number, y: number): Point => ({ x, y })

// スプレッド演算子でコピーしながら更新
const withX = (point: Point, newX: number): Point => ({ ...point, x: newX })
const withY = (point: Point, newY: number): Point => ({ ...point, y: newY })

const p1 = createPoint(1, 2)
const p2 = withX(p1, 10)

// p1.x === 1   // 元のPointは変わらない
// p2.x === 10
// p2.y === 2
```

### 3.6 Effect を使ったイミュータブル操作

Effect の `Array` モジュール（本書では `Arr` という別名でインポートします）を使うと、`pipe` と組み合わせてイミュータブル操作を記述できます。これらの関数は引数の配列を変更せず、新しい配列を返します。戻り値の型を `readonly T[]` にすることで、呼び出し側でも変更できないことを型で表現します。

```typescript
import { Array as Arr, pipe } from 'effect'

// append - 要素を追加
const appendWithEffect = <T>(lst: readonly T[], element: T): readonly T[] =>
  pipe(lst, Arr.append(element))

// prepend - 先頭に追加
const prependWithEffect = <T>(lst: readonly T[], element: T): readonly T[] =>
  pipe(lst, Arr.prepend(element))

// appendAll - 連結
const concatWithEffect = <T>(
  lst1: readonly T[],
  lst2: readonly T[]
): readonly T[] =>
  pipe(lst1, Arr.appendAll(lst2))
```

---

## 第4章: 関数を値として扱う

### 4.1 高階関数とは

高階関数（Higher-Order Function）とは、以下のいずれかを満たす関数です:

1. 関数を引数として受け取る
2. 関数を戻り値として返す

```plantuml
@startuml
!theme plain

rectangle "高階関数" {
  rectangle "関数を引数に取る" as arg {
    card "sortBy(wordScore)" as sortBy
    card "map(transform)" as map
    card "filter(predicate)" as filter
  }

  rectangle "関数を返す" as ret {
    card "largerThan(n)" as larger
    card "divisibleBy(n)" as divisible
  }
}

@enduml
```

### 4.2 関数を引数として渡す

**ソースファイル**: `app/typescript/src/ch04_higher_order.ts`

#### sortBy - ソート基準を関数で指定

Effect の [`Order`](https://effect.website/docs/v4/behaviour/order) を使って型安全にソートできます。`Order<A>` は 2 つの `A` の大小関係を表す値です。

- `Order.Number`: 数値を昇順に比較する `Order`
- `Order.mapInput(order, f)`: 値を `f` で変換してから `order` で比較する `Order` を作る
- `Order.flip(order)`: 順序を逆にする（降順にする）
- `Arr.sort(order)`: 指定した `Order` で並べ替えた新しい配列を返す

複数の基準を順に適用したい場合は、`Arr.sortBy(order1, order2)` を使います。

```typescript
import { Array as Arr, Order, pipe } from 'effect'

const score = (word: string): number => word.replace(/a/gi, '').length

// 任意のスコア関数でソート（降順）
const rankedWords = (
  words: readonly string[],
  wordScore: (word: string) => number
): readonly string[] =>
  pipe(
    words,
    Arr.sort(Order.flip(Order.mapInput(Order.Number, wordScore)))
  )

const words = ['rust', 'java']
const sortedWords = rankedWords(words, score)
// sortedWords === ['rust', 'java']
// rust: 4文字 (r, u, s, t), java: 2文字 (j, v)
```

```plantuml
@startuml
!theme plain

rectangle "rankedWords の動作" {
  card "['rust', 'java']" as input
  card "score('rust') = 4\nscore('java') = 2" as scores
  card "['rust', 'java']" as output

  input --> scores : score関数を適用
  scores --> output : スコア順にソート
}

@enduml
```

#### map - 各要素を変換

```typescript
const getLengths = (words: readonly string[]): readonly number[] =>
  pipe(
    words,
    Arr.map((word) => word.length)
  )

// getLengths(['scala', 'rust', 'ada']) === [5, 4, 3]

const doubleAll = (numbers: readonly number[]): readonly number[] =>
  pipe(
    numbers,
    Arr.map((n) => n * 2)
  )

// doubleAll([5, 1, 2, 4, 0]) === [10, 2, 4, 8, 0]
```

```plantuml
@startuml
!theme plain

rectangle "map の動作" {
  card "['scala', 'rust', 'ada']" as input
  card "length関数を各要素に適用" as op
  card "[5, 4, 3]" as output

  input --> op
  op --> output
}

@enduml
```

#### filter - 条件に合う要素を抽出

```typescript
const filterOdd = (numbers: readonly number[]): readonly number[] =>
  pipe(
    numbers,
    Arr.filter((n) => n % 2 === 1)
  )

// filterOdd([5, 1, 2, 4, 0]) === [5, 1]

const filterLargerThan = (
  numbers: readonly number[],
  threshold: number
): readonly number[] =>
  pipe(
    numbers,
    Arr.filter((n) => n > threshold)
  )

// filterLargerThan([5, 1, 2, 4, 0], 4) === [5]
```

#### reduce - 畳み込み

```typescript
const sumAll = (numbers: readonly number[]): number =>
  pipe(
    numbers,
    Arr.reduce(0, (acc, n) => acc + n)
  )

// sumAll([5, 1, 2, 4, 100]) === 112

const findMax = (numbers: readonly number[]): number | undefined => {
  if (numbers.length === 0) return undefined
  return pipe(
    numbers,
    Arr.reduce(numbers[0], (max, n) => (n > max ? n : max))
  )
}

// findMax([5, 1, 2, 4, 15]) === 15
```

```plantuml
@startuml
!theme plain

rectangle "reduce の動作" {
  card "初期値: 0" as init
  card "0 + 5 = 5" as s1
  card "5 + 1 = 6" as s2
  card "6 + 2 = 8" as s3
  card "8 + 4 = 12" as s4
  card "12 + 100 = 112" as s5

  init --> s1
  s1 --> s2
  s2 --> s3
  s3 --> s4
  s4 --> s5
}

@enduml
```

### 4.3 型とインターフェース

**ソースファイル**: `app/typescript/src/ch04_higher_order.ts`

```typescript
interface ProgrammingLanguage {
  readonly name: string
  readonly year: number
}

const createLanguage = (name: string, year: number): ProgrammingLanguage =>
  ({ name, year })

const java = createLanguage('Java', 1995)
const scala = createLanguage('Scala', 2004)
const languages = [java, scala]

// フィールドにアクセス
const getNames = (langs: readonly ProgrammingLanguage[]): readonly string[] =>
  pipe(
    langs,
    Arr.map((l) => l.name)
  )

// getNames(languages) === ['Java', 'Scala']

// 条件でフィルタ
const filterYoungLanguages = (
  langs: readonly ProgrammingLanguage[],
  afterYear: number
): readonly ProgrammingLanguage[] =>
  pipe(
    langs,
    Arr.filter((l) => l.year > afterYear)
  )

// filterYoungLanguages(languages, 2000) === [scala]
```

### 4.4 関数を返す関数

**ソースファイル**: `app/typescript/src/ch04_higher_order.ts`

```typescript
const largerThan = (n: number): ((i: number) => boolean) => (i) => i > n

// 使用例
pipe([5, 1, 2, 4, 0], Arr.filter(largerThan(4)))
// => [5]

pipe([5, 1, 2, 4, 0], Arr.filter(largerThan(1)))
// => [5, 2, 4]
```

```plantuml
@startuml
!theme plain

rectangle "関数を返す関数" {
  card "largerThan(4)" as call
  card "(i) => i > 4" as fn
  card "filter に渡す" as filter

  call --> fn : 関数を生成
  fn --> filter : 生成された関数を使用
}

note bottom
  largerThan(4) は
  「4より大きいか判定する関数」を返す
end note

@enduml
```

### 4.5 カリー化

カリー化（Currying）は、複数の引数を取る関数を、引数を1つずつ取る関数のチェーンに変換する技法です。

```typescript
// 通常の関数
const largerThanNormal = (n: number, i: number): boolean => i > n

// カリー化された関数
const largerThan = (n: number) => (i: number): boolean => i > n

// 使用例
const isLargerThan4 = largerThan(4)  // 部分適用
isLargerThan4(5)  // => true
isLargerThan4(3)  // => false

// filter に直接渡す
pipe([5, 1, 2, 4, 0], Arr.filter(largerThan(4)))
// => [5]
```

```plantuml
@startuml
!theme plain

rectangle "カリー化" {
  rectangle "通常の関数" as normal {
    card "f(a, b, c)" as n1
  }

  rectangle "カリー化された関数" as curried {
    card "f(a)(b)(c)" as c1
  }

  normal --> curried : カリー化
}

note bottom of curried
  部分適用が可能
  f(a) → 関数を返す
  f(a)(b) → 関数を返す
  f(a)(b)(c) → 結果を返す
end note

@enduml
```

### 4.6 ワードスコアリングの例

**ソースファイル**: `app/typescript/src/ch04_higher_order.ts`

複数のスコアリングロジックを組み合わせる例です。

```typescript
const score = (word: string): number => word.replace(/a/gi, '').length
const bonus = (word: string): number => (word.includes('c') ? 5 : 0)
const penalty = (word: string): number => (word.includes('s') ? 7 : 0)
const wordScoreWithBonusAndPenalty = (word: string): number =>
  score(word) + bonus(word) - penalty(word)

// カリー化された高スコア単語フィルタ
const highScoringWordsWithThreshold =
  (wordScoreFn: (word: string) => number) =>
  (higherThan: number) =>
  (words: readonly string[]): readonly string[] =>
    pipe(
      words,
      Arr.filter((word) => wordScoreFn(word) > higherThan)
    )

const words = ['ada', 'haskell', 'scala', 'java', 'rust']
const scorer = highScoringWordsWithThreshold(wordScoreWithBonusAndPenalty)

scorer(1)(words)
// => ['java']

scorer(0)(words)
// => ['ada', 'scala', 'java']
```

---

## 第5章: flatMap とネスト構造

### 5.1 flatten と flatMap

**ソースファイル**: `app/typescript/src/ch05_flatmap.ts`

#### flatten - ネストしたリストを平坦化

```typescript
import { Array as Arr, pipe } from 'effect'

interface Book {
  readonly title: string
  readonly authors: readonly string[]
}

const books: readonly Book[] = [
  { title: 'FP in Scala', authors: ['Chiusano', 'Bjarnason'] },
  { title: 'The Hobbit', authors: ['Tolkien'] },
]

// map だけだとネストする
const authorLists = pipe(books, Arr.map((book) => book.authors))
// [['Chiusano', 'Bjarnason'], ['Tolkien']]

// flatten で平坦化
const authors = pipe(authorLists, Arr.flatten)
// ['Chiusano', 'Bjarnason', 'Tolkien']
```

```plantuml
@startuml
!theme plain

rectangle "flatten の動作" {
  card "[['A', 'B'], ['C']]" as nested
  card "flatten" as op
  card "['A', 'B', 'C']" as flat

  nested --> op
  op --> flat
}

@enduml
```

#### flatMap = map + flatten

Effect では、この操作は Scala と同じ `flatMap` という名前で提供されています。`Array` だけでなく `Option` などでも同じ名前を使います。

```typescript
// map して flatten
const authors1 = pipe(
  books,
  Arr.map((book) => book.authors),
  Arr.flatten
)

// flatMap で同じことを1ステップで
const authors2 = pipe(
  books,
  Arr.flatMap((book) => book.authors)
)

// authors1 と authors2 は同じ内容
// ['Chiusano', 'Bjarnason', 'Tolkien']
```

ソースファイルでは、本の一覧から著者を取り出す処理を `getAllAuthors` として定義しています。

```typescript
const getAllAuthors = (books: readonly Book[]): readonly string[] =>
  pipe(
    books,
    Arr.flatMap((book) => book.authors)
  )
```

### 5.2 flatMap によるリストサイズの変化

```typescript
// 要素数が増える
pipe([1, 2, 3], Arr.flatMap((i) => [i, i + 10]))
// [1, 11, 2, 12, 3, 13] - 6要素

// 要素数が同じ
pipe([1, 2, 3], Arr.flatMap((i) => [i * 2]))
// [2, 4, 6] - 3要素

// 要素数が減る（フィルタリング効果）
pipe([1, 2, 3], Arr.flatMap((i) => (i % 2 === 0 ? [i] : [])))
// [2] - 1要素
```

```plantuml
@startuml
!theme plain

rectangle "flatMap とサイズの変化" {
  rectangle "増加" as inc {
    card "[1, 2, 3]" as i1
    card "i => [i, i+10]" as f1
    card "[1, 11, 2, 12, 3, 13]" as r1
    i1 --> f1
    f1 --> r1
  }

  rectangle "減少（フィルタ）" as dec {
    card "[1, 2, 3]" as i2
    card "i => if even [i] else []" as f2
    card "[2]" as r2
    i2 --> f2
    f2 --> r2
  }
}

@enduml
```

### 5.3 ネストした flatMap

複数のリストを組み合わせる場合、`flatMap` をネストします。

```typescript
interface Book {
  readonly title: string
  readonly authors: readonly string[]
}

interface Movie {
  readonly title: string
}

const createMovie = (title: string): Movie => ({ title })

const bookAdaptations = (author: string): readonly Movie[] => {
  if (author === 'Tolkien') {
    return [
      createMovie('An Unexpected Journey'),
      createMovie('The Desolation of Smaug'),
    ]
  }
  return []
}

const books: readonly Book[] = [
  { title: 'FP in Scala', authors: ['Chiusano', 'Bjarnason'] },
  { title: 'The Hobbit', authors: ['Tolkien'] },
]

// ネストした flatMap
const recommendationFeed = (books: readonly Book[]): readonly string[] =>
  pipe(
    books,
    Arr.flatMap((book) =>
      pipe(
        book.authors,
        Arr.flatMap((author) =>
          pipe(
            bookAdaptations(author),
            Arr.map(
              (movie) =>
                `You may like ${movie.title}, because you liked ${author}'s ${book.title}`
            )
          )
        )
      )
    )
  )

const recommendations = recommendationFeed(books)

// 結果:
// [
//   "You may like An Unexpected Journey, because you liked Tolkien's The Hobbit",
//   "You may like The Desolation of Smaug, because you liked Tolkien's The Hobbit"
// ]
```

```plantuml
@startuml
!theme plain

rectangle "ネストした flatMap のフロー" {
  card "books" as books
  card "book.authors" as authors
  card "bookAdaptations(author)" as movies
  card "recommendation string" as result

  books --> authors : flatMap
  authors --> movies : flatMap
  movies --> result : map
}

note bottom
  最後だけ map
  途中は flatMap
end note

@enduml
```

### 5.4 Point の生成例

**ソースファイル**: `app/typescript/src/ch05_flatmap.ts`

```typescript
interface Point {
  readonly x: number
  readonly y: number
}

const createPoint = (x: number, y: number): Point => ({ x, y })

// 全ての (x, y) の組み合わせから Point を生成
const generatePoints = (
  xs: readonly number[],
  ys: readonly number[]
): readonly Point[] =>
  pipe(
    xs,
    Arr.flatMap((x) =>
      pipe(
        ys,
        Arr.map((y) => createPoint(x, y))
      )
    )
  )

generatePoints([1], [-2, 7])
// [{ x: 1, y: -2 }, { x: 1, y: 7 }]

generatePoints([1, 2], [-2, 7])
// [{ x: 1, y: -2 }, { x: 1, y: 7 }, { x: 2, y: -2 }, { x: 2, y: 7 }]
```

### 5.5 Option との組み合わせ

**ソースファイル**: `app/typescript/src/ch05_flatmap.ts`

Effect の [`Option` 型](https://effect.website/docs/v4/data-types/option) と組み合わせることで、安全なデータ変換ができます。`None` は値ではなく関数呼び出し `Option.none()` で作る点に注意してください。

```typescript
import { Array as Arr, Option, pipe } from 'effect'

// Option のリストから Some の値だけを取り出す
const compactOptions = <T>(options: readonly Option.Option<T>[]): readonly T[] =>
  Arr.getSomes(options)

compactOptions([Option.some(1), Option.none(), Option.some(2), Option.none(), Option.some(3)])
// [1, 2, 3]

// map してから getSomes - 変換と絞り込みを組み合わせる
const filterMapExample = <T, U>(
  func: (item: T) => Option.Option<U>,
  lst: readonly T[]
): readonly U[] =>
  pipe(lst, Arr.map((item) => func(item)), Arr.getSomes)

filterMapExample(
  (s: string) => (s.length > 2 ? Option.some(s.toUpperCase()) : Option.none()),
  ['a', 'abc', 'de', 'xyz']
)
// ['ABC', 'XYZ']
```

なお、Effect v4 にも `Arr.filterMap` がありますが、渡す関数は `Option` ではなく [`Result` 型](https://effect.website/docs/v4/data-types/result) を返します。成功（`Result.succeed`）の値だけが残り、失敗（`Result.failVoid` など）は取り除かれます。そのため、`Option` を返す関数には上記のように `Arr.map` と `Arr.getSomes` を組み合わせます。

### 5.6 traverse - 効果の反転

**ソースファイル**: `app/typescript/src/ch05_flatmap.ts`

`traverse` は、リストの各要素に `Option` を返す関数を適用し、全てが `Some` なら `Some<配列>` を返し、一つでも `None` なら `None` を返す操作です。ここでは、各要素を `map` で `Option` に変換し、`Option.all` でまとめて実現します。`Option.all` は `Option` の配列を「配列の `Option`」に反転させます。

```typescript
import { Option } from 'effect'

const traverseOption = <T, U>(
  func: (item: T) => Option.Option<U>,
  lst: readonly T[]
): Option.Option<readonly U[]> =>
  Option.all(lst.map((item) => func(item)))

const safeDivide = (n: number): Option.Option<number> =>
  n === 0 ? Option.none() : Option.some(10 / n)

traverseOption(safeDivide, [1, 2, 5])
// some([10, 5, 2])

traverseOption(safeDivide, [1, 0, 5])
// none - 0で割る要素があるため全体が失敗
```

この実装では、`lst.map` が先に全要素へ `func` を適用してから、`Option.all` が結果をまとめます。

`Option.all` は、個数が決まった複数の `Option` の合成にも使えます。

```typescript
const combineOptions = <T>(
  ...options: readonly Option.Option<T>[]
): Option.Option<readonly T[]> =>
  Option.all(options)

combineOptions(Option.some(1), Option.some(2), Option.some(3))
// some([1, 2, 3])

combineOptions(Option.some(1), Option.none(), Option.some(3))
// none
```

### 5.7 円内の点の判定

**ソースファイル**: `app/typescript/src/ch05_flatmap.ts`

`flatMap` と組み合わせて、円内の点を判定する例です。

```typescript
interface Point {
  readonly x: number
  readonly y: number
}

const points: readonly Point[] = [
  { x: 5, y: 2 },
  { x: 1, y: 1 },
]
const radiuses = [2, 1]

const isInside = (point: Point, radius: number): boolean =>
  radius * radius >= point.x * point.x + point.y * point.y

// 全組み合わせを生成
const allCombinations = (
  points: readonly Point[],
  radiuses: readonly number[]
): readonly string[] =>
  pipe(
    radiuses,
    Arr.flatMap((r) =>
      pipe(
        points,
        Arr.map(
          (point) =>
            `Point(${point.x},${point.y}) is within a radius of ${r}: ${isInside(point, r)}`
        )
      )
    )
  )

// 結果:
// [
//   "Point(5,2) is within a radius of 2: false",
//   "Point(1,1) is within a radius of 2: true",
//   "Point(5,2) is within a radius of 1: false",
//   "Point(1,1) is within a radius of 1: false"
// ]
```

#### flatMap の中でのフィルタリング

```typescript
// 円内の点のみを抽出
const insidePoints = (
  points: readonly Point[],
  radiuses: readonly number[]
): readonly string[] =>
  pipe(
    radiuses,
    Arr.flatMap((r) =>
      pipe(
        points,
        Arr.filter((point) => isInside(point, r)),
        Arr.map((point) => `Point(${point.x},${point.y}) is within a radius of ${r}`)
      )
    )
  )

// 結果: ["Point(1,1) is within a radius of 2"]
```

```plantuml
@startuml
!theme plain

rectangle "フィルタリングの3つの方法" {
  rectangle "1. filter を使う" as m1 {
    card "Arr.filter((p) => isInside(p, r))"
  }

  rectangle "2. flatMap でフィルタ" as m2 {
    card "Arr.flatMap((p) => isInside(p, r) ? [p] : [])"
  }

  rectangle "3. filterMap を使う" as m3 {
    card "Arr.filterMap((p) =>\n  isInside(p, r) ? Result.succeed(p) : Result.failVoid)"
  }
}

@enduml
```

---

## まとめ

### Part II で学んだこと

```plantuml
@startuml
!theme plain

rectangle "Part II: 関数型スタイルのプログラミング" {
  rectangle "第3章" as ch3 {
    card "イミュータブルデータ"
    card "slice / spread"
    card "Effect の Array"
  }

  rectangle "第4章" as ch4 {
    card "高階関数"
    card "map / filter / reduce"
    card "関数を返す関数"
    card "カリー化"
    card "Order によるソート"
  }

  rectangle "第5章" as ch5 {
    card "flatten / flatMap"
    card "ネストした変換"
    card "Option との組み合わせ"
    card "traverse (Option.all)"
  }
}

ch3 --> ch4
ch4 --> ch5

@enduml
```

### キーポイント

| 章 | 主要概念 | キー操作 |
|----|----------|----------|
| 第3章 | イミュータブル | `slice`, スプレッド演算子, `readonly` |
| 第4章 | 高階関数 | `Arr.map`, `Arr.filter`, `Arr.reduce`, `Arr.sort` |
| 第5章 | 平坦化 | `Arr.flatten`, `Arr.flatMap`, `Option.all` |

### Scala vs TypeScript Effect 比較

| Scala | TypeScript (Effect) | 説明 |
|-------|-------------------|------|
| `list.appended(x)` | `[...list, x]` | 末尾に追加 |
| `list.slice(a, b)` | `list.slice(a, b)` | スライス |
| `list.map(f)` | `pipe(list, Arr.map(f))` | map |
| `list.filter(p)` | `pipe(list, Arr.filter(p))` | filter |
| `list.foldLeft(z)(f)` | `pipe(list, Arr.reduce(z, f))` | reduce |
| `list.flatMap(f)` | `pipe(list, Arr.flatMap(f))` | flatMap |
| `list.flatten` | `pipe(list, Arr.flatten)` | flatten |
| `list.sortBy(f)` | `pipe(list, Arr.sort(Order.mapInput(Order.Number, f)))` | sortBy（キーが数値の場合） |

### 重要な法則

1. **イミュータブルデータ**: 元のデータは変更せず、新しいデータを作成する
2. **関数は値**: 関数を引数として渡したり、戻り値として返したりできる
3. **flatMap パターン**: ネストした構造を平坦化しながら変換する
4. **traverse パターン**: 効果（Option等）を反転させてリスト全体を扱う

### 次のステップ

Part III では、以下のトピックを学びます:

- `Option` 型による安全なエラーハンドリング
- `Result` 型と複合的なエラー処理
- エラー処理のパターン

---

## 演習問題

### 問題 1: イミュータブルな操作

以下の関数を実装してください。リストの中央に要素を挿入する関数です。

```typescript
const insertAtMiddle = <T>(list: readonly T[], element: T): readonly T[] => ???

// 期待される動作
// insertAtMiddle(['a', 'b', 'c', 'd'], 'X') === ['a', 'b', 'X', 'c', 'd']
// insertAtMiddle(['a', 'b'], 'X') === ['a', 'X', 'b']
```

<details>
<summary>解答</summary>

```typescript
const insertAtMiddle = <T>(list: readonly T[], element: T): readonly T[] => {
  const middle = Math.floor(list.length / 2)
  const before = list.slice(0, middle)
  const after = list.slice(middle)
  return [...before, element, ...after]
}
```

</details>

### 問題 2: 高階関数

以下の関数を実装してください。条件を満たす要素の数をカウントする関数です。

```typescript
const countWhere = <T>(
  list: readonly T[],
  predicate: (item: T) => boolean
): number => ???

// 期待される動作
// countWhere([1, 2, 3, 4, 5], (i) => i > 3) === 2
// countWhere(['a', 'bb', 'ccc'], (s) => s.length > 1) === 2
```

<details>
<summary>解答</summary>

```typescript
import { Array as Arr, pipe } from 'effect'

const countWhere = <T>(
  list: readonly T[],
  predicate: (item: T) => boolean
): number =>
  pipe(
    list,
    Arr.filter(predicate),
    (filtered) => filtered.length
  )

// または reduce を使って
const countWhere2 = <T>(
  list: readonly T[],
  predicate: (item: T) => boolean
): number =>
  pipe(
    list,
    Arr.reduce(0, (count, elem) => (predicate(elem) ? count + 1 : count))
  )
```

</details>

### 問題 3: flatMap の活用

以下のネストした配列の要素を `flatMap` で組み合わせてください。

```typescript
const nested = [[1, 2], [10, 20], [100, 200]]
// それぞれの配列の各要素を足し合わせた全ての組み合わせを生成
// 期待される結果: [111, 211, 121, 221, 112, 212, 122, 222]
```

<details>
<summary>解答</summary>

```typescript
import { Array as Arr, pipe } from 'effect'

const result = pipe(
  [1, 2],
  Arr.flatMap((x) =>
    pipe(
      [10, 20],
      Arr.flatMap((y) =>
        pipe(
          [100, 200],
          Arr.map((z) => x + y + z)
        )
      )
    )
  )
)

// 結果: [111, 211, 121, 221, 112, 212, 122, 222]
```

</details>

### 問題 4: flatMap によるフィルタリング

filter を使わずに、`flatMap` だけで偶数のみを抽出するコードを書いてください。

```typescript
const numbers = [1, 2, 3, 4, 5, 6]
// 偶数のみを抽出: [2, 4, 6]
```

<details>
<summary>解答</summary>

```typescript
import { Array as Arr, pipe } from 'effect'

const evenNumbers = pipe(
  numbers,
  Arr.flatMap((n) => (n % 2 === 0 ? [n] : []))
)

// または関数に分離
const evenFilter = (n: number): readonly number[] =>
  n % 2 === 0 ? [n] : []

const evenNumbers2 = pipe(numbers, Arr.flatMap(evenFilter))
```

</details>
