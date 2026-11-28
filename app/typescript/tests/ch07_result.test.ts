/**
 * 第7章: Result 型と複合的なエラー処理のテスト
 */

import { describe, it, expect } from 'vitest'
import { Option, Result } from 'effect'
import {
  safeDivideR,
  parseNumberR,
  createTvShow,
  extractNameR,
  extractYearStartR,
  extractYearEndR,
  extractSingleYearR,
  parseShowR,
  mapResult,
  flatMapResult,
  orElseResult,
  getOrElseResult,
  optionToResult,
  resultToOption,
  stillActive,
  activeBetween,
  createArtist,
  wasArtistActive,
  activeLength,
  searchByGenre,
  searchByOrigin,
  searchByActiveYears,
  searchArtists,
  searchArtistsAny,
  validateAge,
  validateUsername,
  validateEmail,
  validateUser,
  traverseArrayR,
  collectSuccesses,
  creditCard,
  bankTransfer,
  cash,
  describePayment,
  sampleArtists,
} from '../src/ch07_result.js'

describe('第7章: Result 型と複合的なエラー処理', () => {
  describe('7.1 Result の基本', () => {
    describe('safeDivideR', () => {
      it('正常な除算は success を返す', () => {
        const result = safeDivideR(10, 2)
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(5)
        }
      })

      it('0で除算すると failure を返す', () => {
        const result = safeDivideR(10, 0)
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toBe('Division by zero')
        }
      })
    })

    describe('parseNumberR', () => {
      it('有効な数値文字列は success を返す', () => {
        const result = parseNumberR('42')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(42)
        }
      })

      it('無効な文字列は failure を返す', () => {
        const result = parseNumberR('abc')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('abc')
        }
      })
    })
  })

  describe('7.2 TV番組のパース（Result版）', () => {
    describe('extractNameR', () => {
      it('番組名を抽出する', () => {
        const result = extractNameR('Breaking Bad (2008-2013)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe('Breaking Bad')
        }
      })

      it('抽出できない場合はエラーメッセージを返す', () => {
        const result = extractNameR('(2008-2013)')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain("Can't extract name")
        }
      })
    })

    describe('extractYearStartR', () => {
      it('開始年を抽出する', () => {
        const result = extractYearStartR('Breaking Bad (2008-2013)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(2008)
        }
      })

      it('抽出できない場合はエラーメッセージを返す', () => {
        const result = extractYearStartR('Chernobyl (2019)')
        expect(Result.isFailure(result)).toBe(true)
      })
    })

    describe('extractYearEndR', () => {
      it('終了年を抽出する', () => {
        const result = extractYearEndR('Breaking Bad (2008-2013)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(2013)
        }
      })

      it('抽出できない場合はエラーメッセージを返す', () => {
        const result = extractYearEndR('Chernobyl (2019)')
        expect(Result.isFailure(result)).toBe(true)
      })
    })

    describe('extractSingleYearR', () => {
      it('単年を抽出する', () => {
        const result = extractSingleYearR('Chernobyl (2019)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(2019)
        }
      })

      it('ダッシュがある場合はエラーを返す', () => {
        const result = extractSingleYearR('Breaking Bad (2008-2013)')
        expect(Result.isFailure(result)).toBe(true)
      })
    })

    describe('parseShowR', () => {
      it('範囲形式の番組をパースする', () => {
        const result = parseShowR('Breaking Bad (2008-2013)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toEqual(createTvShow('Breaking Bad', 2008, 2013))
        }
      })

      it('単年形式の番組をパースする', () => {
        const result = parseShowR('Chernobyl (2019)')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toEqual(createTvShow('Chernobyl', 2019, 2019))
        }
      })

      it('無効な形式はエラーメッセージを返す', () => {
        const result = parseShowR('Invalid')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain("Can't extract name")
        }
      })
    })
  })

  describe('7.3 Result の主要操作', () => {
    describe('mapResult', () => {
      it('success の値を変換する', () => {
        const result = mapResult(Result.succeed(5), (x) => x * 2)
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(10)
        }
      })

      it('failure はそのまま返す', () => {
        const result = mapResult(Result.fail('error'), (x: number) => x * 2)
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toBe('error')
        }
      })
    })

    describe('flatMapResult', () => {
      it('success に Result を返す関数を適用する', () => {
        const result = flatMapResult(Result.succeed(10), (x) => safeDivideR(x, 2))
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(5)
        }
      })

      it('関数が failure を返すと全体が failure になる', () => {
        const result = flatMapResult(Result.succeed(10), (x) => safeDivideR(x, 0))
        expect(Result.isFailure(result)).toBe(true)
      })
    })

    describe('orElseResult', () => {
      it('success の場合はそのまま返す', () => {
        const result = orElseResult(Result.succeed(5), () => Result.succeed(10))
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(5)
        }
      })

      it('failure の場合は代替を返す', () => {
        const result = orElseResult(Result.fail('error'), () => Result.succeed(10))
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(10)
        }
      })
    })

    describe('getOrElseResult', () => {
      it('success の場合はその値を返す', () => {
        expect(getOrElseResult(Result.succeed(5), () => 0)).toBe(5)
      })

      it('failure の場合はデフォルト値を返す', () => {
        expect(getOrElseResult(Result.fail('error'), () => 0)).toBe(0)
      })
    })
  })

  describe('7.4 Option から Result への変換', () => {
    describe('optionToResult', () => {
      it('some を success に変換する', () => {
        const result = optionToResult(Option.some(5), 'no value')
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(5)
        }
      })

      it('none を failure に変換する', () => {
        const result = optionToResult(Option.none(), 'no value')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toBe('no value')
        }
      })
    })

    describe('resultToOption', () => {
      it('success を some に変換する', () => {
        const result = resultToOption(Result.succeed(5))
        expect(Option.isSome(result)).toBe(true)
        if (Option.isSome(result)) {
          expect(result.value).toBe(5)
        }
      })

      it('failure を none に変換する', () => {
        expect(Option.isNone(resultToOption(Result.fail('error')))).toBe(true)
      })
    })
  })

  describe('7.5 代数的データ型（ADT）', () => {
    describe('YearsActive', () => {
      it('StillActive を作成できる', () => {
        const years = stillActive(1981)
        expect(years._tag).toBe('StillActive')
        expect(years).toEqual({ _tag: 'StillActive', since: 1981 })
      })

      it('ActiveBetween を作成できる', () => {
        const years = activeBetween(1968, 1980)
        expect(years._tag).toBe('ActiveBetween')
        expect(years).toEqual({ _tag: 'ActiveBetween', start: 1968, end: 1980 })
      })
    })

    describe('Artist', () => {
      it('アーティストを作成できる', () => {
        const artist = createArtist('Metallica', 'HeavyMetal', 'US', stillActive(1981))
        expect(artist.name).toBe('Metallica')
        expect(artist.genre).toBe('HeavyMetal')
        expect(artist.origin).toBe('US')
      })
    })
  })

  describe('7.6 パターンマッチング', () => {
    const metallica = createArtist('Metallica', 'HeavyMetal', 'US', stillActive(1981))
    const ledZeppelin = createArtist('Led Zeppelin', 'HardRock', 'England', activeBetween(1968, 1980))

    describe('wasArtistActive', () => {
      it('StillActive のアーティストが指定期間に活動していたかを判定する', () => {
        expect(wasArtistActive(metallica, 1990, 2000)).toBe(true)
        expect(wasArtistActive(metallica, 1970, 1975)).toBe(false)
      })

      it('ActiveBetween のアーティストが指定期間に活動していたかを判定する', () => {
        expect(wasArtistActive(ledZeppelin, 1970, 1975)).toBe(true)
        expect(wasArtistActive(ledZeppelin, 1990, 2000)).toBe(false)
      })
    })

    describe('activeLength', () => {
      it('StillActive のアーティストの活動年数を計算する', () => {
        expect(activeLength(metallica, 2024)).toBe(43)
      })

      it('ActiveBetween のアーティストの活動年数を計算する', () => {
        expect(activeLength(ledZeppelin, 2024)).toBe(12)
      })
    })
  })

  describe('7.7 検索条件のモデリング', () => {
    describe('searchArtists', () => {
      it('ジャンルで検索する', () => {
        const result = searchArtists(sampleArtists, [searchByGenre(['HeavyMetal'])])
        expect(result).toHaveLength(1)
        expect(result[0].name).toBe('Metallica')
      })

      it('出身地で検索する', () => {
        const result = searchArtists(sampleArtists, [searchByOrigin(['England'])])
        expect(result).toHaveLength(1)
        expect(result[0].name).toBe('Led Zeppelin')
      })

      it('活動期間で検索する', () => {
        const result = searchArtists(sampleArtists, [searchByActiveYears(1970, 1975)])
        expect(result).toHaveLength(2)
      })

      it('複数条件で検索する（AND）', () => {
        const result = searchArtists(sampleArtists, [
          searchByGenre(['HeavyMetal', 'HardRock']),
          searchByActiveYears(1970, 1975),
        ])
        expect(result).toHaveLength(1)
        expect(result[0].name).toBe('Led Zeppelin')
      })
    })

    describe('searchArtistsAny', () => {
      it('いずれかの条件を満たすアーティストを検索する（OR）', () => {
        const result = searchArtistsAny(sampleArtists, [
          searchByGenre(['HeavyMetal']),
          searchByOrigin(['Australia']),
        ])
        expect(result).toHaveLength(2)
      })
    })
  })

  describe('7.8 Result を使ったバリデーション', () => {
    describe('validateAge', () => {
      it('有効な年齢は success を返す', () => {
        const result = validateAge(25)
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toBe(25)
        }
      })

      it('負の年齢はエラーを返す', () => {
        const result = validateAge(-5)
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('negative')
        }
      })

      it('150を超える年齢はエラーを返す', () => {
        const result = validateAge(200)
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('150')
        }
      })
    })

    describe('validateUsername', () => {
      it('有効なユーザー名は success を返す', () => {
        const result = validateUsername('alice')
        expect(Result.isSuccess(result)).toBe(true)
      })

      it('空のユーザー名はエラーを返す', () => {
        const result = validateUsername('')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('empty')
        }
      })

      it('短すぎるユーザー名はエラーを返す', () => {
        const result = validateUsername('ab')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('3 characters')
        }
      })
    })

    describe('validateEmail', () => {
      it('有効なメールアドレスは success を返す', () => {
        const result = validateEmail('alice@example.com')
        expect(Result.isSuccess(result)).toBe(true)
      })

      it('無効なメールアドレスはエラーを返す', () => {
        const result = validateEmail('invalid')
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('email format')
        }
      })
    })

    describe('validateUser', () => {
      it('全て有効な場合は success を返す', () => {
        const result = validateUser('alice', 'alice@example.com', 25)
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toEqual({
            username: 'alice',
            email: 'alice@example.com',
            age: 25,
          })
        }
      })

      it('最初のエラーで失敗する', () => {
        const result = validateUser('', 'alice@example.com', 25)
        expect(Result.isFailure(result)).toBe(true)
        if (Result.isFailure(result)) {
          expect(result.failure).toContain('empty')
        }
      })
    })
  })

  describe('7.9 Result と Array の組み合わせ', () => {
    describe('traverseArrayR', () => {
      it('全て成功すると success を返す', () => {
        const result = traverseArrayR(['1', '2', '3'], parseNumberR)
        expect(Result.isSuccess(result)).toBe(true)
        if (Result.isSuccess(result)) {
          expect(result.success).toEqual([1, 2, 3])
        }
      })

      it('一つでも失敗すると failure を返す', () => {
        const result = traverseArrayR(['1', 'abc', '3'], parseNumberR)
        expect(Result.isFailure(result)).toBe(true)
      })
    })

    describe('collectSuccesses', () => {
      it('success の要素のみを収集する', () => {
        const result = collectSuccesses(['1', 'abc', '3'], parseNumberR)
        expect(result).toEqual([1, 3])
      })
    })
  })

  describe('7.10 支払い方法の例（ADT）', () => {
    describe('describePayment', () => {
      it('CreditCard を説明する', () => {
        expect(describePayment(creditCard('1234', '12/25'))).toBe(
          'Credit card ending in 1234'
        )
      })

      it('BankTransfer を説明する', () => {
        expect(describePayment(bankTransfer('9876'))).toBe(
          'Bank transfer to account 9876'
        )
      })

      it('Cash を説明する', () => {
        expect(describePayment(cash())).toBe('Cash payment')
      })
    })
  })
})
