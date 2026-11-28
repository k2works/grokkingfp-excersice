/**
 * Chapter 11 & 12: 実践的なアプリケーションとテスト戦略
 */

import { describe, it, expect } from 'vitest'
import { Effect, Layer, Option, Result } from 'effect'
import fc from 'fast-check'
import * as App from '../src/ch11_application.js'
import { run } from './support.js'

const runWith = <A, E>(
  effect: Effect.Effect<A, E, App.DataAccess>,
  layer: Layer.Layer<App.DataAccess> = App.sampleDataAccessLayer
): Promise<A> => run(effect.pipe(Effect.provide(layer)))

const getSome = <A>(option: Option.Option<A>): A => Option.getOrThrow(option)

/** DataAccess の呼び出し回数を数える */
const counting = (base: App.DataAccessShape) => {
  let calls = 0
  const track = <A, E>(effect: Effect.Effect<A, E>) =>
    Effect.suspend(() => {
      calls++
      return effect
    })
  const dataAccess: App.DataAccessShape = {
    findAttractions: (...args) => track(base.findAttractions(...args)),
    findArtistsFromLocation: (...args) =>
      track(base.findArtistsFromLocation(...args)),
    findMoviesAboutLocation: (...args) =>
      track(base.findMoviesAboutLocation(...args)),
    findHotelsNearLocation: (...args) =>
      track(base.findHotelsNearLocation(...args)),
  }
  return { dataAccess, calls: () => calls }
}

describe('Chapter 11.1: Domain Model', () => {
  it('LocationId は実行時にはただの文字列', () => {
    expect(App.LocationId('Q123')).toBe('Q123')
  })

  it('各ドメインオブジェクトを作成する', () => {
    const location = App.createLocation('Q90', 'Paris', 2161000)
    expect(location).toEqual({ id: 'Q90', name: 'Paris', population: 2161000 })
    expect(
      App.createAttraction('Eiffel Tower', Option.none(), location).location
    ).toBe(location)
    expect(App.createMusicArtist('A').genre).toEqual(Option.none())
    expect(App.createMovie('M').year).toEqual(Option.none())
    expect(App.createHotel('H', 4.5, location).rating).toBe(4.5)
  })
})

describe('Chapter 11.2: SearchReport', () => {
  it('空のレポートは単位元', () => {
    const report = App.createSearchReport(1, 2, 3, ['e'])
    expect(
      App.combineSearchReports(App.emptySearchReport, report)
    ).toEqual(report)
    expect(
      App.combineSearchReports(report, App.emptySearchReport)
    ).toEqual(report)
  })
})

describe('Chapter 11.3: Attraction Ordering', () => {
  const attractions = [
    App.sampleAttraction1,
    App.sampleAttraction2,
    App.sampleAttraction3,
  ]
  const namesBy = (ordering: App.AttractionOrdering) =>
    [...attractions]
      .sort(App.attractionOrder(ordering))
      .map((a) => a.name)

  it('名前順', () => {
    expect(namesBy(App.ByName)).toEqual([
      'Big Ben',
      'Eiffel Tower',
      'Statue of Liberty',
    ])
  })

  it('人口の多い順', () => {
    expect(namesBy(App.ByLocationPopulation)).toEqual([
      'Big Ben',
      'Statue of Liberty',
      'Eiffel Tower',
    ])
  })
})

describe('Chapter 11.5: リソース管理', () => {
  const recorder = () => {
    const log: string[] = []
    const record = (entry: string) =>
      Effect.sync(() => {
        log.push(entry)
      })
    return { log, record }
  }

  it('Scope を閉じると解放される', async () => {
    const { log, record } = recorder()
    const resource = App.makeResource(
      record('acquire').pipe(Effect.as('conn')),
      () => record('release')
    )
    await run(
      Effect.scoped(Effect.flatMap(resource, (c) => record(`use ${c}`)))
    )
    expect(log).toEqual(['acquire', 'use conn', 'release'])
  })

  it('複数のリソースは取得と逆の順に解放される', async () => {
    const { log, record } = recorder()
    const resource = (name: string) =>
      App.makeResource(record(`acquire ${name}`), () =>
        record(`release ${name}`)
      )
    await run(Effect.scoped(Effect.all([resource('a'), resource('b')])))
    expect(log).toEqual(['acquire a', 'acquire b', 'release b', 'release a'])
  })

  it('bracket は使用中に失敗しても解放する', async () => {
    const { log, record } = recorder()
    const program = App.bracket(
      record('acquire'),
      () => Effect.fail('boom'),
      () => record('release')
    )
    await expect(run(Effect.flip(program))).resolves.toBe('boom')
    expect(log).toEqual(['acquire', 'release'])
  })

  it('bracket は取得に失敗した場合は解放しない', async () => {
    const { log, record } = recorder()
    const program = App.bracket(
      Effect.fail('no resource'),
      () => record('use'),
      () => record('release')
    )
    await expect(run(Effect.flip(program))).resolves.toBe('no resource')
    expect(log).toEqual([])
  })
})

describe('Chapter 11.6: キャッシュ', () => {
  it('get / set / size / clear', async () => {
    const program = Effect.gen(function* () {
      const cache = yield* App.makeCacheRef<string, number>()
      const missing = yield* cache.get('a')
      yield* cache.set('a', 1)
      const found = yield* cache.get('a')
      const size = yield* cache.size
      yield* cache.clear
      return { missing, found, size, cleared: yield* cache.size }
    })
    await expect(run(program)).resolves.toEqual({
      missing: Option.none(),
      found: Option.some(1),
      size: 1,
      cleared: 0,
    })
  })

  it('getOrCompute は一度だけ計算する', async () => {
    let computed = 0
    const program = Effect.gen(function* () {
      const cache = yield* App.makeCacheRef<string, number>()
      const compute = Effect.sync(() => ++computed)
      return [
        yield* cache.getOrCompute('k', compute),
        yield* cache.getOrCompute('k', compute),
      ]
    })
    await expect(run(program)).resolves.toEqual([1, 1])
  })

  it('getOrCompute は失敗をキャッシュしない', async () => {
    let attempts = 0
    const program = Effect.gen(function* () {
      const cache = yield* App.makeCacheRef<string, number>()
      const flaky = Effect.suspend(() =>
        ++attempts === 1 ? Effect.fail('down') : Effect.succeed(attempts)
      )
      yield* Effect.result(cache.getOrCompute('k', flaky))
      return yield* cache.getOrCompute('k', flaky)
    })
    await expect(run(program)).resolves.toBe(2)
  })

  it('cachedDataAccessLayer は同じ問い合わせを再利用する', async () => {
    const { dataAccess, calls } = counting(
      App.createTestDataAccess(App.sampleDataConfig)
    )
    const layer = App.cachedDataAccessLayer.pipe(
      Layer.provide(Layer.succeed(App.DataAccess, dataAccess))
    )
    const guide = App.travelGuide('Tower')
    await runWith(Effect.all([guide, guide]), layer)
    // アトラクション、アーティスト、映画の 3 回だけ
    expect(calls()).toBe(3)
  })
})

describe('Chapter 11.7: TravelGuide', () => {
  it('アトラクションと関連情報をまとめる', async () => {
    const guide = getSome(await runWith(App.travelGuide('Tower')))
    expect(guide.attraction).toEqual(App.sampleAttraction1)
    expect(guide.subjects).toEqual([
      'Édith Piaf',
      'The Beatles',
      'Midnight in Paris',
      'Love Actually',
    ])
    expect(guide.searchReport).toEqual(App.createSearchReport(1, 2, 2))
  })

  it('取得件数の上限を指定できる', async () => {
    const guide = getSome(await runWith(App.travelGuide('Tower', 1, 0)))
    expect(guide.subjects).toEqual(['Édith Piaf'])
  })

  it('見つからない場合は None', async () => {
    await expect(runWith(App.travelGuide('Nowhere'))).resolves.toEqual(
      Option.none()
    )
    await expect(
      runWith(App.travelGuideWithHotels('Nowhere'))
    ).resolves.toEqual(Option.none())
  })

  it('一部の取得に失敗してもガイドを作り、エラーを記録する', async () => {
    const layer = App.testDataAccessLayer({
      ...App.sampleDataConfig,
      artistsError: 'artists unavailable',
    })
    const guide = getSome(await runWith(App.travelGuide('Tower'), layer))
    expect(guide.subjects).toEqual(['Midnight in Paris', 'Love Actually'])
    expect(guide.searchReport.errors).toEqual(['artists unavailable'])
  })

  it('travelGuides は人口の多い順に複数返す', async () => {
    const guides = await runWith(App.travelGuides('e', 3))
    expect(guides.map((g) => g.attraction.name)).toEqual([
      'Big Ben',
      'Statue of Liberty',
      'Eiffel Tower',
    ])
  })

  it('ホテル情報を追加する', async () => {
    const guide = getSome(
      await runWith(App.travelGuideWithHotels('Tower', 1))
    )
    expect(guide.hotels).toEqual([App.sampleHotel1])
  })

  it('ホテルの取得失敗はレポートに記録する', async () => {
    const layer = App.testDataAccessLayer({
      ...App.sampleDataConfig,
      hotelsError: 'hotels unavailable',
    })
    const guide = getSome(
      await runWith(App.travelGuideWithHotels('Tower'), layer)
    )
    expect(guide.hotels).toEqual([])
    expect(guide.searchReport.errors).toEqual(['hotels unavailable'])
  })
})

describe('Chapter 12.1: プロパティベーステスト', () => {
  const location: fc.Arbitrary<App.Location> = fc
    .record({
      id: fc.nat().map((n) => `Q${n}`),
      name: fc.string(),
      population: fc.nat(10_000_000),
    })
    .map(({ id, name, population }) =>
      App.createLocation(id, name, population)
    )
  const locations = fc.array(location)
  const report: fc.Arbitrary<App.SearchReport> = fc.record({
    attractionsSearched: fc.nat(1000),
    artistsFound: fc.nat(1000),
    moviesFound: fc.nat(1000),
    errors: fc.array(fc.string()),
  })

  it('combineSearchReports は結合律を満たす', () => {
    fc.assert(
      fc.property(report, report, report, (a, b, c) => {
        const combine = App.combineSearchReports
        expect(combine(combine(a, b), c)).toEqual(combine(a, combine(b, c)))
      })
    )
  })

  it('フィルタ結果はすべて条件を満たし、元より増えない', () => {
    fc.assert(
      fc.property(locations, fc.nat(10_000_000), (all, min) => {
        const filtered = App.filterPopularLocations(all, min)
        expect(filtered.every((l) => l.population >= min)).toBe(true)
        expect(filtered.length).toBeLessThanOrEqual(all.length)
      })
    )
  })

  it('ソート結果は降順で、要素数は変わらない', () => {
    fc.assert(
      fc.property(locations, (all) => {
        const sorted = App.sortLocationsByPopulation(all)
        expect(sorted).toHaveLength(all.length)
        sorted.slice(1).forEach((l, i) => {
          expect(sorted[i].population).toBeGreaterThanOrEqual(l.population)
        })
      })
    )
  })

  it('topPopularLocations は最大 n 件', () => {
    fc.assert(
      fc.property(locations, fc.nat(20), (all, n) => {
        expect(App.topPopularLocations(all, n)).toHaveLength(
          Math.min(n, all.length)
        )
      })
    )
  })

  it('validateRating は 0 以上 5 以下だけを受け付ける', () => {
    fc.assert(
      fc.property(fc.double({ noNaN: true }), (rating) => {
        expect(Result.isSuccess(App.validateRating(rating))).toBe(
          rating >= 0 && rating <= 5
        )
      })
    )
  })
})

describe('Chapter 12.2: バリデーション', () => {
  it('validateAttractionName は前後の空白を除く', () => {
    expect(App.validateAttractionName('  Tower ')).toEqual(
      Result.succeed('Tower')
    )
    expect(Result.isFailure(App.validateAttractionName('  '))).toBe(true)
  })

  it('validateLimit と validatePopulation', () => {
    expect(App.validateLimit(1)).toEqual(Result.succeed(1))
    expect(Result.isFailure(App.validateLimit(0))).toBe(true)
    expect(App.validatePopulation(0)).toEqual(Result.succeed(0))
    expect(Result.isFailure(App.validatePopulation(-1))).toBe(true)
  })
})
