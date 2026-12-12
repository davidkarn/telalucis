// The data a page's HTML comes with (its <script id="initial-data">, written by the API's
// server-rendered pages: bookInitialData in ../../../core/seo.ts): what the app would ask for
// first, so it shows the page without waiting for it. Read once, as the app starts (see
// seedInitialData in ../queries.ts).
import type { Book, BookPage } from '../api'

export const INITIAL_DATA_ID = 'initial-data'

// A book opened as the page's path opens it (volume, pageId: the path's), and its page when the
// path has one
export type InitialData = {
  book?: { bookId: string, volume?: number, pageId?: number, data: Book },
  page?: { bookId: string, pageId: number, data: BookPage },
}

const isObject = (v: unknown): v is Record<string, unknown> => (
  typeof v === 'object' && v !== null
)

const isOptionalInt = (v: unknown) => v === undefined || Number.isInteger(v)

// The page's initial data, as its HTML gives it; {} when it has none, or none the app can read
export const initialDataOf = (json: string | null | undefined): InitialData => {
  const parsed = (() => {
    try {
      return json === null || json === undefined ? null : JSON.parse(json) as unknown
    }
    catch {
      return null
    }
  })()

  if (!isObject(parsed)) {
    return {}
  }
  else {
    const { book, page } = parsed
    const bookOk         = isObject(book) && typeof book.bookId === 'string'
      && isOptionalInt(book.volume) && isOptionalInt(book.pageId) && isObject(book.data)
    const pageOk         = isObject(page) && typeof page.bookId === 'string'
      && Number.isInteger(page.pageId) && isObject(page.data)

    return {
      ...(bookOk ? { book: book as InitialData['book'] } : {}),
      ...(pageOk ? { page: page as InitialData['page'] } : {}),
    }
  }
}
