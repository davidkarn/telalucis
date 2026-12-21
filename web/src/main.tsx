import { StrictMode, createElement as __ } from 'react'
import { createRoot } from 'react-dom/client'
import { BrowserRouter, Navigate, Route, Routes, useParams } from 'react-router'
import { QueryClientProvider } from '@tanstack/react-query'
import { queryClient, seedInitialData } from './queries.ts'
import './index.css'
import HomePage from './pages/home.ts'
import LibraryPage from './pages/library.ts'
import LicensePage from './pages/license.ts'
import WorkPage from './pages/work.ts'
import CategoryPage from './pages/category.ts'
import CategoriesPage from './pages/categories.ts'
import ContactPage from './pages/contact.ts'
import SuggestBookPage from './pages/suggest_book.ts'
import BookView from './pages/book_view.ts'
import AdminPage from './pages/admin.ts'
import AuthorsPage from './pages/authors.ts'
import AuthorPage from './pages/author.ts'
import JournalsPage from './pages/journals.ts'
import JournalPage from './pages/journal.ts'
import JournalIssuePage from './pages/journal_issue.ts'
import LoginPage from './pages/login.ts'
import SearchPage from './pages/search.ts'
import AccountPage from './pages/account.ts'
import ChatsPage from './pages/chats.ts'
import NotesPage from './pages/notes.ts'
import { researchPathOf } from './core/research.ts'
import { Footer } from './components/footer.ts'

// An old /chats path, sent on to where it is now
function OldChatPath() {
  return __(Navigate, {to: researchPathOf(useParams()['conversationId']), replace: true});
}

// the data the page's HTML came with, shown without asking for it again
seedInitialData()

createRoot(document.getElementById('root')!).render(
  __(StrictMode, {},
    __(QueryClientProvider, {client: queryClient},
      __(BrowserRouter, {},
        __(Routes, {},
          __(Route, {path: '/', element: __(HomePage)}),
          __(Route, {path: '/library', element: __(LibraryPage)}),
          __(Route, {path: '/library/latin', element: __(LibraryPage, {latin: true})}),
          __(Route, {path: '/license', element: __(LicensePage)}),
          __(Route, {path: '/works/:bookId', element: __(WorkPage)}),
          // the categories by group (?group=<name>: one group's)
          __(Route, {path: '/categories', element: __(CategoriesPage)}),
          __(Route, {path: '/categories/:categoryId', element: __(CategoryPage)}),
          __(Route, {path: '/contact', element: __(ContactPage)}),
          __(Route, {path: '/suggest-a-book', element: __(SuggestBookPage)}),
          __(Route, {path: '/authors', element: __(AuthorsPage)}),
          // one author's books
          __(Route, {path: '/authors/:authorId', element: __(AuthorPage)}),
          __(Route, {path: '/journals', element: __(JournalsPage)}),
          // a journal's issues, and an issue's articles
          __(Route, {path: '/journals/:journalId', element: __(JournalPage)}),
          __(Route, {path: '/journals/:journalId/issues/:issueId', element: __(JournalIssuePage)}),
          // one or more open books: /books/<id>[/pages/<n>]/books/<id>[/pages/<n>]... (see core/open_books.ts)
          __(Route, {path: '/books/*', element: __(BookView)}),
          // the text of the collection, searched by words and meaning: /search?q=<term>&page=<n>
          __(Route, {path: '/search', element: __(SearchPage)}),
          // signing in (with Google), and the signed-in reader's account
          __(Route, {path: '/login', element: __(LoginPage)}),
          __(Route, {path: '/account', element: __(AccountPage)}),
          // a signed-in reader's research (see core/research.ts): their chats with an LLM about
          // the collection, /research[/chats/<conversation id>], and their notes on its books,
          // /research/notes[/<folder id>|/unfiled]; the chats were at /chats[/<id>] before
          __(Route, {path: '/research', element: __(ChatsPage)}),
          __(Route, {path: '/research/chats/:conversationId', element: __(ChatsPage)}),
          __(Route, {path: '/research/notes/:folder?', element: __(NotesPage)}),
          __(Route, {path: '/chats/:conversationId?', element: __(OldChatPath)}),
          // the admin panel and its tabs: /tl-admin[/<tab>]
          __(Route, {path: '/tl-admin/*', element: __(AdminPage)}),
        ),
        __(Footer, {}),
      )
    )
  ),
)
