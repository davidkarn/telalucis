// The contact page (/contact): a form for a reader's name, email and message,
// sent by email to the site's owner (POST /contact); or, come from text
// selected on a book's page ("Report an error", see
// components/note_selection.ts), a report of an error there: the words
// quoted, the book and page shown above the form and sent with it. A
// signed-in reader's name and email are filled in.
import { createElement as __, useState } from 'react'
import { Link, useLocation } from 'react-router'
import { useMutation, useQuery } from '@tanstack/react-query'
import { sendContactMessage } from '../api'
import { currentUserQuery } from '../queries'
import { reportOf } from '../core/contact'
import { openBooksPath } from '../core/open_books'
import { Header } from '../components/header'
import { useDocumentTitle } from '../lib'
import './library.scss'
import './contact.scss'

export default function ContactPage() {
  const location = useLocation();
  const report   = reportOf(location.state);
  useDocumentTitle(report === null ? 'Tela Lucis - Contact' : 'Tela Lucis - Report an error');

  return (
    __('main', {className: 'contact-page'},
      __(Header, {}),
      __('article', {className: 'contact'},
        __('h1', {}, report === null ? 'Contact' : 'Report an error'),
        __(ContactForm, {key: location.key, report}),
      )
    )
  );
}

function ContactForm({report}: {report: ReturnType<typeof reportOf>}) {
  const user                    = useQuery(currentUserQuery()).data?.user ?? null;
  const [name, setName]         = useState(user?.name ?? '');
  const [email, setEmail]       = useState(user?.email ?? '');
  const [message, setMessage]   = useState('');
  // the hidden field robots fill in
  const [website, setWebsite]   = useState('');
  const send                    = useMutation({
    mutationFn: () => sendContactMessage({
      name, email, message, website,
      report: report === null ? null : { quote: report.quote, bookId: report.bookId, pageNumber: report.pageNumber },
    }),
  });
  const page = report === null
    ? ''
    : report.printedPageNumber.length > 0 ? `page ${report.printedPageNumber}` : `page ${report.pageNumber}`;

  if (send.isSuccess) {
    return (
      __('div', {className: 'contact-sent'},
        __('p', {}, 'Thank you: your message has been sent. We\'ll reply to ', __('b', {}, email), ' if need be.'),
        report !== null && __('p', {},
          __(Link, {to: openBooksPath([{bookId: report.bookId, pageId: report.pageNumber}])}, `Back to ${report.bookTitle}, ${page}`)),
      )
    );
  }
  else {
    return (
      __('form', {
        className: 'contact-form',
        onSubmit:  (e: React.FormEvent) => {
          e.preventDefault();
          send.mutate();
        },
      },
        report === null
          ? __('p', {className: 'muted'}, 'Write to us with a question, a correction or a suggestion.')
          : __('div', {className: 'contact-report'},
            __('p', {},
              'In ', __(Link, {to: openBooksPath([{bookId: report.bookId, pageId: report.pageNumber}])},
                __('cite', {}, report.bookTitle), `, ${page}`), ':'),
            report.quote.length > 0 && __('blockquote', {}, report.quote),
            __('p', {className: 'muted'}, 'Say what\'s wrong: a word misread, text missing or out of place, a citation linked wrongly.'),
          ),
        __('label', {},
          __('span', {}, 'Name'),
          __('input', {
            type: 'text', required: true, maxLength: 200, autoComplete: 'name', value: name,
            onChange: (e: React.ChangeEvent<HTMLInputElement>) => setName(e.target.value),
          }),
        ),
        __('label', {},
          __('span', {}, 'Email'),
          __('input', {
            type: 'email', required: true, maxLength: 320, autoComplete: 'email', value: email,
            onChange: (e: React.ChangeEvent<HTMLInputElement>) => setEmail(e.target.value),
          }),
        ),
        __('label', {},
          __('span', {}, report === null ? 'Message' : 'What\'s wrong'),
          __('textarea', {
            required: true, maxLength: 5000, rows: 7, value: message, autoFocus: report !== null,
            onChange: (e: React.ChangeEvent<HTMLTextAreaElement>) => setMessage(e.target.value),
          }),
        ),
        // (hidden from people, offscreen; robots fill it in)
        __('label', {className: 'contact-website', 'aria-hidden': true},
          'Website',
          __('input', {
            type: 'text', tabIndex: -1, autoComplete: 'off', value: website,
            onChange: (e: React.ChangeEvent<HTMLInputElement>) => setWebsite(e.target.value),
          }),
        ),
        send.isError && __('p', {className: 'error'}, send.error.message),
        __('div', {className: 'contact-actions'},
          __('button', {type: 'submit', className: 'primary', disabled: send.isPending}, send.isPending ? 'Sending…' : 'Send'),
        ),
      )
    );
  }
}
