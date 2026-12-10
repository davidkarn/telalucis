// The page for suggesting a book for the library to add (/suggest-a-book):
// its title, author and where it may be found, and who suggests it (a
// signed-in reader's name and email filled in), kept as a suggestion and
// sent to the site's owner (POST /book-suggestions). Laid out as the contact
// page is (contact.scss).
import { createElement as __, useState } from 'react'
import { useMutation, useQuery } from '@tanstack/react-query'
import { suggestBook } from '../api'
import { currentUserQuery } from '../queries'
import { Header } from '../components/header'
import { useDocumentTitle } from '../lib'
import './library.scss'
import './contact.scss'
import './suggest_book.scss'

export default function SuggestBookPage() {
  useDocumentTitle('Tela Lucis - Suggest a book');

  return (
    __('main', {className: 'contact-page suggest-book-page'},
      __(Header, {}),
      __('article', {className: 'contact'},
        __('h1', {}, 'Suggest a book'),
        __(SuggestionForm, {}),
      )
    )
  );
}

// A text field with its label; optional ones say so
const field = (
  label: string, value: string, set: (v: string) => void,
  props: { type?: string, required?: boolean, maxLength: number, autoComplete?: string, placeholder?: string },
) => (
  __('label', {},
    __('span', {}, label, props.required === true ? null : __('span', {className: 'optional'}, ' (optional)')),
    __('input', {
      type: props.type ?? 'text', required: props.required === true, maxLength: props.maxLength,
      autoComplete: props.autoComplete ?? 'off', placeholder: props.placeholder, value,
      onChange: (e: React.ChangeEvent<HTMLInputElement>) => set(e.target.value),
    }),
  )
);

function SuggestionForm() {
  const user                  = useQuery(currentUserQuery()).data?.user ?? null;
  const [title, setTitle]     = useState('');
  const [author, setAuthor]   = useState('');
  const [url, setUrl]         = useState('');
  const [name, setName]       = useState(user?.name ?? '');
  const [email, setEmail]     = useState(user?.email ?? '');
  // the hidden field robots fill in
  const [website, setWebsite] = useState('');
  const send                  = useMutation({
    mutationFn: () => suggestBook({ title, author, url, name, email, website }),
  });

  if (send.isSuccess) {
    return (
      __('div', {className: 'contact-sent'},
        __('p', {}, 'Thank you: ', __('cite', {}, title), ' has been suggested.',
          email.length > 0 ? ' We\'ll write to you if need be.' : ''),
        __('p', {},
          __('button', {
            type:    'button',
            className: 'link',
            onClick: () => {
              setTitle('');
              setAuthor('');
              setUrl('');
              send.reset();
            },
          }, 'Suggest another'),
        ),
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
        field('Title', title, setTitle, {required: true, maxLength: 500}),
        field('Author', author, setAuthor, {required: true, maxLength: 300}),
        field('Where it can be found', url, setUrl, {
          type: 'url', maxLength: 2000, placeholder: 'https://archive.org/details/…',
        }),
        field('Your name', name, setName, {maxLength: 200, autoComplete: 'name'}),
        field('Your email', email, setEmail, {type: 'email', maxLength: 320, autoComplete: 'email'}),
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
          __('button', {type: 'submit', className: 'primary', disabled: send.isPending},
            send.isPending ? 'Sending…' : 'Suggest'),
        ),
      )
    );
  }
}
