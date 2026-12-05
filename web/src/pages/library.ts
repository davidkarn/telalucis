// The library's books, a card each, searchable by title and author and paged
// (/library); or its works in Latin only (/library/latin)
import { createElement as __ } from 'react'
import { Link } from 'react-router'
import { Header } from '../components/header';
import { Library } from '../components/library';
import { useDocumentTitle } from '../lib';
import './library.scss';

export default function LibraryPage({latin = false}: {latin?: boolean}) {
  useDocumentTitle(latin ? 'Tela Lucis - Latin works' : 'Tela Lucis - Library');

  return (
    __('main', {className: 'home'},
      __(Header, {}),
      latin
        ? __(Library, {
          heading:     'Latin works',
          subheading:  __(Link, {to: '/library'}, 'All works in the library'),
          language:    'la',
          searchLabel: 'Search Latin titles and authors',
        })
        : __(Library, {heading: 'Library', searchLabel: 'Search titles and authors'})
    )
  );
}
