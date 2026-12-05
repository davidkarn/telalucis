// The license (/license): Tela Lucis keeps no copyright in its own work, which
// is in the public domain; its sources' status varies, and is theirs
import { createElement as __ } from 'react'
import { Link } from 'react-router'
import { Header } from '../components/header'
import { useDocumentTitle } from '../lib'
import './library.scss'
import './license.scss'

export default function LicensePage() {
  useDocumentTitle('Tela Lucis - License');

  return (
    __('main', {className: 'license-page'},
      __(Header, {}),
      __('article', {className: 'license'},
        __('h1', {}, 'License'),
        __('section', {},
          __('h2', {}, 'Our work is in the public domain'),
          __('p', {},
            'Tela Lucis does not retain any copyright. All transcription and programming work done by '
            + 'Tela Lucis is released into the public domain: the transcriptions and corrections of '
            + 'texts, the citations drawn from them and the links between them, and the source code of '
            + 'this site. You may copy, modify, publish and use it for any purpose, without asking '
            + 'permission and without attribution.'
          ),
        ),
        __('section', {},
          __('h2', {}, 'Source materials'),
          __('p', {},
            'The licensing and copyright status of the source materials may vary. The books, '
            + 'translations, journals and editions in the library come from many sources, and each '
            + 'keeps its own status: many are in the public domain, but some translations, editions '
            + 'and scans may be under copyright or published under a license of their own. Releasing '
            + 'our work into the public domain does not change the status of the works it is made from.'
          ),
          __('p', {},
            'Where a work gives its source or license, it is shown with the work. Before reusing a '
            + 'text, check the status of its source where you are.'
          ),
        ),
        __('p', {className: 'license-back'}, __(Link, {to: '/'}, 'Back to the library')),
      )
    )
  );
}
