// The site's footer, under every page but an open book's (which fills the screen with its
// columns) and the admin panel's: the license, a link to the source code, and on the right,
// one to the Latin study site
import { createElement as __ } from 'react'
import { Link, useLocation } from 'react-router'
import './footer.scss'

const SOURCE_URL = 'https://github.com/davidkarn/telalucis';

// The Latin study site, on the right of the footer
const LATIN_STUDY_URL = 'https://latinstudy.telalucis.org';

const HIDDEN_ON = ['/books/', '/tl-admin', '/research', '/chats'];

export const Footer = () => {
  const { pathname } = useLocation();

  if (HIDDEN_ON.some((prefix) => pathname.startsWith(prefix))) {
    return null;
  }
  else {
    return (
      __('footer', {className: 'site-footer'},
        __(Link, {to: '/license'}, 'License'),
        __('a', {href: SOURCE_URL, rel: 'noopener'},
          'GitHub',
        ),
        __('a', {className: 'footer-right', href: LATIN_STUDY_URL, rel: 'noopener'}, 'Latin study'),
      )
    );
  }
};
