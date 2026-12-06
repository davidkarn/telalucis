// The site's footer, under every page but the admin panel's and the research section's (which
// fill the screen): the license, the contact page, a link to the source code, and one to the Latin
// study site
import { createElement as __ } from 'react'
import { Link, useLocation } from 'react-router'
import './footer.scss'

const SOURCE_URL = 'https://github.com/davidkarn/telalucis';

// The Latin study site
const LATIN_STUDY_URL = 'https://latinstudy.telalucis.org';

const HIDDEN_ON = ['/tl-admin', '/research', '/chats'];

export const Footer = () => {
  const { pathname } = useLocation();

  if (HIDDEN_ON.some((prefix) => pathname.startsWith(prefix))) {
    return null;
  }
  else {
    return (
      __('footer', {className: 'site-footer'},
        __(Link, {to: '/license'}, 'License'),
        __(Link, {to: '/contact'}, 'Contact'),
        __('a', {href: SOURCE_URL, rel: 'noopener'},
          'GitHub',
        ),
        __('a', {href: LATIN_STUDY_URL, rel: 'noopener'}, 'Latin study'),
      )
    );
  }
};
