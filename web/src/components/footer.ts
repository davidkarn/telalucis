// The site's footer, under the page (seen by scrolling to its end), one line of the same height
// on every page (footer.scss) but the admin panel's and the research section's, which fill the
// screen: the license, the contact page, the page for suggesting a book, a link to the source
// code, and one to the Latin study site. While it's shown, the body has the class has-footer,
// which keeps it at the bottom of the screen on a page shorter than the screen.
import { createElement as __, useEffect } from 'react'
import { Link, useLocation } from 'react-router'
import './footer.scss'

const SOURCE_URL = 'https://github.com/davidkarn/telalucis';

// The Latin study site
const LATIN_STUDY_URL = 'https://latinstudy.telalucis.org';

const HIDDEN_ON = ['/tl-admin', '/research', '/chats'];

export const Footer = () => {
  const { pathname } = useLocation();
  const hidden       = HIDDEN_ON.some((prefix) => pathname.startsWith(prefix));

  useEffect(() => {
    document.body.classList.toggle('has-footer', !hidden);
    return () => document.body.classList.remove('has-footer');
  }, [hidden]);

  if (hidden) {
    return null;
  }
  else {
    return (
      __('footer', {className: 'site-footer'},
        __(Link, {to: '/license'}, 'License'),
        __(Link, {to: '/contact'}, 'Contact'),
        __(Link, {to: '/suggest-a-book'}, 'Suggest a book'),
        __('a', {href: SOURCE_URL, rel: 'noopener'},
          'GitHub',
        ),
        __('a', {href: LATIN_STUDY_URL, rel: 'noopener'}, 'Latin study'),
      )
    );
  }
};
