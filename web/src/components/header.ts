import { createElement as __, useEffect, useRef, useState } from 'react'
import { Link } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { Menu, X } from 'lucide-react';
import { currentUserQuery } from '../queries';
import { AccountLink } from './account_link';
import './header.scss';

type NavLink = { href: string, label: string };

// The site's sections, on the left of the navbar
const SECTIONS: NavLink[] = [
  { href: '/', label: 'Library' },
  { href: '/authors', label: 'By author' },
  { href: '/journals', label: 'Journals' },
  { href: '/search', label: 'Search' },
];

// For a signed-in reader, after the sections
const RESEARCH: NavLink = { href: '/research', label: 'Research' };

// Works and authors to go straight to, on the right. The ids are the authors table's rows for
// Aristotle and Thomas Aquinas (migrations/0020_create_authors.ts).
const FEATURED: NavLink[] = [
  { href: '/authors/56', label: 'Aristotle' },
  { href: '/authors/119', label: 'Aquinas' },
  { href: '/books/douay-rheims', label: 'Douay-Rheims' },
];

// Links going to the page in the app (no reload); onFollow: called when one is followed
const navLinks = (links: NavLink[], onFollow?: () => void) => links.map((link) => (
  __(Link, {key: link.href, className: 'navbar-link', to: link.href, onClick: onFollow}, link.label)
));

// The site's name, signing in or the reader's account (AccountLink), and the navbar; on a narrow
// screen, the navbar's links are in a menu opened by a button, closed by a press outside it
export const Header = () => {
  const [menuOpen, setMenuOpen] = useState(false);
  const menu                    = useRef<HTMLDivElement>(null);
  const menuLabel               = menuOpen ? 'Close menu' : 'Open menu';
  const current                 = useQuery(currentUserQuery());
  const sections                = current.data?.user ? [...SECTIONS, RESEARCH] : SECTIONS;

  useEffect(() => {
    if (!menuOpen) {
      return undefined;
    }
    else {
      const closeOutside = (e: PointerEvent) => {
        if (menu.current !== null && !menu.current.contains(e.target as Node)) {
          setMenuOpen(false);
        }
      };
      document.addEventListener('pointerdown', closeOutside);
      return () => document.removeEventListener('pointerdown', closeOutside);
    }
  }, [menuOpen]);

  return (
    __('header', {className: 'site-header'},
      __(Link, {to: '/'},
        __('div', {className: 'site-name'},
          __('img', {src: '/logo.svg', id: 'site-logo', alt: ''}),
          __('div', {}, "Tela Lucis"),
        )
      ),
      __('div', {className: 'separator'}),
      __('nav', {className: 'navbar'},
        navLinks(sections),
        __('div', {className: 'spacer'}),
        navLinks(FEATURED),
        __(AccountLink, {}),
      ),
      __('div', {className: 'navbar-menu', ref: menu},
        __('button', {
          type:            'button',
          className:       'navbar-menu-button',
          title:           menuLabel,
          'aria-label':    menuLabel,
          'aria-expanded': menuOpen,
          onClick:         () => setMenuOpen(!menuOpen),
        }, menuOpen ? __(X, {}) : __(Menu, {})),
        menuOpen && __('nav', {className: 'navbar-dropdown'},
          navLinks(sections, () => setMenuOpen(false)),
          __('hr', {}),
          navLinks(FEATURED, () => setMenuOpen(false)),
        )
      )
    )
  )
};
