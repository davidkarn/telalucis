// A category's page (/categories/<id>): the books in it, searchable by title
// and author and paged as the library is (components/library.ts), narrowed
// by other categories (?with=: Genre, Era, Language...), each with how many
// of the books shown it holds; a work's categories link here (pages/work.ts)
import { createElement as __, useState } from 'react'
import { Link, useParams, useSearchParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { X } from 'lucide-react'
import type { CategoryFacet, CategoryWithFacets } from '../api'
import { categoryQuery } from '../queries'
import { categoryPath, toggled, withIdsOf } from '../core/categories'
import { Header } from '../components/header'
import { Library } from '../components/library'
import { LoadingSpinner } from '../components/loading_spinner'
import { formatCount, useDocumentTitle } from '../lib'
import './library.scss'
import './category.scss'

// How many of a group's categories show before "more"
const SHOWN = 8;

export default function CategoryPage() {
  const categoryId     = useParams()['categoryId'] ?? '';
  const [searchParams] = useSearchParams();
  const withIds        = withIdsOf(searchParams.get('with')).filter((id) => id !== categoryId);
  const result         = useQuery(categoryQuery(categoryId, withIds));
  useDocumentTitle(result.data === undefined ? 'Tela Lucis' : `Tela Lucis - ${result.data.category.name}`);

  return (
    __('main', {className: 'home category-page'},
      __(Header, {}),
      match(result)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        .with({status: 'error'}, (r) => __('p', {className: 'category-notice error'}, r.error.message))
        .otherwise((r) => (
          __(Library, {
            // (keyed by its filters, so it starts again from the first page)
            key:         withIds.join(','),
            heading:     r.data.category.name,
            subheading:  __(Facets, {data: r.data, withIds}),
            categoryIds: [categoryId, ...withIds],
            searchLabel: `Search ${r.data.category.name} by title and author`,
          })
        ))
    )
  );
}

// What the category is, the categories it's narrowed by (each to take away),
// and the others its books are in, by group, to narrow it by
function Facets({data, withIds}: {data: CategoryWithFacets, withIds: string[]}) {
  const {category, facets} = data;
  const [searchParams]     = useSearchParams();
  const query              = searchParams.get('q');
  // a page narrowed (or widened) keeps its search
  const pathWith = (ids: string[]) => {
    const path = categoryPath(category.id, ids);
    return query === null ? path : `${path}${ids.length > 0 ? '&' : '?'}${new URLSearchParams({q: query})}`;
  };
  const groups   = [...new Set(facets.map((f) => f.group))];
  const chosen   = data.narrowedBy;

  return (
    __('div', {className: 'category-details'},
      __('div', {className: 'category-group-line'},
        category.group,
        category.parentName !== null && category.parentId !== null && __('span', {},
          ' · in ', __(Link, {to: categoryPath(category.parentId)}, category.parentName)),
      ),
      category.description.length > 0 && __('p', {className: 'category-description'}, category.description),
      chosen.length > 0 && __('div', {className: 'category-chosen'},
        __('span', {className: 'category-chosen-label'}, 'Narrowed to'),
        chosen.map((c) => __(Link, {key: c.id, className: 'category-chip chosen', to: pathWith(toggled(withIds, c.id)),
          title: `Show all of ${category.name} again, not only ${c.name}`},
          c.group.length > 0 && __('span', {className: 'category-chip-group'}, c.group), c.name,
          __(X, {size: 13, 'aria-label': 'remove'}))),
        __(Link, {className: 'category-clear', to: pathWith([])}, 'Clear'),
      ),
      groups.length > 0 && __('div', {className: 'category-facets'},
        groups.map((group) => __(FacetGroup, {
          key:     group,
          group,
          facets:  facets.filter((f) => f.group === group && !withIds.includes(f.id)),
          hrefFor: (id: string) => pathWith(toggled(withIds, id)),
        })),
      ),
    )
  );
}

function FacetGroup({group, facets, hrefFor}: {
  group: string, facets: CategoryFacet[], hrefFor: (id: string) => string,
}) {
  const [open, setOpen] = useState(false);
  const shown           = open ? facets : facets.slice(0, SHOWN);

  return facets.length === 0 ? null : (
    __('div', {className: 'category-facet-group'},
      __('div', {className: 'category-facet-heading'}, group),
      __('ul', {},
        shown.map((f) => __('li', {key: f.id},
          __(Link, {className: 'category-chip', to: hrefFor(f.id)},
            f.name, __('span', {className: 'category-chip-count'}, formatCount(f.bookCount))))),
        facets.length > SHOWN && __('li', {},
          __('button', {type: 'button', className: 'category-more', onClick: () => setOpen(!open)},
            open ? 'Fewer' : `${facets.length - SHOWN} more`)),
      ),
    )
  );
}
