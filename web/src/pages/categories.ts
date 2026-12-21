// The categories of the library's books, by group, each with how many books
// it holds, the most first, a category's name opening its page (CategoryPage):
// one group's (/categories?group=era, its name in any case), or every group's
// (/categories). The home page links here to browse by era, audience and
// school of thought.
import { createElement as __ } from 'react'
import { Link, useSearchParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import type { GroupOfCategories } from '../api'
import { categoryGroupsQuery } from '../queries'
import { categoryGroupPath, categoryPath } from '../core/categories'
import { Header } from '../components/header'
import { LoadingSpinner } from '../components/loading_spinner'
import { formatCount, useDocumentTitle } from '../lib'
import './library.scss'
import './categories.scss'

export default function CategoriesPage() {
  const [searchParams] = useSearchParams();
  const group          = searchParams.get('group')?.trim() ?? '';
  const result         = useQuery(categoryGroupsQuery(group.length > 0 ? [group] : []));
  const groups         = result.data?.groups ?? [];
  const heading        = group.length > 0 && groups.length === 1 ? groups[0].name : 'Categories';
  useDocumentTitle(`Tela Lucis - ${heading}`);

  return (
    __('main', {className: 'home categories-page'},
      __(Header, {}),
      __('section', {className: 'page-body'},
        __('section', {className: 'home-library'},
          __('div', {className: 'library-header'},
            __('h1', {}, heading),
          ),
          match(result)
            .with({status: 'pending'}, () => __(LoadingSpinner, {}))
            .with({status: 'error'}, (r) => __('p', {className: 'error'}, "Couldn't load the categories: ", r.error.message))
            .otherwise(() => (
              groups.length === 0
                ? __('p', {className: 'muted'},
                  group.length > 0 ? `No category group called “${group}”. ` : 'No categories. ',
                  __(Link, {to: categoryGroupPath()}, 'All categories'))
                : __('div', {className: 'category-groups'},
                  groups.map((g) => __(CategoryGroup, {key: g.name, group: g, titled: groups.length > 1})),
                  group.length > 0 && __(Link, {className: 'category-groups-all', to: categoryGroupPath()},
                    'All categories'),
                )
            ))
        )
      )
    )
  );
}

// A group's categories, its name above them when the page shows several
function CategoryGroup({group, titled}: {group: GroupOfCategories, titled: boolean}) {
  return (
    __('section', {className: 'category-group'},
      titled && __('h2', {}, __(Link, {to: categoryGroupPath(group.name)}, group.name)),
      __('ul', {className: 'category-counts'},
        group.categories.map((c) => (
          __('li', {key: c.id},
            __(Link, {to: categoryPath(c.id)}, c.name),
            __('span', {className: 'category-count'}, formatCount(c.bookCount)),
          )
        ))
      )
    )
  );
}
