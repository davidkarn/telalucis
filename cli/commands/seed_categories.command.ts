// Add the category groups and categories the collection starts with (see
// core/default_categories.ts), bringing those there already up to date; none
// are removed. Run it again after changing them.
//   npm run cli -- seed-categories
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { DEFAULT_CATEGORY_GROUPS } from '../../core/default_categories.ts';
import { CategoryActions } from '../../model/categories.ts';

@Command({
  name:        'seed-categories',
  description: 'Add the default category groups and categories, updating those there already',
})
export class SeedCategoriesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  async run(): Promise<void> {
    const count = await CategoryActions.seedCategoryGroups(this.db, DEFAULT_CATEGORY_GROUPS);

    console.log(`${ DEFAULT_CATEGORY_GROUPS.length } groups, ${ count } categories`);
  }
}
