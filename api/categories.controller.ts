// The categories of books (Subject: Theology, Genre: Summa...) by group, with
// how many books each holds (GET /categories?groups=<names>&length=<n>); and
// one category: what it is, and the other categories its books are in, with
// how many, to narrow it by (GET /categories/{categoryId}?with=<ids>: among
// the books in those too, which are narrowedBy). Its books are GET
// /books?categoryIds=.
import { BadRequestException, Controller, Get, Inject, NotFoundException, Param, Query } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { CategoryQueries } from '../model/categories.ts';
import { CopyrightStatusCheckSql } from '../model/copyright_status_checks.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';
import { id_param, optional_int_param, string_param } from './params.ts';

// Ids given as "12,34" (none for nothing); 400 for one that isn't an id
export const idList = (name: string, raw: unknown): string[] => {
  if (raw === undefined || raw === '') {
    return [];
  }
  else if (typeof raw !== 'string') {
    throw new BadRequestException(`${ name } must be ids separated by commas`);
  }
  else {
    return [...new Set(raw.split(',').map((id) => id_param(name, id.trim())))];
  }
};

@Controller('categories')
export class CategoriesController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  @Get()
  async list(@Query('groups') groups?: unknown, @Query('length') length?: unknown) {
    const names = (string_param('groups', groups) ?? '').split(',')
      .map((n) => n.trim())
      .filter((n) => n.length > 0);

    return {
      groups: await CategoryQueries.findGroupsOfCategories(
        this.db, names, optional_int_param('length', length, 1, 100),
        CopyrightStatusCheckSql.withheldBookIds,
      ),
    };
  }

  @Get(':categoryId')
  async get(@Param('categoryId') categoryId: string, @Query('with') withIds?: unknown) {
    const id       = id_param('categoryId', categoryId);
    const category = await CategoryQueries.findCategory(this.db, id);

    if (category === undefined) {
      throw new NotFoundException(`No category with id ${ categoryId }`);
    }
    else {
      const narrowed = idList('with', withIds).filter((w) => w !== id);
      const facets   = await CategoryQueries.findBookFacets(
        this.db, [id, ...narrowed], CopyrightStatusCheckSql.isShownInSearches,
      );
      // the categories it's narrowed by, as they are (none there left out)
      const narrowedBy = (await Promise.all(narrowed.map((w) => CategoryQueries.findCategory(this.db, w))))
        .filter((c) => c !== undefined);
      return { category, narrowedBy, facets };
    }
  }
}
