// A category's page (pages/category.ts): its books, narrowed by other
// categories (?with=12,34), at /categories/<id>
export const categoryPath = (categoryId: string, withIds: string[] = []): string => (
  `/categories/${encodeURIComponent(categoryId)}`
    + (withIds.length > 0 ? `?with=${withIds.map(encodeURIComponent).join(',')}` : '')
);

// The page of a group's categories (pages/categories.ts), at /categories?group=<name>, or of
// every group's, at /categories
export const categoryGroupPath = (group?: string): string => (
  group === undefined ? '/categories' : `/categories?${new URLSearchParams({group: group.toLowerCase()})}`
);

// The categories a page is narrowed by, from its ?with= (ids only, none twice)
export const withIdsOf = (raw: string | null): string[] => (
  [...new Set((raw ?? '').split(',').map((id) => id.trim()).filter((id) => /^[1-9]\d*$/.test(id)))]
);

// withIds with `id` added, or taken out when it's there
export const toggled = (withIds: string[], id: string): string[] => (
  withIds.includes(id) ? withIds.filter((w) => w !== id) : [...withIds, id]
);
