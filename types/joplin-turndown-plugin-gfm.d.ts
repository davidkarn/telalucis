// @joplin/turndown-plugin-gfm has no types of its own: its plugins, as
// TurndownService.use takes them (see core/markdown.ts)
declare module '@joplin/turndown-plugin-gfm' {
  import type TurndownService from 'turndown';

  export const gfm: TurndownService.Plugin;
  export const tables: TurndownService.Plugin;
  export const strikethrough: TurndownService.Plugin;
  export const taskListItems: TurndownService.Plugin;
}
