// The research section's paths: a signed-in reader's chats with an LLM about
// the collection (/research, a new one; /research/chats/<id>) and their notes
// on its books (/research/notes, all of them; /research/notes/unfiled, those
// in no folder; /research/notes/<folder id>). The chats were at /chats before.

export const NEW_CHAT_PATH = '/research';

export const conversationPath = (conversationId: string): string => (
  `/research/chats/${encodeURIComponent(conversationId)}`
);

export const UNFILED = 'unfiled';

// The notes listed: all of them (null), those in no folder (UNFILED), or a folder's
export const notesPath = (folder: string | null): string => (
  folder === null ? '/research/notes' : `/research/notes/${encodeURIComponent(folder)}`
);

// Where an old /chats path is now
export const researchPathOf = (conversationId: string | undefined): string => (
  conversationId === undefined ? NEW_CHAT_PATH : conversationPath(conversationId)
);
