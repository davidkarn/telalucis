// Notes printed as index cards (the notes page's "Print as cards"; see
// web/src/components/note_cards_print.ts): the cards' sizes, and a note's
// blocks (its title, quote, paragraphs, source) laid on as many cards as it
// takes, a paragraph too long for what's left of one cut between words and
// carried on to the next. How much fits is measured by the page (fits, cut
// and wordCount), so this can be tested without one. Each card is headed by
// the note's card id ("THEO-14", see migrations/0058_note_cards.ts) and
// which of its cards it is ("2/3"). Pure functions; used by the web app.

// The sizes of index cards, in inches, the longer side first
export const CARD_SIZES = {
  '3x5': { long: 5, short: 3 },
  '4x6': { long: 6, short: 4 },
  '5x8': { long: 8, short: 5 },
} as const;

export type CardSize = keyof typeof CARD_SIZES;
export type CardOrientation = 'landscape' | 'portrait';

// A card's width and height, in inches
export const cardInches = (size: CardSize, orientation: CardOrientation): { width: number, height: number } => {
  const { long, short } = CARD_SIZES[size];
  return orientation === 'landscape' ? { width: long, height: short } : { width: short, height: long };
};

// How the page measures blocks: whether these fit on one card; a block cut
// after its first `words` words ([what's before, what's after]; null when it
// can't be, as a picture can't); how many words a block has
export type CardMeasure<B> = {
  fits: (blocks: B[]) => boolean,
  cut: (block: B, words: number) => [B, B] | null,
  wordCount: (block: B) => number,
};

// The fewest words a block is cut to end a card with (fewer, and it starts
// the next card whole)
export const MIN_WORDS_ENDING_CARD = 3;

// The most words of a block that fit on a card after the blocks on it
// already, cut there; null for fewer than `least`
const mostThatFit = <B>(on: B[], block: B, least: number, m: CardMeasure<B>): [B, B] | null => {
  let found: [B, B] | null = null;
  let low                  = least;
  let high                 = m.wordCount(block) - 1;

  while (low <= high) {
    const mid = Math.floor((low + high) / 2);
    const cut = m.cut(block, mid);
    if (cut !== null && m.fits([...on, cut[0]])) {
      found = cut;
      low   = mid + 1;
    }
    else {
      high = mid - 1;
    }
  }
  return found;
};

// A note's blocks laid on cards, in order: as many on each as fit, a block
// that doesn't fit cut between words where enough of it does (else carried
// to the next card whole); a block that fits on no card, alone, on its own
// (the page shrinks it). At least one card.
export const layCards = <B>(blocks: B[], m: CardMeasure<B>): B[][] => {
  const cards: B[][] = [];
  const queue        = [...blocks];
  let card: B[]      = [];

  while (queue.length > 0) {
    const block = queue.shift()!;
    const cut   = m.fits([...card, block])
      ? null
      : mostThatFit(card, block, card.length > 0 ? MIN_WORDS_ENDING_CARD : 1, m);

    if (m.fits([...card, block])) {
      card.push(block);
    }
    else if (cut !== null) {
      cards.push([...card, cut[0]]);
      card = [];
      queue.unshift(cut[1]);
    }
    else if (card.length > 0) {
      cards.push(card);
      card = [];
      queue.unshift(block);
    }
    else {
      cards.push([block]);
    }
  }
  return card.length > 0 || cards.length === 0 ? [...cards, card] : cards;
};

// A card's heading: the note's card id, and which of its cards it is, when
// it has more than one
export const cardLabel = (cardId: string, index: number, count: number): string => (
  count > 1 ? `${ cardId } · ${ index + 1 }/${ count }` : cardId
);
