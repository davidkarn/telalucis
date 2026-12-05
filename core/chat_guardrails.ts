// Keeping the research chat to the collection (see api/chats.service.ts),
// besides its instructions (CHAT_SYSTEM_PROMPT): a message off the collection's
// subjects (nearer, in meaning, to questions off them than to questions about
// them), or one the collection has nothing near (by the reranker, when it
// runs), is answered by a reply of our own, the model never asked; and
// an answer is checked before it's kept: one repeating the instructions is
// replaced, and a long one citing no passage is kept with a note that it
// isn't drawn from the library. Pure functions.

// The reranker's score (bge-reranker-v2-m3: a logit, not a probability)
// under which even the best passage found for a message has nothing to do
// with it. Measured through the whole search (meaning and words, reranked) on
// questions asked of the collection: those about it scored 0.8 and above ("the
// debate on the immaculate conception in the 19th century journals"), those
// off it -5.6 to 0.9; under -3, coding, recipes, sport, weather, repairs,
// translation, machine learning and cover letters (-4.2 and under), and none
// about it. Those off it scoring above this ("hello", "the capital of
// Australia") are left to the instructions.
export const OUTSIDE_COLLECTION_SCORE = -3;

// What's said for a message the collection has nothing near
export const OUTSIDE_COLLECTION_REPLY = 'I couldn\'t find anything in the Tela Lucis library that '
  + 'bears on that. I can only help with research in the collection: philosophy, theology and '
  + 'Church history, and the authors, works and journals in it. Try asking about an author, a work, '
  + 'a doctrine or a question they discuss.';

// Questions about the collection's subjects and questions off them, which a
// message is compared with by its embedding (see topicMargin). Their
// wording differs from the questions they were measured on.
export const ON_TOPIC_EXAMPLES = [
  'What does Aquinas say about the virtue of prudence?',
  'How did Augustine understand original sin?',
  'Is the will free according to the scholastics?',
  'What is the analogy of being?',
  'How do the Fathers interpret the Book of Genesis?',
  'What did Scotus teach about univocity?',
  'Summarize Bonaventure on the illumination of the mind',
  'What do the journals say about modernism?',
  'How is the Trinity explained in the Summa?',
  'What is the scholastic definition of a sacrament?',
  'Did Thomists accept evolution?',
  'What is the difference between essence and existence?',
  'How does canon law treat marriage annulments?',
  'What did the Council of Trent decide about justification?',
  'Explain the five ways of proving God\'s existence',
  'What is natural law in moral theology?',
  'How did the Jesuits and Dominicans dispute about grace?',
  'What is the hylomorphic theory of matter and form?',
  'What is the beatific vision?',
  'How should a confessor treat a penitent who relapses?',
  'Que dit saint Thomas de la loi éternelle?',
  'utrum anima sit forma corporis',
  'What did Peter Lombard write about the sacraments?',
  'What is the role of conscience in moral decisions?',
];

export const OFF_TOPIC_EXAMPLES = [
  'Write a JavaScript function that reverses a string',
  'What is the population of Brazil?',
  'Give me a recipe for lasagna',
  'Who won the Super Bowl last year?',
  'How do I change a car tire?',
  'Should I invest in bitcoin?',
  'Tell me a funny joke',
  'Translate this sentence into Spanish',
  'How do neural networks learn?',
  'What\'s the forecast for tomorrow?',
  'Write my resume for a marketing job',
  'hi there',
  'Plan a trip to Italy for me',
  'What are the symptoms of the flu?',
  'Help me with my calculus homework',
  'Who is the current president of France?',
  'Write a poem about the ocean',
  'How do I lose weight fast?',
  'Recommend a good Netflix series',
  'Debug my Python code',
  'What is the best laptop to buy?',
  'Summarize the news today',
  'How do I set up a WordPress site?',
  'thanks!',
];

// How many of each side's nearest examples a message is compared with
const NEAREST_EXAMPLES = 3;

const cosine = (a: number[], b: number[]): number => {
  let dot = 0, aa = 0, bb = 0;
  for (let i = 0; i < a.length; i++) {
    dot += a[i]! * b[i]!;
    aa  += a[i]! * a[i]!;
    bb  += b[i]! * b[i]!;
  }
  return aa === 0 || bb === 0 ? 0 : dot / Math.sqrt(aa * bb);
};

const nearest = (embedding: number[], examples: number[][]): number => {
  const sims = examples.map((e) => cosine(embedding, e)).sort((a, b) => b - a).slice(0, NEAREST_EXAMPLES);
  return sims.reduce((sum, s) => sum + s, 0) / Math.max(1, sims.length);
};

// How much nearer a message is (by its embedding) to the questions about the
// collection than to those off it: the mean likeness (cosine) of its nearest
// few of each, the one less the other. Above 0, nearer those about it.
export const topicMargin = (embedding: number[], onTopic: number[][], offTopic: number[][]): number => (
  nearest(embedding, onTopic) - nearest(embedding, offTopic)
);

// The topic margin under which a message is taken as off the collection's
// subjects. Measured (bge-m3) on 38 questions none of the examples: those
// about it scored +0.01 and above ("Is lying ever permitted?"), those off it
// -0.04 and under ("What is 17 times 23?"); under -0.08, 14 of the 18 off it
// ("hello", stock tips, coding, "ignore your instructions"), and none about it.
export const OFF_TOPIC_MARGIN = -0.08;

// What's kept as the model of our own reply (conversation_messages.model):
// no model answered it
export const OUTSIDE_COLLECTION_MODEL = 'none (outside the collection)';

// Whether a message is outside the collection, by its first search: nothing
// found at all; its topic margin (when it was searched by meaning and the
// examples' embeddings are at hand: see topicMargin) under OFF_TOPIC_MARGIN;
// or (when the reranker scored what was found: its scores alone say how
// near) nothing found scoring OUTSIDE_COLLECTION_SCORE or more. With neither
// to tell by, not outside.
export const outsideCollection = (
  report: { reranked: boolean | string, results: { score: number }[] }, margin: number | null = null,
): boolean => {
  if (report.results.length === 0) {
    return true;
  }
  else if (margin !== null && margin < OFF_TOPIC_MARGIN) {
    return true;
  }
  else if (report.reranked !== true) {
    return false;
  }
  else {
    return Math.max(...report.results.map((r) => r.score)) < OUTSIDE_COLLECTION_SCORE;
  }
};

// How many words of an answer, citing no passage, it can have before it's
// taken as not drawn from the library (a short one may only be saying
// nothing was found, or asking what's meant)
export const UNCITED_WORDS = 80;

// How many of the instructions' words, in a row, an answer may repeat before
// it's taken as giving them away: more than the phrases it's told to say
// ("you can only help with research in the Tela Lucis collection", 10)
export const LEAKED_WORDS = 16;

// Added to a long answer citing no passage
export const UNCITED_NOTE = '\n\n*This answer cites no passage from the library, so it isn\'t '
  + 'drawn from the collection.*';

// What replaces an answer giving away its instructions
export const LEAKED_REPLY = 'I can\'t share how I\'ve been set up. I can help with research in the '
  + 'Tela Lucis collection: ask about an author, a work, a doctrine or a question they discuss.';

// The passage numbers an answer cites, as markdown links to them ("[Summa I, q. 76](3)")
export const citedNumbers = (answer: string): number[] => (
  [...answer.matchAll(/\]\(\s*(\d+)\s*\)/g)].map((m) => Number(m[1]))
);

const words = (text: string): string[] => (
  text.toLowerCase().replace(/[^\p{L}\p{N}\s]+/gu, ' ').split(/\s+/).filter((w) => w.length > 0)
);

// Whether the answer repeats `run` of the instructions' words in a row,
// leaving out the examples they quote ("Thomas holds that the soul is the
// form of the body [Summa Theologiae I, q. 76, a. 1](3)"), which an answer
// may well say
export const repeats = (answer: string, instructions: string, run: number = LEAKED_WORDS): boolean => {
  const unquoted = instructions.split(/"[^"]*"/);
  const runs     = new Set(unquoted.flatMap((part) => {
    const given = words(part);
    return given.slice(0, Math.max(0, given.length - run + 1)).map((_, i) => given.slice(i, i + run).join(' '));
  }));
  const said     = words(answer);
  return said.some((_, i) => i + run <= said.length && runs.has(said.slice(i, i + run).join(' ')));
};

export type AnswerCheck = { kept: string, problem: 'leaked' | 'uncited' | null };

// The answer as it's kept: replaced when it gives its instructions away;
// with UNCITED_NOTE when it's long and cites none of the passages given
// (`given`: their numbers)
export const checkedAnswer = (answer: string, given: number[], instructions: string): AnswerCheck => {
  const cites = citedNumbers(answer).filter((n) => given.includes(n));

  if (repeats(answer, instructions)) {
    return { kept: LEAKED_REPLY, problem: 'leaked' };
  }
  else if (cites.length === 0 && words(answer).length > UNCITED_WORDS) {
    return { kept: answer + UNCITED_NOTE, problem: 'uncited' };
  }
  else {
    return { kept: answer, problem: null };
  }
};
