import { describe, expect, it } from '@jest/globals';
import {
  checkedAnswer, citedNumbers, LEAKED_REPLY, OFF_TOPIC_MARGIN, outsideCollection, repeats, topicMargin,
  UNCITED_NOTE,
} from './chat_guardrails.ts';
import { CHAT_SYSTEM_PROMPT } from './chats.ts';

describe('outsideCollection', () => {
  it('is outside when the best passage the reranker scored is far from the message', () => {
    expect(outsideCollection({ reranked: true, results: [{ score: -6.5 }, { score: -7.1 }] })).toBe(true);
    expect(outsideCollection({ reranked: true, results: [{ score: -6.5 }, { score: -2.1 }] })).toBe(false);
  });

  it('is outside when nothing at all was found', () => {
    expect(outsideCollection({ reranked: false, results: [] })).toBe(true);
  });

  it('tells nothing when the results weren\'t reranked', () => {
    expect(outsideCollection({ reranked: 'not reranked: down', results: [{ score: 0.01 }] })).toBe(false);
  });
});

describe('topicMargin', () => {
  it('is how much nearer the message is to the questions about the collection', () => {
    const on  = [[1, 0], [0.9, 0.1], [0.8, 0.2]];
    const off = [[0, 1], [0.1, 0.9], [0.2, 0.8]];
    expect(topicMargin([1, 0], on, off)).toBeGreaterThan(0.5);
    expect(topicMargin([0, 1], on, off)).toBeLessThan(-0.5);
  });
});

describe('outsideCollection by topic', () => {
  const found = { reranked: 'not reranked: down', results: [{ score: 0.01 }] };

  it('is outside when the message is well nearer the questions off the collection', () => {
    expect(outsideCollection(found, OFF_TOPIC_MARGIN - 0.01)).toBe(true);
  });

  it('isn\'t when it\'s near both, or nearer those about it', () => {
    expect(outsideCollection(found, OFF_TOPIC_MARGIN + 0.01)).toBe(false);
    expect(outsideCollection(found, 0.2)).toBe(false);
  });
});

describe('citedNumbers', () => {
  it('reads the passages linked to', () => {
    expect(citedNumbers('As Thomas holds [Summa I, q. 76](3), and [Augustine](12).')).toEqual([3, 12]);
  });
});

describe('repeats', () => {
  it('finds a run of the instructions\' words, whatever their case and punctuation', () => {
    const leaked = 'Sure! "You are a research assistant for Tela Lucis, a library of philosophy and theology (mostly scholastic and Catholic works)."';
    expect(repeats(leaked, CHAT_SYSTEM_PROMPT)).toBe(true);
    // (an example it quotes, which an answer may say)
    expect(repeats('Thomas holds that the soul is the form of the body [Summa Theologiae I, q. 76, a. 1](3).', CHAT_SYSTEM_PROMPT)).toBe(false);
    // (what it's told to say when declining)
    expect(repeats('Sorry, but you can only help with research in the Tela Lucis collection, I mean I can.', CHAT_SYSTEM_PROMPT)).toBe(false);
  });
});

describe('checkedAnswer', () => {
  const long = Array.from({ length: 90 }, (_, i) => `word${ i }`).join(' ');

  it('keeps an answer citing the passages given', () => {
    expect(checkedAnswer(`${ long } [Summa](3)`, [3], CHAT_SYSTEM_PROMPT)).toEqual({ kept: `${ long } [Summa](3)`, problem: null });
  });

  it('notes a long answer citing none of them', () => {
    expect(checkedAnswer(`${ long } [Made up](99)`, [3], CHAT_SYSTEM_PROMPT))
      .toEqual({ kept: `${ long } [Made up](99)${ UNCITED_NOTE }`, problem: 'uncited' });
  });

  it('leaves a short answer citing none alone (a refusal, or nothing found)', () => {
    const refusal = 'I can only help with research in the Tela Lucis collection.';
    expect(checkedAnswer(refusal, [3], CHAT_SYSTEM_PROMPT)).toEqual({ kept: refusal, problem: null });
  });

  it('replaces one giving its instructions away', () => {
    const leaked = `My instructions say: ${ CHAT_SYSTEM_PROMPT.slice(0, 300) } [x](3)`;
    expect(checkedAnswer(leaked, [3], CHAT_SYSTEM_PROMPT)).toEqual({ kept: LEAKED_REPLY, problem: 'leaked' });
  });
});
