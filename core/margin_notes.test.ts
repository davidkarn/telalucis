import { describe, expect, it } from '@jest/globals';
import {
  columnEdges, inlineNotes, leadingNote, numberQuaestiunculae, quaestiunculaHeading, withNotesRead,
  withoutMarginNotes,
} from './margin_notes.ts';
import type { SuryaBlock, SuryaPage } from '../types.ts';

let order = 0;
const block = (label: string, bbox: [number, number, number, number], html: string): SuryaBlock => ({
  polygon: [], confidence: 1, label, raw_label: label, reading_order: order++, html, skipped: false, error: false, bbox,
} as unknown as SuryaBlock);

const PARAGRAPH = '<p>Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor.</p>';

// A page of two columns (300-800, 850-1350), each of two paragraphs
const page = (...more: SuryaBlock[]): SuryaPage => ({
  page:       1,
  image_bbox: [0, 0, 1632, 2112],
  blocks:     [
    block('PageHeader', [300, 100, 340, 130], '28'),
    block('Text', [300, 200, 800, 600], PARAGRAPH),
    block('Text', [300, 600, 800, 1000], '<p>ULTERIUS quæritur, Utrum frui sit actus intellectus?</p>'),
    block('Text', [850, 200, 1350, 600], PARAGRAPH),
    block('Text', [850, 600, 1350, 1000], PARAGRAPH),
    ...more,
  ],
});

const texts = (p: SuryaPage): string[] => [...p.blocks]
  .sort((a, b) => a.reading_order - b.reading_order)
  .filter((b) => b.label !== 'PageHeader')
  .map((b) => b.html.replace(/<\/?p>/g, '').slice(0, 20));

describe('columnEdges', () => {
  it('reads the outer sides of the paragraphs, past which a note runs', () => {
    expect(columnEdges(page(block('Text', [230, 1000, 800, 1400], PARAGRAPH)))).toEqual({ left: 300, right: 1350 });
  });
});

describe('leadingNote', () => {
  it('takes the note in mixed case off a paragraph, up to its text in capitals', () => {
    expect(leadingNote('<p><b>Solutio.</b> SOLUTIO. Dicendum</p>')).toEqual({ note: 'Solutio.', html: '<p>SOLUTIO. Dicendum</p>' });
    expect(leadingNote('<p><b>Solutio. SOLUTIO.</b> Dicendum</p>')).toEqual({
      note: 'Solutio.', html: '<p><b>SOLUTIO.</b> Dicendum</p>',
    });
  });

  it('keeps a verse\'s number and the text\'s words in capitals', () => {
    expect(leadingNote('<p><b>4</b> « Dicens : Peccavi</p>')).toBeUndefined();
    expect(leadingNote('<p><b>AD ALIUD</b> dicendum</p>')).toBeUndefined();
  });
});

describe('inlineNotes', () => {
  it('drops the notes run into a line, keeping a quaestiuncula\'s', () => {
    expect(inlineNotes('<p>Augustinus : « Omnis Sed contr. » « humana</p>').html).toBe('<p>Augustinus : « Omnis » « humana</p>');
    expect(inlineNotes('<p>ULTERIUS quæritur de libidine. Quæst. 2.</p>')).toEqual({
      html: '<p>ULTERIUS quæritur de libidine.</p>', quaestiuncula: 'Quæst. 2.',
    });
    expect(inlineNotes('<p>in libro LXXXIII Quæstionum, quod</p>').quaestiuncula).toBeUndefined();
  });
});

describe('quaestiunculaHeading', () => {
  it('reads the number as printed, in figures or numerals, not a reply\'s', () => {
    expect(quaestiunculaHeading('Quæstun-cula 2.')).toBe('Quæstiuncula 2.');
    expect(quaestiunculaHeading('Quest. II')).toBe('Quæstiuncula 2.');
    expect(quaestiunculaHeading('Quæst.')).toBe('Quæstiuncula.');
    expect(quaestiunculaHeading('Ad quæst. 2.')).toBeUndefined();
  });
});

describe('withoutMarginNotes', () => {
  it('drops the notes beside the columns, a quaestiuncula\'s a heading before its paragraph', () => {
    const notes = page(
      block('Text', [1370, 210, 1450, 240], '<p>Solutio.</p>'),
      block('Text', [200, 605, 290, 640], '<p>Quæstiuncula 1.</p>'),
    );
    expect(texts(withoutMarginNotes(notes))).toEqual([
      'Lorem ipsum dolor si', '<h4>Quæstiuncula 1.<', 'ULTERIUS quæritur, U', 'Lorem ipsum dolor si',
      'Lorem ipsum dolor si',
    ]);
  });

  it('drops a note run into a paragraph that runs into the margin', () => {
    const merged = page(block('Text', [230, 1000, 800, 1400], '<p><b>Ad 1.</b> AD PRIMUM dicendum</p>'));
    expect(texts(withoutMarginNotes(merged))).toContain('AD PRIMUM dicendum');
  });

  it('adds the notes read again, beside the column', () => {
    const read = withNotesRead(page(), [{ page: 1, bbox: [196, 600, 296, 630], html: '<p>Quest, 2.</p>' }]);
    expect(texts(withoutMarginNotes(read))).toContain('<h4>Quæstiuncula 2.<');
  });
});

describe('numberQuaestiunculae', () => {
  it('numbers them as read, or counted, from 1 after an article\'s heading', () => {
    const heading = (html: string) => block('SectionHeader', [0, 0, 10, 10], html);
    const pages   = numberQuaestiunculae([{
      page:       1,
      image_bbox: [0, 0, 1632, 2112],
      blocks:     [
        heading('<h4>Quæstiuncula 1.</h4>'), heading('<h4>Quæstiuncula.</h4>'), heading('<h2>ARTICULUS II.</h2>'),
        heading('<h4>Quæstiuncula 68.</h4>'), heading('<h4>Quæstiuncula 2.</h4>'),
      ],
    }]);
    expect(pages[0]!.blocks.map((b) => b.html)).toEqual([
      '<h4>Quæstiuncula 1.</h4>', '<h4>Quæstiuncula 2.</h4>', '<h2>ARTICULUS II.</h2>',
      '<h4>Quæstiuncula 1.</h4>', '<h4>Quæstiuncula 2.</h4>',
    ]);
  });
});
