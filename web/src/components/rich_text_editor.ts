// Editing a note's formatted text (TipTap): paragraphs, headings, bold,
// italic, underline, strikethrough, code, links, lists, task lists, quotes,
// tables and rules, with a toolbar. Images already in a note (imported from
// Evernote) are kept, and can be moved or deleted. What it makes is HTML,
// which the API cleans before keeping (core/rich_text.ts there), and the page
// again before showing it (core/note_html.ts). Loaded when first edited
// (lazy, see pages/notes.ts): the editor is too much to give every page.
import { createElement as __, type ReactNode } from 'react'
import { EditorContent, useEditor, useEditorState, type Editor } from '@tiptap/react'
import StarterKit from '@tiptap/starter-kit'
import Image from '@tiptap/extension-image'
import { TaskItem, TaskList } from '@tiptap/extension-list'
import { Table, TableCell, TableHeader, TableRow } from '@tiptap/extension-table'
import { Placeholder } from '@tiptap/extensions'
import {
  Bold, Code, Heading2, Heading3, Italic, Link as LinkIcon, List, ListOrdered, ListTodo, Minus,
  Quote, Redo2, Strikethrough, Table as TableIcon, Underline, Undo2,
} from 'lucide-react'
import { linkTarget } from '../core/note_html'
import './rich_text.scss'
import './rich_text_editor.scss'

type RichTextEditorProps = {
  html: string,
  onChange: (html: string) => void,
  placeholder?: string,
};

export default function RichTextEditor({html, onChange, placeholder}: RichTextEditorProps) {
  const editor = useEditor({
    extensions: [
      StarterKit.configure({
        heading: {levels: [1, 2, 3]},
        link:    {
          openOnClick:     false,
          autolink:        true,
          defaultProtocol: 'https',
          protocols:       ['http', 'https', 'mailto'],
          isAllowedUri:    (url) => linkTarget(url) !== null,
        },
      }),
      Image.configure({inline: false, allowBase64: false}),
      TaskList,
      TaskItem.configure({nested: true}),
      Table.configure({resizable: false}),
      TableRow,
      TableHeader,
      TableCell,
      Placeholder.configure({placeholder: placeholder ?? 'Write a note…'}),
    ],
    content:  html,
    autofocus: 'end',
    onUpdate: ({editor: e}) => onChange(e.isEmpty ? '' : e.getHTML()),
  });

  return (
    __('div', {className: 'rich-text-editor'},
      __(Toolbar, {editor}),
      __(EditorContent, {editor, className: 'rich-text-editor-content'}),
    )
  );
}

// The formatting the selection has, for the toolbar's buttons
const activeOf = (e: Editor) => ({
  bold:        e.isActive('bold'),
  italic:      e.isActive('italic'),
  underline:   e.isActive('underline'),
  strike:      e.isActive('strike'),
  code:        e.isActive('code'),
  h2:          e.isActive('heading', {level: 2}),
  h3:          e.isActive('heading', {level: 3}),
  bulletList:  e.isActive('bulletList'),
  orderedList: e.isActive('orderedList'),
  taskList:    e.isActive('taskList'),
  blockquote:  e.isActive('blockquote'),
  link:        e.isActive('link'),
  canUndo:     e.can().undo(),
  canRedo:     e.can().redo(),
});

function Toolbar({editor}: {editor: Editor}) {
  const active = useEditorState({editor, selector: ({editor: e}) => activeOf(e)});

  const button = (label: string, icon: ReactNode, run: () => void, on = false, disabled = false) => (
    __('button', {
      key:            label,
      type:           'button',
      className:      'rich-text-tool' + (on ? ' on' : ''),
      title:          label,
      'aria-label':   label,
      'aria-pressed': on,
      disabled,
      // keeping the editor's selection
      onMouseDown:    (e: React.MouseEvent) => e.preventDefault(),
      onClick:        run,
    }, icon)
  );
  const chain = () => editor.chain().focus();

  const setLink = () => {
    const before = editor.getAttributes('link')['href'] as string | undefined;
    const asked  = window.prompt('Link to (leave empty to remove the link)', before ?? 'https://');

    if (asked === null) {
      return;
    }
    else {
      const href = linkTarget(asked.trim());
      if (asked.trim().length === 0 || href === null) {
        chain().extendMarkRange('link').unsetLink().run();
      }
      else {
        chain().extendMarkRange('link').setLink({href}).run();
      }
    }
  };

  return (
    __('div', {className: 'rich-text-toolbar', role: 'toolbar', 'aria-label': 'Formatting'},
      button('Bold', __(Bold, {size: 15}), () => chain().toggleBold().run(), active.bold),
      button('Italic', __(Italic, {size: 15}), () => chain().toggleItalic().run(), active.italic),
      button('Underline', __(Underline, {size: 15}), () => chain().toggleUnderline().run(), active.underline),
      button('Strikethrough', __(Strikethrough, {size: 15}), () => chain().toggleStrike().run(), active.strike),
      button('Code', __(Code, {size: 15}), () => chain().toggleCode().run(), active.code),
      __('span', {className: 'rich-text-tool-gap'}),
      button('Heading', __(Heading2, {size: 15}), () => chain().toggleHeading({level: 2}).run(), active.h2),
      button('Subheading', __(Heading3, {size: 15}), () => chain().toggleHeading({level: 3}).run(), active.h3),
      button('Bulleted list', __(List, {size: 15}), () => chain().toggleBulletList().run(), active.bulletList),
      button('Numbered list', __(ListOrdered, {size: 15}), () => chain().toggleOrderedList().run(), active.orderedList),
      button('Checklist', __(ListTodo, {size: 15}), () => chain().toggleTaskList().run(), active.taskList),
      button('Quote', __(Quote, {size: 15}), () => chain().toggleBlockquote().run(), active.blockquote),
      __('span', {className: 'rich-text-tool-gap'}),
      button('Link', __(LinkIcon, {size: 15}), setLink, active.link),
      button('Table', __(TableIcon, {size: 15}), () => chain().insertTable({rows: 3, cols: 3, withHeaderRow: true}).run()),
      button('Divider', __(Minus, {size: 15}), () => chain().setHorizontalRule().run()),
      __('span', {className: 'rich-text-tool-gap'}),
      button('Undo', __(Undo2, {size: 15}), () => chain().undo().run(), false, !active.canUndo),
      button('Redo', __(Redo2, {size: 15}), () => chain().redo().run(), false, !active.canRedo),
    )
  );
}
