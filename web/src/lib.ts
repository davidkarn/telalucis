import { useEffect, useState, type RefObject } from 'react';
import { useSearchParams } from 'react-router';

export function assertCond(condition: boolean, msg?: string): asserts condition {
  if (!condition) {throw new Error(msg ?? "Assertion Failed");}
};

// A date and time as people here read them, in their locale and time zone ("Oct 1, 2026, 9:27 PM")
export const formatDateTime = (iso: string): string => (
  new Date(iso).toLocaleString(undefined, { dateStyle: 'medium', timeStyle: 'short' })
);

// A count with its thousands separated ("354,105")
export const formatCount = (n: number): string => n.toLocaleString('en-US');

// An element's width in rem, kept up to date as it resizes (0 until it's
// laid out)
export const useWidthInRem = (ref: RefObject<HTMLElement | null>): number => {
  const [width, setWidth] = useState(0);

  useEffect(() => {
    const el = ref.current;
    if (el === null) {
      return undefined;
    }
    else {
      const rem      = parseFloat(getComputedStyle(document.documentElement).fontSize) || 16;
      const observer = new ResizeObserver(([entry]) => {
        setWidth((entry?.contentRect.width ?? 0) / rem);
      });
      observer.observe(el);
      return () => observer.disconnect();
    }
  }, [ref]);

  return width;
};

export const range = (numOfEls: number): number[] => (
  Array.from({ length: numOfEls }, (_, n) => n)
);

// Sets the page's title (document.title) while the component is shown, putting back the one
// before it after; leaves it be while title is null (still loading)
export const useDocumentTitle = (title: string | null): void => {
  useEffect(() => {
    if (title === null) {
      return undefined;
    }
    else {
      const before   = document.title;
      document.title = title;
      return () => {
        document.title = before;
      };
    }
  }, [title]);
};

// A value as it was once it last stopped changing for `ms`
export const useDebounced = <T>(value: T, ms: number): T => {
  const [settled, setSettled] = useState(value);

  useEffect(() => {
    const timer = setTimeout(() => setSettled(value), ms);
    return () => clearTimeout(timer);
  }, [value, ms]);

  return settled;
};

// A search param of the page's URL ('' for none) as an input's draft: what's
// typed is written to the URL once it stops changing for `ms` (replacing the
// URL, not adding to the history), and a change to the param made elsewhere
// (a link, another component) is taken into the draft. The draft, and its
// setter.
export const useDebouncedSearchParam = (key: string, ms: number): [string, (v: string) => void] => {
  const [params, setParams] = useSearchParams();
  const value               = params.get(key) ?? '';
  const [draft, setDraft]   = useState(value);
  const [seen, setSeen]     = useState(value);
  const settled             = useDebounced(draft, ms);

  // the param changed: taken into the draft, unless it's the draft as it
  // settled, written here (more may have been typed since)
  if (value !== seen) {
    setSeen(value);
    if (value !== settled) {
      setDraft(value);
    }
  }

  useEffect(() => {
    if (settled === draft && settled !== value) {
      setParams((before) => {
        const after = new URLSearchParams(before);
        if (settled.length > 0) {
          after.set(key, settled);
        }
        else {
          after.delete(key);
        }
        return after;
      }, {replace: true});
    }
  }, [settled, draft, value, key, setParams]);

  return [draft, setDraft];
};
