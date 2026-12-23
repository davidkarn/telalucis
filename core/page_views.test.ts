import { describe, expect, it } from '@jest/globals';
import { clientIp, dayOf, isCounted, newSalt, reportedView, visitorId } from './page_views.ts';

const BROWSER = 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.0 Safari/605.1.15';

describe('visitorId', () => {
  it('is the same for a visitor with a salt, and another with another salt', () => {
    const salt = newSalt();

    expect(visitorId(salt, '203.0.113.9', BROWSER)).toBe(visitorId(salt, '203.0.113.9', BROWSER));
    expect(visitorId(salt, '203.0.113.9', BROWSER)).not.toBe(visitorId(newSalt(), '203.0.113.9', BROWSER));
    expect(visitorId(salt, '203.0.113.9', BROWSER)).toMatch(/^[0-9a-f]{16}$/);
  });

  it('tells apart visitors sharing an address by their user agents', () => {
    const salt = newSalt();

    expect(visitorId(salt, '203.0.113.9', BROWSER)).not.toBe(visitorId(salt, '203.0.113.9', 'Firefox'));
  });
});

describe('clientIp', () => {
  it('takes X-Real-IP, else the connection\'s address', () => {
    expect(clientIp({ 'x-real-ip': ' 203.0.113.9 ' }, '172.18.0.4')).toBe('203.0.113.9');
    expect(clientIp({}, '::1')).toBe('::1');
  });
});

describe('isCounted', () => {
  it('counts signed-in readers\' browsers, not bots, nor browsers asking not to be tracked', () => {
    expect(isCounted({ 'user-agent': BROWSER }, true)).toBe(true);
    expect(isCounted({ 'user-agent': 'Mozilla/5.0 (compatible; Googlebot/2.1)' }, true)).toBe(false);
    expect(isCounted({ 'user-agent': 'curl/8.7.1' }, true)).toBe(false);
    expect(isCounted({}, true)).toBe(false);
    expect(isCounted({ 'user-agent': BROWSER, dnt: '1' }, true)).toBe(false);
    expect(isCounted({ 'user-agent': BROWSER, 'sec-gpc': '1' }, true)).toBe(false);
    expect(isCounted({ 'user-agent': BROWSER }, false)).toBe(false);
  });
});

describe('dayOf', () => {
  it('is the UTC day', () => {
    expect(dayOf(new Date('2026-11-28T23:30:00-08:00'))).toBe('2026-11-29');
  });
});

describe('reportedView', () => {
  it('reads the book and page, or says what is wrong', () => {
    expect(reportedView({ bookId: ' abc ', pageNumber: 12 })).toEqual({ bookId: 'abc', pageNumber: 12 });
    expect(reportedView({ bookId: 'abc', pageNumber: 1.5 })).toHaveProperty('error');
    expect(reportedView({ bookId: '', pageNumber: 1 })).toHaveProperty('error');
    expect(reportedView(null)).toHaveProperty('error');
  });
});
