import en from '../i18n/en.json';
import ja from '../i18n/ja.json';
import zhCn from '../i18n/zh-cn.json';

export const LOCALES = ['zh-cn', 'en', 'ja'] as const;
export type Locale = (typeof LOCALES)[number];

export const DEFAULT_LOCALE: Locale = 'zh-cn';

const MESSAGES: Record<Locale, typeof zhCn> = {
  'zh-cn': zhCn,
  en,
  ja,
};

export function isLocale(value: string): value is Locale {
  return (LOCALES as readonly string[]).includes(value);
}

export function getMessages(locale: Locale) {
  return MESSAGES[locale] ?? MESSAGES[DEFAULT_LOCALE];
}

export const LANG_OPTIONS = [
  { value: 'en' as const, name: 'English', icon: '🇬🇧' },
  { value: 'zh-cn' as const, name: '简体中文', icon: '🇨🇳' },
  { value: 'ja' as const, name: '日本語', icon: '🇯🇵' },
];

/** Strip static `.html` suffix and trailing slashes for clean canonical paths. */
export function normalizeRoutePath(pathname: string): string {
  return pathname.replace(/\/index\.html$/, '').replace(/\.html$/, '').replace(/\/+$/, '') || '/';
}

/** Replace leading locale segment in a pathname with `targetLocale`. */
export function switchLocalePath(pathname: string, targetLocale: Locale): string {
  const clean = normalizeRoutePath(pathname);
  const parts = clean.split('/').filter(Boolean);
  if (parts.length > 0 && isLocale(parts[0])) {
    parts[0] = targetLocale;
    return `/${parts.join('/')}`;
  }
  return `/${targetLocale}${clean === '/' ? '' : clean}`;
}
