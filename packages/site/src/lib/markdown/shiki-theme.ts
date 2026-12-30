import { createCssVariablesTheme } from 'shiki';

/**
 * Manuscript Shiki theme using CSS custom properties so light/dark mode
 * switches instantaneously with zero client-side re-highlighting.
 * CSS variables are defined in `src/styles/code.css`.
 */
export const manuscriptShikiTheme = createCssVariablesTheme({
  name: 'manuscript',
  variablePrefix: '--shiki-',
  variableDefaults: {},
  fontStyle: true,
});

export const shikiLangAliases: Record<string, string> = {
  'c++': 'cpp',
  shell: 'bash',
  elisp: 'emacs-lisp',
  mathematica: 'wolfram',
  service: 'ini',
  Haskell: 'haskell',
  Java: 'java',
  Python: 'python',
  Scala: 'scala',
};
