import type * as Preset from '@docusaurus/preset-classic';
import type { Config } from '@docusaurus/types';
import { themes as prismThemes } from 'prism-react-renderer';


const config: Config = {
  title: 'Звіти',
  tagline: 'Звіти з лабораторних робіт з функціонального програмування',
  favicon: 'img/favicon.ico',

  future: {
    v4: true,
  },

  url: 'https://vladashvch.github.io',
  baseUrl: '/functional-programming-scheme-labs/',

  organizationName: 'vladashvch',
  projectName: 'functional-programming-scheme-labs',
  deploymentBranch: 'gh-pages',
  
  trailingSlash: false,
  onBrokenLinks: 'throw',
  onBrokenMarkdownLinks: 'warn',

  i18n: {
    defaultLocale: 'ua',
    locales: ['ua'],
  },

  presets: [
    [
      'classic',
      {
        docs: {
          sidebarPath: './sidebars.ts',
        },
        theme: {
          customCss: './src/css/custom.css',
        },
      } satisfies Preset.Options,
    ],
  ],

  themeConfig: {
    navbar: {
      title: 'Головна сторінка',
      logo: {
        alt: 'Logo',
        src: 'img/logo.svg',
      },
      items: [
        {
          type: 'docSidebar',
          sidebarId: 'tutorialSidebar',
          position: 'left',
          label: 'Звіти',
        },
        {
          href: 'https://github.com/vladashvch/functional-programming-scheme-labs',
          label: 'Vlada Shevchenko - GitHub',
          position: 'right',
        },
      ],
    },
    footer: {
      style: 'dark',
      copyright: `Copyright © ${new Date().getFullYear()} Vlada Shevchenko`,
    },
    prism: {
      theme: prismThemes.github,
      darkTheme: prismThemes.dracula,
    },
  } satisfies Preset.ThemeConfig,
};

export default config;
