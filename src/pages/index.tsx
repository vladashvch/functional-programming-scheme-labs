import Link from '@docusaurus/Link';
import Heading from '@theme/Heading';
import Layout from '@theme/Layout';
import clsx from 'clsx';
import type { ReactNode } from 'react';

import styles from './index.module.css';

function HomepageHeader() {
  return (
    <header className={clsx('hero hero--primary', styles.heroBanner)}>
      <div className="container">
        <Heading as="h1" className="hero__title">
         Сховище звітів лабораторних робіт
        </Heading>
        <p className="hero__subtitle">З дисципліни "Функціональне програмування"</p>
      </div>
    </header>
  );
}

export default function Home(): ReactNode {
  return (
    <Layout
      title={`Головна сторінка`}>
      <HomepageHeader />
      <main>
         <Link
          className={styles.button}
          to="/docs/intro">
          Перейти до звітів
        </Link>
      </main>
    </Layout>
  );
}
