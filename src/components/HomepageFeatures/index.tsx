import Link from '@docusaurus/Link';
import type { ReactNode } from 'react';
import styles from './styles.module.css';

export default function HomepageFeatures(): ReactNode {
  return (
    <section className={styles.features}>
      <div className="container">
        <div className="row">
          <Link
            className="button button--secondary button--lg"
            to="/docs/intro">
            До звітів 
          </Link>
        </div>
      </div>
    </section>
  );
}
