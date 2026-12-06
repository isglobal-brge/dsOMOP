import React from 'react';
import { FaDatabase, FaShieldAlt, FaPuzzlePiece, FaSearch, FaUser, FaServer, FaChartBar, FaArrowRight, FaCogs, FaBook } from 'react-icons/fa';
import { Link } from 'react-router-dom';
import { BOOK, RELEASE, SERVER_REPO, chapter } from '../siteContent';

const features = [
  {
    title: 'Recipes and reusable definitions', icon: FaPuzzlePiece,
    text: 'Define populations, index events, time windows and variables with omop_recipe(), then publish analysis tables on the servers with recipe_execute(). Start from editable recipe-library templates or build your own.',
    page: 'book-05-recipe', link: 'Build a first recipe',
  },
  {
    title: 'Catalogues and OHDSI tools', icon: FaSearch,
    text: 'Browse tables and concepts, discover registered analyses, and use supported QueryLibrary, Achilles and HADES result routes. Exchange supported ATLAS/Circe cohorts and concept sets. Each entry describes its availability and limits; catalogue coverage does not mean every upstream algorithm can run.',
    page: 'book-25-analyses', link: 'Explore the analysis catalogue',
  },
  {
    title: 'Derived variables', icon: FaCogs,
    text: 'Create categorical and numeric variables, clinical scores, growth measures and timed clinical features. Define units, missingness and event selection explicitly, with a codebook that records the meaning of each output.',
    page: 'book-27-clinical', link: 'Use scores and clinical formulas',
  },
  {
    title: 'Longitudinal and study tools', icon: FaChartBar,
    text: 'Prepare cohorts, matching, risk windows, survival inputs, repeated measures and person-period panels. Save study definitions, codebooks and provenance for reproducible work; use compatible DataSHIELD analysis packages on the server outputs.',
    page: 'book-30-study', link: 'Keep a complete study record',
  },
  {
    title: 'OMOP Studio', icon: FaUser,
    text: 'An optional Shiny interface to an existing DataSHIELD session. Explore metadata and protected summaries, build and execute recipes, and save generated R code. Studio uses the same public APIs and disclosure controls as the R client.',
    page: 'book-32-studio', link: 'Work in OMOP Studio',
  },
  {
    title: 'Federated analysis', icon: FaServer,
    text: 'Apply the same definitions across participating servers, check compatible schemas and categories, and inspect per-site and pooled results where supported. Patient-level tables remain on the servers; missing or suppressed answers are not zero.',
    page: 'book-23-case-table1', link: 'Describe a population across sites',
  },
];

function About() {
  return (
    <div className="about">
      <h2 className="section-title">About dsOMOP</h2>
      <div className="about-section">
        <h3>OMOP data, analysed through DataSHIELD</h3>
        <p>
          dsOMOP connects databases in the Observational Medical Outcomes Partnership Common Data Model (OMOP CDM)
          to DataSHIELD. Analysts use <strong>dsOMOPClient</strong> in R to explore metadata, define study populations
          and build analysis datasets. The companion <strong>dsOMOP</strong> package validates and executes those
          requests beside each database, keeping patient-level data on the servers.
        </p>
        <p>
          The current paired release is <strong>{RELEASE}</strong>. Use matching client and server versions and
          follow the <a href={BOOK}>tutorial book</a> for executed examples, from a first recipe to a complete study.
        </p>
      </div>

      <div className="about-section">
        <h3>What you can do today</h3>
        <div className="card-container">
          {features.map(({ title, icon: Icon, text, page, link }) => (
            <div className="card feature-card" key={title}>
              <Icon className="card-icon" aria-hidden="true" />
              <h4>{title}</h4>
              <p>{text}</p>
              <a href={chapter(page)}>{link}</a>
            </div>
          ))}
        </div>
      </div>

      <div className="about-section how-it-works-section">
        <h3>From a study question to an answer</h3>
        <div className="dsomop-workflow-cards">
          <div className="card process-card">
            <FaUser className="card-icon" aria-hidden="true" />
            <h4>1. Define and inspect</h4>
            <p>Connect to approved resources, discover their metadata, and describe populations, variables and outputs in a recipe.</p>
          </div>
          <div className="card process-card">
            <FaDatabase className="card-icon" aria-hidden="true" />
            <h4>2. Prepare on each server</h4>
            <p>Validate the definition and publish compatible server-side tables. Analyse them with reviewed DataSHIELD methods.</p>
          </div>
          <div className="card process-card">
            <FaShieldAlt className="card-icon" aria-hidden="true" />
            <h4>3. Inspect released results</h4>
            <p>Read the permitted summaries, protection metadata and any refusal or suppression reasons before combining or interpreting results.</p>
          </div>
        </div>
      </div>

      <div className="about-section">
        <h3>How privacy is handled</h3>
        <p>
          Every result follows DataSHIELD&apos;s standard disclosure controls, the risk level dsBase accepts: exact
          counts under the small-cell rule (a table with any small nonzero cell is withheld whole), distinct-person
          support for record counts, dsBase&apos;s own quantiles, histograms and anonymised ranges, and
          the <code>nfilter.glm</code> rule for fitted models. Patient-level data stay on each server.
        </p>
        <p>
          The integrated OHDSI tools (Achilles, the Data Quality Dashboard, the Query Library and the OHDSI
          analyses) release only what dsBase would release in the same form. Outputs that cannot be made safe, such
          as person-level listings, exact dates or rare-cell lists, are closed in the server code, and no setting
          reopens them. Combined results across centres are computed by the client from what each centre released.
        </p>
        <p>
          Protection also depends on the server method allowlist, disclosure settings, database permissions and
          downstream analysis methods. dsOMOP accepts reviewed, typed operations; it does not expose arbitrary SQL
          or arbitrary joins. See <a href={chapter('book-12-privacy')}>what stays private</a> and
          the <a href={`${SERVER_REPO}/blob/main/DISCLOSURE_CONTROL.md`}>disclosure guarantees and limits</a>.
        </p>
      </div>

      <div className="about-section">
        <h3>The standards behind the workflow</h3>
        <div className="card-container">
          <div className="card">
            <FaDatabase className="card-icon" aria-hidden="true" />
            <h4>OMOP CDM</h4>
            <p>A common structure and vocabulary for observational health data, maintained by the OHDSI community.</p>
            <a href="https://www.ohdsi.org/data-standardization/">About OMOP CDM</a>
          </div>
          <div className="card">
            <FaShieldAlt className="card-icon" aria-hidden="true" />
            <h4>DataSHIELD</h4>
            <p>A framework for analysing distributed sensitive data through server-side computation and controlled aggregate outputs.</p>
            <a href="https://www.datashield.org/">About DataSHIELD</a>
          </div>
        </div>
      </div>

      <div className="about-section">
        <h3>Get started</h3>
        <div className="package-links">
          <Link to="/packages" className="btn-large">Install by role <FaArrowRight className="btn-icon" aria-hidden="true" /></Link>
          <a href={BOOK} className="btn-large">Read the tutorial book <FaBook className="btn-icon" aria-hidden="true" /></a>
        </div>
      </div>
    </div>
  );
}

export default About;
