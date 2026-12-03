import React from 'react';
import { FaGithub, FaBook } from 'react-icons/fa';
import { BOOK, RELEASE, CLIENT_REPO, SERVER_REPO, chapter } from '../siteContent';

function PackageInfo() {
  return (
    <div className="package-info">
      <h2>Packages and installation</h2>
      <p>Current paired release: <strong>{RELEASE}</strong>. Install matching dsOMOP and dsOMOPClient versions.
        Coordinate upgrades with the DataSHIELD administrator before starting an analysis.</p>
      <div className="package-grid">
        <section className="package-item">
          <h3>Analysts: dsOMOPClient</h3>
          <p className="package-description">Install on your own workstation with R 4.1 or later</p>
          <p className="package-long-description">Build recipes, explore catalogues and coordinate analyses on approved
            DataSHIELD resources. You need access to an existing server running the matching dsOMOP release.</p>
          <pre className="install-code" tabIndex="0" aria-label="R commands to install dsOMOPClient"><code>{`install.packages(c("remotes", "DSOpal"))
remotes::install_github(
  "isglobal-brge/dsOMOPClient",
  ref = "${RELEASE}"
)
library(dsOMOPClient)`}</code></pre>
          <p>Use a release tag for a reproducible installation. DSOpal supplies the Opal connection driver.
            The tutorial book covers login, attaching an OMOP
            resource and creating your first recipe.</p>
          <div className="package-links">
            <a href={`${CLIENT_REPO}/releases/tag/${RELEASE}`} className="btn github-btn"><FaGithub aria-hidden="true" /> Client release {RELEASE}</a>
            <a href={chapter('book-00-start')} className="btn pkgdown-btn"><FaBook aria-hidden="true" /> Getting started</a>
          </div>
        </section>
        <section className="package-item">
          <h3>Administrators: dsOMOP</h3>
          <p className="package-description">Install in the DataSHIELD R service through Opal</p>
          <p className="package-long-description">dsOMOP owns database access, private table preparation and disclosure
            gates. In Opal, install the GitHub package <code>isglobal-brge/dsOMOP</code> with ref <code>{RELEASE}</code>.
            On Opal 6, enable “Allow R packages management” in Administration → General Settings → Configuration first.</p>
          <p>Alternatively, use <code>opalr</code> from an administrator R session. Set your deployment URL and admin token
            locally, and select the profile used by your analysts:</p>
          <pre className="install-code" tabIndex="0" aria-label="R commands to install and publish dsOMOP through Opal"><code>{`install.packages("opalr")
library(opalr)
o <- opal.login(
  token = Sys.getenv("OPAL_ADMIN_TOKEN"),
  url = Sys.getenv("OPAL_URL")
)
profile <- "default"
dsadmin.install_github_package(
  o, "dsOMOP",
  username = "isglobal-brge",
  ref = "${RELEASE}", profile = profile
)
dsadmin.publish_package(o, "dsOMOP", profile = profile)
opal.logout(o)`}</code></pre>
          <p>Publish the package’s methods and options after installation or upgrade (Administration → DataSHIELD →
            Packages → dsOMOP → Publish). Install the appropriate database driver and configure an OMOP resource
            with the required database permissions. For Opal/Rock clusters, install the package and driver on every
            R server used by that profile.</p>
          <div className="package-links">
            <a href={`${SERVER_REPO}/releases/tag/${RELEASE}`} className="btn github-btn"><FaGithub aria-hidden="true" /> Server release {RELEASE}</a>
            <a href={SERVER_REPO} className="btn pkgdown-btn"><FaBook aria-hidden="true" /> Administrator guide</a>
          </div>
        </section>
      </div>

      <section className="about-section installation-notes">
        <h3>Check the installed and published versions</h3>
        <p>After login, use your named list of DataSHIELD connections to check the server packages and published
          profiles. Publishing is required even when the installed package version is already correct.</p>
        <pre className="install-code" tabIndex="0" aria-label="R commands to check client and server versions"><code>{`packageVersion("dsOMOPClient")
# conns is your existing list of DataSHIELD connections.
ds.omop.server.version(datasources = conns)`}</code></pre>
        <p>Read the <a href={`${SERVER_REPO}/releases`}>server releases</a> and <a href={`${CLIENT_REPO}/releases`}>client
          releases</a> for changes and upgrade notes. Keep existing private server state across upgrades.</p>
      </section>

      <section className="about-section installation-notes">
        <h3>Optional: OMOP Studio</h3>
        <p>Studio adds a visual interface to an existing OMOP session. Install shiny ≥ 1.8.0, bslib ≥ 0.7.0 and
          dsBaseClient ≥ 6.3.0. Published factor tables also need dsBase methods on the selected servers.</p>
        <pre className="install-code" tabIndex="0" aria-label="R commands to launch OMOP Studio"><code>{`install.packages(c("shiny", "bslib", "dsBaseClient"))
# After login, use your resource name and connections.
ds.omop.connect(resource = "project.omop", datasources = conns)
ds.omop.studio(conns)`}</code></pre>
        <p>See <a href={chapter('book-32-studio')}>the Studio chapter</a> for exploration, recipe building and generated R code.</p>
      </section>

      <section className="about-section installation-notes">
        <h3>Moving from dsOMOPHelper</h3>
        <p>dsOMOPHelper is deprecated and was written for dsOMOPClient 1.x. Its workflows are part of dsOMOPClient
          2.10 and later: <code>omop_recipe()</code>, <code>recipe_execute()</code>, <code>ds.omop.tables()</code> and
          the analysis catalogue. Start with the <a href={BOOK}>current tutorial book</a>.</p>
      </section>
    </div>
  );
}

export default PackageInfo;
