import React from 'react';
import { FaGithub, FaBook, FaUsers } from 'react-icons/fa';
import { BOOK, CLIENT_REPO, SERVER_REPO } from '../siteContent';

// Keep the existing /authors route available for saved links.
function Authors() {
  return (
    <div className="authors">
      <h2>Project and contributors</h2>
      <p>dsOMOP and dsOMOPClient are open-source packages developed for the DataSHIELD and OMOP communities.</p>
      <div className="card-container">
        <div className="card">
          <FaGithub className="card-icon" aria-hidden="true" />
          <h3>Source and support</h3>
          <p>Read the current package documentation, report reproducible issues and follow development on GitHub.</p>
          <div className="package-links">
            <a href={SERVER_REPO}>dsOMOP repository</a>
            <a href={CLIENT_REPO}>dsOMOPClient repository</a>
          </div>
        </div>
        <div className="card">
          <FaUsers className="card-icon" aria-hidden="true" />
          <h3>Contributions and citation</h3>
          <p>Contributor records and package citations are maintained with the source and tutorial book.</p>
          <div className="package-links">
            <a href={`${SERVER_REPO}/graphs/contributors`}>Server contributors</a>
            <a href={`${CLIENT_REPO}/graphs/contributors`}>Client contributors</a>
            <a href={`${BOOK}authors.html#citation`}><FaBook aria-hidden="true" /> Package citation</a>
          </div>
        </div>
      </div>
    </div>
  );
}

export default Authors;
