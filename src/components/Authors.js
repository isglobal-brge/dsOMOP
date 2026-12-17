import React from 'react';
import { FaGithub, FaBook, FaUsers, FaLinkedin, FaEnvelope, FaGlobe } from 'react-icons/fa';
import { SiOrcid } from 'react-icons/si';
import { BOOK, CLIENT_REPO, SERVER_REPO } from '../siteContent';
import davidPhoto from '../assets/images/david.jpeg';
import juanrPhoto from '../assets/images/juanr.jpg';
import xaviPhoto from '../assets/images/xavi.jpeg';

// The authors, as on the site before the 2.10.14 refresh (restored 17 Dec 2026).
const AUTHORS = [
  {
    name: 'David Sarrat González',
    photo: davidPhoto,
    links: {
      github: 'https://github.com/davidsarratgonzalez',
      linkedin: 'https://www.linkedin.com/in/davidsarratgonzalez/',
      orcid: 'https://orcid.org/0000-0002-9064-3303',
      website: 'https://davidsarratgonzalez.github.io/',
      email: 'david.sarrat@isglobal.org'
    }
  },
  {
    name: 'Xavier Escribà-Montagut',
    photo: xaviPhoto,
    links: {
      github: 'https://github.com/ESCRI11',
      linkedin: 'https://www.linkedin.com/in/xavier-escriba-montagut/',
      orcid: 'https://orcid.org/0000-0003-2888-8948',
      website: 'https://escri11.github.io/'
    }
  },
  {
    name: 'Juan R González',
    photo: juanrPhoto,
    links: {
      github: 'https://github.com/isglobal-brge',
      linkedin: 'https://www.linkedin.com/in/juan-r-gonzalez-50a808171/',
      orcid: 'https://orcid.org/0000-0003-3267-2146',
      email: 'juanr.gonzalez@isglobal.org'
    }
  }
];

// Keep the existing /authors route available for saved links.
function Authors() {
  return (
    <div className="authors">
      <h2>Authors</h2>
      <div className="authors-grid">
        {AUTHORS.map((author) => (
          <div key={author.name} className="author-card">
            <img src={author.photo} alt={author.name} className="author-photo" />
            <h3>{author.name}</h3>
            <div className="author-links">
              {author.links.github && <a href={author.links.github} target="_blank" rel="noopener noreferrer" aria-label="GitHub"><FaGithub /></a>}
              {author.links.linkedin && <a href={author.links.linkedin} target="_blank" rel="noopener noreferrer" aria-label="LinkedIn"><FaLinkedin /></a>}
              {author.links.orcid && <a href={author.links.orcid} target="_blank" rel="noopener noreferrer" aria-label="ORCID"><SiOrcid /></a>}
              {author.links.website && <a href={author.links.website} target="_blank" rel="noopener noreferrer" aria-label="Website"><FaGlobe /></a>}
              {author.links.email && <a href={`mailto:${author.links.email}`} aria-label="Email"><FaEnvelope /></a>}
            </div>
          </div>
        ))}
      </div>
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
