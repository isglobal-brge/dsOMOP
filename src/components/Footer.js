import React from 'react';
import CustomLink from './CustomLink';
import { BOOK, CLIENT_REPO, SERVER_REPO } from '../siteContent';

function Footer() {
  return (
    <footer className="footer">
      <div className="footer-content">
        <div className="footer-section footer-resources">
          <a href={SERVER_REPO}>dsOMOP on GitHub</a>
          <a href={CLIENT_REPO}>dsOMOPClient on GitHub</a>
        </div>
        <div className="footer-section footer-resources">
          <a href={BOOK}>Tutorial book</a>
          <CustomLink to="/acknowledgements">Funding and acknowledgements</CustomLink>
        </div>
        <div className="footer-section">
          <div className="footer-copyright">
            © {new Date().getFullYear()} dsOMOP.<br />
            This project is licensed under the <CustomLink to="/license" className="license-link"><strong>MIT License</strong></CustomLink>.
          </div>
        </div>
      </div>
    </footer>
  );
}

export default Footer;
