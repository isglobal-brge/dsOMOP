import React, { useState, useEffect, useRef } from 'react';
import CustomLink from './CustomLink';
import { FaHome, FaBox, FaUsers, FaFileAlt, FaHandsHelping, FaBars, FaBook } from 'react-icons/fa';
import { BOOK, PAPER } from '../siteContent';

function Navbar() {
  const [isOpen, setIsOpen] = useState(false);
  const menuRef = useRef(null);

  const toggleMenu = () => {
    setIsOpen(!isOpen);
  };

  useEffect(() => {
    const handleClickOutside = (event) => {
      if (menuRef.current && !menuRef.current.contains(event.target)) {
        setIsOpen(false);
      }
    };

    document.addEventListener('mousedown', handleClickOutside);
    const handleKeyDown = (event) => {
      if (event.key === 'Escape') {
        setIsOpen(false);
        menuRef.current?.querySelector('button').focus();
      }
    };
    document.addEventListener('keydown', handleKeyDown);
    return () => {
      document.removeEventListener('mousedown', handleClickOutside);
      document.removeEventListener('keydown', handleKeyDown);
    };
  }, []);

  return (
    <nav className="navbar" ref={menuRef} aria-label="Main navigation">
      <button type="button" className={`navbar-toggle ${isOpen ? 'open' : ''}`} onClick={toggleMenu}
        aria-label={isOpen ? 'Close navigation' : 'Open navigation'} aria-expanded={isOpen} aria-controls="main-menu">
        <FaBars style={{ color: isOpen ? 'orange' : 'white' }} />
      </button>
      <ul id="main-menu" className={`navbar-menu ${isOpen ? 'open' : ''}`}>
        <li><CustomLink to="/" setIsOpen={setIsOpen}><FaHome /> About</CustomLink></li>
        <li><CustomLink to="/packages" setIsOpen={setIsOpen}><FaBox /> Packages</CustomLink></li>
        <li><CustomLink to="/authors" setIsOpen={setIsOpen}><FaUsers /> Project</CustomLink></li>
        <li><a href={BOOK} onClick={() => setIsOpen(false)}><FaBook /> Tutorial book</a></li>
        <li>
          <a 
            href={PAPER}
            target="_blank" 
            rel="noopener noreferrer"
            onClick={() => setIsOpen(false)}
          >
            <FaBook /> Paper
          </a>
        </li>
        <li><CustomLink to="/license" setIsOpen={setIsOpen}><FaFileAlt /> License</CustomLink></li>
        <li><CustomLink to="/acknowledgements" setIsOpen={setIsOpen}><FaHandsHelping /> Acknowledgements</CustomLink></li>
      </ul>
    </nav>
  );
}

export default Navbar;
