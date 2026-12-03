import React from 'react';
import logo from '../assets/images/logo.png';
import ParticlesBackground from './ParticlesBackground';
import { RELEASE } from '../siteContent';

function Header() {
  return (
    <header className="App-header">
      <ParticlesBackground />
      <div className="header-content">
        <img src={logo} alt="dsOMOP Logo" className="logo" />
        <div className="title-container">
          <h1>dsOMOP</h1>
          <p className="subtitle">Recipes, study tools and federated analysis for OMOP CDM through DataSHIELD</p>
          <p className="release-label">dsOMOP + dsOMOPClient {RELEASE}</p>
        </div>
      </div>
    </header>
  );
}

export default Header;
