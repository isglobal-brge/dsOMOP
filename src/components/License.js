import React from 'react';
import { CLIENT_REPO, SERVER_REPO } from '../siteContent';

function License() {
  return (
    <section className="license">
      <h2>MIT License</h2>
      <p>dsOMOP and dsOMOPClient are open-source software distributed under the MIT license.
        The license permits use, modification and redistribution with the required copyright and permission notices,
        and provides the software without warranty.</p>
      <p>Read the full license and copyright notices in the <a href={`${SERVER_REPO}/blob/main/LICENSE`}>dsOMOP
        repository</a> and the <a href={`${CLIENT_REPO}/blob/main/LICENSE`}>dsOMOPClient repository</a>.</p>
      <p>Bundled reference data retain their own licenses and provenance. See the <a href={`${SERVER_REPO}/blob/main/inst/REFERENCE_DATA_LICENSES.md`}>server
        reference-data licenses</a> and <a href={`${CLIENT_REPO}/blob/main/inst/REFERENCE_DATA_LICENSES.md`}>client reference-data licenses</a>.</p>
    </section>
  );
}

export default License;
