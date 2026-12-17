# dsOMOP

`dsOMOP` is the server package for working with the
[OMOP Common Data Model](https://ohdsi.github.io/CommonDataModel/) through
[DataSHIELD](https://datashield.org/). It executes typed plans, recipes,
cohort operations and reviewed analyses beside the database, keeping individual
records on the server. Analysts use the companion
[dsOMOPClient](https://github.com/isglobal-brge/dsOMOPClient) to explore metadata,
prepare study tables and request protected summaries.

## Choose the right package

| Role | Install | Release pair |
| --- | --- | --- |
| Analyst | dsOMOPClient on your computer | dsOMOPClient **2.11.0** |
| DataSHIELD administrator | dsOMOP in the server's R environment | dsOMOP **2.11.0** |

Use matching client and server versions at every participating site. See
[NEWS](NEWS.md) and [GitHub releases](https://github.com/isglobal-brge/dsOMOP/releases)
for changes and migration instructions.

## Analysts

Use R 4.3 or later (the current DSI and DSOpal require it). Install the released client from its GitHub tag; DSOpal is
the DSI driver used by the Opal example below.

```r
install.packages(c("remotes", "DSOpal"))
remotes::install_github("isglobal-brge/dsOMOPClient", ref = "2.11.0")
```

## DataSHIELD administrators

Install dsOMOP in the R environment used by the selected DataSHIELD profile.
In **Opal → Administration → DataSHIELD → Packages → Add Package**, choose
GitHub, organization `isglobal-brge`, package `dsOMOP`, reference `2.11.0`.
If package management is disabled, enable **Allow R packages management** in
Opal's general configuration. Then **Publish** the package's methods and
options into the profile, including after an upgrade.

The equivalent administrator R commands are:

```r
install.packages("opalr")
# Set these environment variables locally to your Opal URL and admin token.
o <- opalr::opal.login(url = Sys.getenv("OPAL_URL"),
                       token = Sys.getenv("OPAL_ADMIN_TOKEN"))
profile <- "default"  # Replace with the profile used by your analysts.
opalr::dsadmin.install_github_package(
  o, pkg = "dsOMOP", username = "isglobal-brge", ref = "2.11.0",
  profile = profile
)
opalr::dsadmin.publish_package(o, pkg = "dsOMOP", profile = profile)
opalr::opal.logout(o)
```

See the [Opal administration guide](https://opaldoc.obiba.org/en/latest/web-user-guide/administration/datashield.html)
and [opalr installation reference](https://www.obiba.org/opalr/reference/dsadmin.install_github_package.html).
Declared R dependencies install automatically; install the database driver and
its system libraries for your backend separately. WHO growth z-scores additionally
need the optional packages `anthro` and `anthroplus` (>= 1.1.0) on the R servers. Create an OMOP resource and
grant analysts access as described in the [administration guide](inst/doc/administration.md).
Connector availability does not imply support for every plan on every DBMS.

With **Opal/Rock**, packages and drivers must be available on every R server in
the profile's cluster. Preserve the R service user's private dsOMOP state
across container replacement; see [persistent identity](inst/doc/administration.md#persistent-server-identity)
and the [Rock documentation](https://rockdoc.obiba.org/en/latest/).
With **Armadillo**, include the same tagged package and drivers in the R image
used by the selected [DataSHIELD profile](https://molgenis.github.io/molgenis-service-armadillo/pages/install_management/armadillo_management/#configure-datashield-profiles).
Apply its declared methods/options through that platform's configuration and
verify resource assignment and method discovery with your DSI driver.

## Analyst quick start

An administrator must first supply an Opal account and an accessible OMOP
resource. Set `OPAL_URL` and `OPAL_TOKEN` locally and replace `project.omop`
with that resource's project-qualified name.

```r
library(DSOpal)
library(dsOMOPClient)
conns <- ds.omop.login(
  url = Sys.getenv("OPAL_URL"), token = Sys.getenv("OPAL_TOKEN"),
  resource = "project.omop", server = "site1"
)$conns

ds.omop.server.version(datasources = conns)
ds.omop.tables(datasources = conns)
ds.omop.columns(table = "person", datasources = conns)

ds.omop.disconnect(datasources = conns)
DSI::datashield.logout(conns)
```

The version check distinguishes installed packages from published methods.
For an existing DSI session, use `ds.omop.connect(resource = "project.omop",
datasources = conns)`. Continue with the
[tutorial book](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.html)
and [client reference](https://isglobal-brge.github.io/dsOMOPClient/reference/index.html).

## Privacy and further reading

All OHDSI tools use the same nfilter controls as the core. See [OHDSI summaries](inst/doc/ohdsi-summaries.md).

- [Tutorials and package site](https://isglobal-brge.github.io/dsOMOPClient/)
- [Resource setup, database capabilities and staged outputs](inst/doc/administration.md)
- [Reference-data licences](inst/REFERENCE_DATA_LICENSES.md) and [file inventory](inst/REFERENCE_DATA_LICENSES.csv)
- [Release notes](NEWS.md) and [GitHub releases](https://github.com/isglobal-brge/dsOMOP/releases)

## Licence, citation and support

The package uses the [MIT licence](LICENSE); bundled reference assets have the
licences listed above. Generate the citation for your installed version with
`citation("dsOMOP")` and cite `dsOMOPClient` when using the client.
Report reproducible problems or feature requests in
[GitHub issues](https://github.com/isglobal-brge/dsOMOP/issues), including package
versions and a synthetic example without credentials or patient records.

## Authors

David Sarrat González, Xavier Escribà-Montagut and Juan R González (Bioinformatics Research Group in Epidemiology, ISGlobal).

## Acknowledgements

We acknowledge the support of the Wellcome Trust pilot and of the project “Piloting Federated Learning to Re-design Health Data Systems in Africa”.
