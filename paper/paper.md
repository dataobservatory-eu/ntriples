---
title: 'ntriples: Native RDF parsing and serialisation for statistical computing in R'
tags:
  - R
  - RDF
  - statistical computing
  - statistical metadata
  - semantic interoperability
  - linked data
  - research software
authors:
  - name: Daniel Antal
    orcid: 0000-0001-7513-6760
    affiliation: 1
affiliations:
  - name: Reprex, Netherlands
    index: 1
date: 31 December 2026
bibliography: paper.bib
---

# Summary

The Resource Description Framework (RDF) provides a standardised
abstract data model and a family of concrete syntaxes for exchanging
information across heterogeneous computational environments.
Although RDF has been adopted relatively early in statistical data
and metadata standards, its integration into statistical programming
environments remains uneven.

The `ntriples` package provides a native R implementation of RDF 1.1
N-Triples and N-Quads parsing and serialisation. It translates native
R values into RDF terms and parses RDF statements into tabular
representations that preserve resource identifiers, literal lexical
forms, datatypes, language tags and graph membership.

The package distinguishes the syntactic processing of RDF from
graph management, semantic interpretation and persistent storage.
It enables statistical and other research software to participate
in RDF-based information exchange without requiring an external
RDF processing engine or the adoption of a graph-oriented
computational architecture.

Originally developed as part of the `dataset` R package, `ntriples`
provides an independent, reusable interoperability component with
no external runtime package dependencies.


# Statement of need

## Tidy data and explicit statistical information

The R programming language [@ihaka_r_1996], developed from the
S language [@becker_new_s_1988], has become one of the principal
computational environments for statistical research, official
statistics and reproducible data analysis. Its data structures, type system and extensive package
ecosystem support statistical production from data collection
and processing to modelling, visualisation and dissemination.
The relational principles of tidy data have become particularly
influential in the development of its contemporary software
ecosystem [@wickham_tidy_2014].

In a tidy representation, variables form columns, observations
form rows, and different types of observational units form
different tables. This organisation supports a reusable algebra
of data transformation and statistical computation.

However, tidy representations also embody structural and
descriptive commitments that may remain implicit in column
names, identifiers, data types, documentation and shared
professional conventions. The interpretation of a value depends
on the observational unit, variable and representation through
which it is expressed.

Within a particular statistical production environment, these
commitments may be sufficiently well understood by the
participants and sufficiently well supported by established
computational conventions. Their explicit representation becomes
particularly important when statistical information is exchanged
between independently governed organisations or heterogeneous
computational environments, where the same conventions cannot
necessarily be assumed.

The Generic Statistical Information Model (GSIM) provides a
conceptual framework for distinguishing information objects
involved in statistical production, including concepts,
variables, representations, classifications and datasets.
The Generic Statistical Business Process Model (GSBPM)
complements this framework by distinguishing the productive
activities in which such information objects are used and
generated [@GSIM_v20_2014; @GSBPM_v51_2019].

Statistical Data and Metadata eXchange (SDMX) and the Data
Documentation Initiative (DDI) provide complementary standards
for making statistical information and methodological
commitments explicit and reusable
[@sdmx_information_model_v3; @ddi_lifecycle_2020;
@ddi_common_core_2025].

These standards address information that may be distributed
across several components of a statistical computing environment:
the data structures themselves, variable definitions,
classification systems, controlled vocabularies, methodological
documentation and descriptions of the activities through which
statistical information was produced.

The explicit representation of these commitments does not
require statistical software to abandon tidy data structures.
Rather, it requires mechanisms through which the information
embodied in such structures can be represented and exchanged
independently of its originating computational environment.
The computational advantages of tidy representations can
therefore be retained while their structural, descriptive and
methodological commitments are made available for interpretation
and reuse in other environments.

## Statistical computing and RDF

In parallel with the development of contemporary statistical
computing environments, the statistical community was among
the relatively early adopters of semantic web technologies. 
Early RDF representations of statistical information, including
the Statistical Core Vocabulary (SCOVO)
[@hausenblas_scovo_2009] and RDF representations of the
Statistical Data and Metadata eXchange (SDMX) information
model, contributed to the development of the RDF Data Cube
Vocabulary, published as a W3C Recommendation in 2014
[@cyganiak_rdf_2014].

Developments within the Data Documentation Initiative (DDI),
including RDF-based discovery vocabularies and the increasing
availability of ontological representations of statistical
information models, further demonstrate the relevance of RDF
to statistical production and research data management.

The DDI-RDF Discovery Vocabulary provides a complementary
precedent for representing selected information from statistical
documentation in RDF, supporting discovery across heterogeneous
information systems without requiring the reproduction of their
entire computational representations
[@bosch_disco_microdata_2015].

These developments establish a longstanding methodological
need for interoperability between statistical computing
environments and RDF-based information infrastructures.
They also reveal an asymmetry between the computational
environments in which statistical information is produced and
the technologies used for its description, discovery and
exchange.

Statistical applications increasingly encounter RDF-based
information through SPARQL endpoints, controlled vocabularies,
classification systems, persistent identifier services and
machine-readable metadata repositories. However, the principal
computational activities of these applications frequently remain
tabular, numerical, relational or otherwise independent of
graph processing.

A statistical application may retrieve observations or metadata
from a knowledge graph, perform its computations using native R
objects, and subsequently publish selected results and their
provenance as RDF. Similarly, it may retrieve classifications
and controlled vocabularies from external information systems,
incorporate them into its statistical production processes,
and subsequently exchange information that explicitly refers
to these resources.

The information exchanged as RDF need not comprise the entire
statistical dataset or reproduce the complete computational
environment in which it was produced. It may consist of selected
observations, variable descriptions, methodological information,
classification correspondences or provenance statements that
are relevant to another information system or productive
activity.

None of these activities necessarily requires the application
to maintain its own RDF graph processing environment.
Applications may retrieve statistical information from SPARQL
endpoints, transform it using native R operations, and
subsequently exchange observations, metadata and provenance
as RDF without requiring a local graph processing engine.

There is consequently a need for software that supports the
production and consumption of RDF representations within
statistical computing environments without requiring statistical
applications to adopt a graph-oriented computational or storage
architecture.

The `ntriples` package addresses this interoperability
requirement by providing native R functionality for RDF term
construction, parsing and serialisation.

## The language-dependent boundary of RDF interoperability

RDF provides an abstract data model independent of particular
programming languages and storage technologies
[@rdf_concepts_1_1]. Nevertheless, its computational
representation and translation into native programming
objects necessarily depend on the originating and receiving
environments.

R distinguishes character strings, integers, double-precision
numbers, logical values, dates and date-time objects. It also
provides representations of missing and non-finite values.
These distinctions do not correspond automatically to RDF
terms and XML Schema datatypes [@xsd_datatypes_2012].

Conversely, RDF distinguishes resource identifiers, blank nodes
and literals. Literals possess lexical forms and datatypes and
may carry language tags. These distinctions cannot be preserved
by indiscriminately converting RDF terms into native R values.

For example, the lexical forms `0042` and `42`, when associated
with the same integer datatype, denote the same integer value
while remaining distinct RDF literal terms. This follows from
the distinction between the lexical space and the value space
of XML Schema datatypes and the definition of RDF term equality
[@xsd_datatypes_2012; @rdf_concepts_1_1].
Converting both into R integers would eliminate this
distinction. Although this conversion may be entirely
appropriate for numerical computation, it would not preserve
the identity of the original RDF literal terms.

Similarly, a character string containing an internationalised
resource identifier (IRI) may be intended either as a reference
to a resource or as literal textual content. Its computational
representation alone does not establish its intended RDF term
type. The distinction between an identifier and a literal
containing the same sequence of characters is meaningful in
RDF but is not necessarily expressed by the native R character
type.

The representation of missing values provides another example
of the language-dependent boundary. R provides explicit
representations of missing values within several of its native
data types. RDF does not provide a directly corresponding
general-purpose missing-value term. The absence of an assertion,
the presence of an explicitly identified missing-value category,
and the presence of a literal describing an unknown value
represent different information commitments.

The conversion between these representations therefore requires
explicit decisions about computational typing, referential
identity and lexical preservation. Some of these decisions
can be supported by deterministic translation rules, whereas
others require information about the intended meaning and
role of the computational object.

Reliable interoperability requires explicit translation rules
between the computational representations of the source
environment and the abstract data model and concrete syntax
of RDF. It also requires mechanisms through which the
application can make explicit representational decisions
where native computational types alone do not provide
sufficient information.

The `ntriples` package addresses this boundary for R, providing
reusable functionality for both the production and consumption
of RDF statements. Its native RDF term constructors support
the translation of R objects into RDF terms, while its parsers
provide relational representations of RDF statements that
preserve distinctions between term types, lexical forms,
datatypes and language tags.

Support for N-Triples and N-Quads additionally allows statistical
applications to exchange RDF statements and datasets while
preserving named graph membership. This is particularly
relevant when observations, descriptive metadata, methodological
information and provenance are maintained in distinct named
graphs within an RDF dataset.

The package provides a reusable implementation of these
operations without requiring an external RDF processing
engine or imposing a particular statistical information model,
ontology or storage architecture. It addresses syntactic
interoperability while leaving the interpretation of RDF
statements, the selection of ontological commitments and the
evaluation of their suitability for particular statistical
or other knowledge-producing activities to the applications
that use them.



# State of the field

The R ecosystem already provides substantial RDF processing
capabilities through the `redland` and `rdflib` packages.

The `redland` package provides R bindings to the Redland RDF
library, supporting RDF parsing, graph storage, querying and
serialisation [@r_redland]. The `rdflib` package provides a
higher-level R interface to RDF processing, including graph
construction, SPARQL querying and conversion between several
RDF serialisation formats [@r_rdflib].

These packages provide important infrastructure for research
applications requiring an RDF processing environment. Their
use, however, introduces an architectural dependency on an
external RDF processing library.

The requirements of RDF exchange are not necessarily identical
to those of RDF graph processing. An application may need to
produce or consume RDF statements without constructing a
persistent RDF model, executing graph queries or adopting a
particular graph storage technology.

This distinction is analogous to the separation between
processing tabular exchange formats and operating a relational
database management system.

The `ntriples` package addresses this narrower requirement
through a native R implementation. RDF statements can be
constructed directly from R values or parsed into ordinary R
data frames, allowing subsequent processing with established
statistical and data manipulation tools.

The package complements rather than replaces general-purpose
RDF libraries. Its outputs can be consumed by RDF processing
engines, while RDF statements obtained from external systems
can be inspected and manipulated within R without introducing
such an engine as a runtime dependency.

# Software design

## Separation of syntax, semantics and storage

A central design principle of `ntriples` is the separation of
the abstract RDF data model, its concrete serialisation and its
computational representation.

N-Triples and N-Quads provide explicit, line-oriented RDF
syntaxes [@rdf_n-triples_1_1; @rdf_n-quads_1_1].
Their processing does not inherently require a graph database
or an in-memory graph processing engine.

Furthermore, syntactic correctness does not establish the
semantic validity or truth of an assertion. A syntactically
valid RDF statement may contain an incorrectly identified
resource, an inappropriate predicate or an unsupported
relationship.

The package therefore does not perform RDF entailment, enforce
domain-specific ontological commitments or establish the
evidentiary validity of assertions. These responsibilities
remain with higher-level applications.

## Native RDF term construction

The package provides constructors for IRIs, blank nodes and
literals, together with functions for assembling these terms
into RDF statements.

Native R scalar values can be serialised using corresponding
XML Schema datatypes. Explicit literal construction permits
users to override datatype inference, supply language tags
and preserve lexical forms independently of their potential
interpretation as native R values.

Automatic recognition of conventional resource identifiers
is supported through conservative structural and lexical
checks. Explicit constructors allow users to override this
recognition when identifier-like character strings are intended
as literal content.

Identifier prefix expansion is provided as a separate,
explicit operation for selected established identifier systems,
including Digital Object Identifiers (DOIs), Archival Resource
Keys (ARKs) and Wikidata identifiers.

Identifier recognition and expansion do not establish the
existence, identity or equivalence of the referenced resources.
The package does not perform identifier resolution or
reconciliation.

## Lexically preserving tabular parsing

The parser translates RDF 1.1 N-Triples and N-Quads statements
into a common tabular representation.

Each input statement occupies one row. The full representation
contains nine character columns recording the subject,
predicate, object, subject and object term types, literal
datatype, language tag, graph identifier and graph term type.

Input order and duplicate statements are retained. The parser
does not impose the set semantics of an abstract RDF graph
on the incoming sequence of serialised statements.

Literal lexical forms are preserved rather than automatically
converted into R numeric, logical or temporal values. This
deliberate asymmetry between parsing and serialisation avoids
unrequested and potentially irreversible type conversions.

The resulting data frame can be inspected, filtered, joined
or otherwise processed using native R operations. Decisions
about conversion to statistical data types remain with the
consuming application.

The parser preserves RDF term information rather than the
original textual presentation. Comments, whitespace and
alternative escape notations are not retained.

An additional representational limitation arises because
R character strings cannot contain embedded NUL characters.
Such characters are retained in escaped form with a warning.

## Graph membership and statement exchange

N-Quads support extends the statement representation with
explicit graph membership. Statements belonging to the default
graph and statements belonging to named graphs can be represented
within the same tabular structure.

Preserving graph membership is particularly relevant to
applications exchanging information from multiple sources,
maintaining provenance records or separating different
collections of assertions.

The package preserves graph identifiers without assigning
a particular semantic interpretation to graph membership.

Similarly, blank node identifiers are retained without
attempting graph canonicalisation or reconciliation of blank
nodes across independently parsed documents.

These design decisions allow the package to support higher-level
provenance and knowledge exchange applications without imposing
their architectural or semantic commitments.

## Standards-based testing

The implementation includes positive and negative syntax
fixtures from the W3C RDF 1.1 test suites
[@rdf11_test_cases_2014], supplemented by package-specific
regression tests. These fixtures provide an independent,
standards-based reference against which the syntactic
acceptance and rejection behaviour of the implementation
can be evaluated.

The N-Quads test suite includes 53 positive and 34 negative
syntax cases. Additional tests address RDF term construction,
identifier recognition, literal lexical preservation, graph
membership, character escaping and statement round trips.

These tests distinguish syntactic acceptance and rejection
from the preservation of information across computational
representations.

The implementation targets RDF 1.1. Turtle, TriG and RDF 1.2
triple terms are outside the current scope.

# Research impact statement

The package originated in the development of `dataset`, an
R package supporting interoperable statistical datasets and
their metadata.

Extracting RDF functionality into an independent software
component makes it available to research applications that
do not require the statistical data structures or dependencies
of the originating package.

The package is also being developed within a broader research
software ecosystem addressing digital provenance, referential
interoperability and semantic knowledge production.

These applications motivate the preservation of RDF term
identity, literal lexical forms and graph membership without
requiring their originating computational environments to
adopt graph-oriented storage or processing.

The package provides infrastructure for applications that
combine relational, tabular and graph-based representations
of information. In such applications, RDF may serve as an
exchange or preservation representation while the principal
computational activities remain within native statistical
software.

By making RDF parsing and serialisation independent of
external RDF processing engines, `ntriples` lowers the
architectural and dependency requirements for incorporating
semantic interoperability into R-based research software.

# Acknowledgements

<!-- Funding, institutional contributions and research projects
     to be confirmed before submission. -->

# References
