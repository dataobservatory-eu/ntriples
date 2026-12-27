01
Shared RDF lexical grammar

Introduce internal rdf_grammar() and reuse it across existing functions. Add regression tests.


02
Improve RDF term construction

Revise rdf_term() and introduce an explicit rdf_literal() constructor.


03
N-Quads serialization

Add n_quad(s, p, o, g = NULL) and n_quads(). A missing graph argument represents the default graph.


04
Shared parsing engine

Refactor parse_ntriples() internally and introduce parse_nquads(), adding g and g_type columns.


05
Round-trip interoperability

Add W3C N-Quads fixtures and test parsing, reconstruction and preservation of graph membership.
