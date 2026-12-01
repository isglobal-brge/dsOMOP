#!/usr/bin/env python3
"""Build reviewed reference ports and full source definitions, never patient SQL.

Usage: python3 tools/build-querylibrary-complete.py /path/to/QueryLibrary
Run build-querylibrary-audit.R first. The pinned corpus hash is checked before
writing. Reference ports have an explicit table allowlist, fixed SELECT-only
syntax, bound public inputs and audited corrections below. Patient SQL is not
included in the installed output. Requires only the Python standard library.
"""
import hashlib
import json
from pathlib import Path
import re
import sqlite3
import sys

ROOT = Path(__file__).resolve().parents[1]
AUDIT = json.loads((ROOT / 'inst/queries/upstream_querylibrary_audit.json').read_text())
SOURCE = Path(sys.argv[1]) / AUDIT['query_root']
TABLES = {'concept', 'concept_ancestor', 'concept_relationship', 'concept_synonym',
          'relationship', 'vocabulary'}
REFERENCE_IDS = {q['upstream_id'] for q in AUDIT['queries']
                 if q['triage_class'] == 'vocabulary_reference_metadata'} - {'CS01'}
assert len(REFERENCE_IDS) == 53
schema = sqlite3.connect(':memory:')
for table, columns in {
    'concept': 'concept_id INT, concept_name TEXT, domain_id TEXT, vocabulary_id TEXT, '
               'concept_class_id TEXT, standard_concept TEXT, concept_code TEXT, '
               'valid_start_date DATE, valid_end_date DATE, invalid_reason TEXT',
    'concept_ancestor': 'ancestor_concept_id INT, descendant_concept_id INT, '
                        'min_levels_of_separation INT, max_levels_of_separation INT',
    'concept_relationship': 'concept_id_1 INT, concept_id_2 INT, relationship_id TEXT, '
                            'valid_start_date DATE, valid_end_date DATE, invalid_reason TEXT',
    'concept_synonym': 'concept_id INT, concept_synonym_name TEXT, language_concept_id INT',
    'relationship': 'relationship_id TEXT, relationship_name TEXT',
    'vocabulary': 'vocabulary_id TEXT, vocabulary_name TEXT, vocabulary_version TEXT'
}.items():
    schema.execute(f'CREATE TABLE {table} ({columns})')

ports = []
definitions = []
for query in AUDIT['queries']:
    raw = (SOURCE / query['path']).read_bytes()
    assert hashlib.sha256(raw).hexdigest() == query['sha256'], query['upstream_id']
    text = raw.decode('utf-8-sig')
    description = re.search(r'^##[ \t]+Description[ \t]*\r?\n(.*?)(?=^##[ \t]|\Z)', text, re.S | re.M)
    definition = re.sub(r'\s+', ' ', description.group(1)).strip() if description else ''
    definition = definition or query['title']
    definitions.append(dict(upstream_id=query['upstream_id'], definition=definition))
    if query['upstream_id'] not in REFERENCE_IDS:
        continue
    qid = query['upstream_id']
    sql = re.search(r'```sql\s*\n(.*?)```', text, re.I | re.S).group(1).strip()
    sql = re.sub(r'--[^\n]*', '', sql)
    sql = re.sub(r'\s+', ' ', sql).strip().rstrip(';')
    assert not re.search(r'\b(INSERT|UPDATE|DELETE|DROP|ALTER|CREATE|EXEC|INTO)\b', sql, re.I), qid
    assert ';' not in sql, qid
    deps = set(re.findall(r'@(?:cdm|vocab)\.([A-Za-z_]+)', sql, re.I))
    assert deps and deps <= TABLES, (qid, deps)
    sql = re.sub(r'@cdm\.', '@vocab.', sql, flags=re.I)
    corrections = []
    if qid == 'D02':
        corrections.append('Vocabulary synonym table uses the vocabulary schema.')
    if qid == 'O01':
        sql = sql.replace('my_date', 'getdate()')
        corrections.append('Replace undefined my_date with the declared as-of date.')
    if qid == 'P02':
        sql = sql.replace('AND WHERE', 'AND')
        sql = sql.replace('AND LOWER(C.concept_name)', 'AND (LOWER(C.concept_name)')
        sql = sql.replace("LIKE LOWER('%Fixation of fracture%') AND getdate()", "LIKE LOWER('%Fixation of fracture%')) AND getdate()")
        corrections.append('Fix duplicated WHERE and group both keyword alternatives under domain/validity filters.')
    if qid == 'G16':
        sql = re.sub(r"CASE mapped\.standard_concept WHEN NULL THEN 'Not mapped' ELSE mapped\.standard_concept END",
                     "COALESCE(mapped.standard_concept, 'Not mapped')", sql)
        sql = sql.replace('*100/', '*100.0/')
        corrections.append('Use SQL NULL-aware label and non-integer percentage arithmetic.')
    if qid == 'G17':
        sql = sql.replace('mapped.mapped_concepts AS mapped_codes', 'mapped.mapped_concepts AS mapped_concepts')
        sql = sql.replace('*100/', '*100.0/')
        corrections.append('Correct duplicate mapped_codes alias and non-integer percentage arithmetic.')
    if qid == 'D22':
        old = "CHARINDEX(LOWER(REPLACE(REPLACE(F.concept_name, ' ', ''), '-', '')), LOWER(REPLACE(REPLACE('Nasal spray' , ' ', ''), '-', ''))) > 0"
        assert old in sql
        sql = sql.replace(old, "LOWER(REPLACE(REPLACE(F.concept_name, ' ', ''), '-', '')) = LOWER(REPLACE(REPLACE('Nasal spray', ' ', ''), '-', ''))")
        corrections.append('Dose form is a normalized exact name match; remove reversed substring comparison.')
    if qid == 'D26':
        sql = sql.replace("'branded name'", "'brand name'")
        corrections.append('Correct Brand Name concept class spelling.')
    if qid in {'D17', 'D18', 'D19'}:
        sql += " AND ingredient.concept_class_id = 'Ingredient'"
        corrections.append('Enforce the ingredient concept class promised by the query definition.')
    if qid == 'D11':
        sql = sql.replace("a.vocabulary_id = 'NDC'", "d.vocabulary_id = 'NDC'")
        corrections.append('Apply source-code vocabulary constraint to the descendant source code.')
    params = []
    # Replace numeric concept literals outside quoted strings. A query may have
    # a public fixed-size list; each member remains independently configurable.
    pieces = re.split(r"('(?:[^']|'')*')", sql)
    ids = list(dict.fromkeys(re.findall(r'(?<![A-Za-z0-9_])\d{5,}(?![A-Za-z0-9_])', ''.join(pieces[::2]))))
    for i, val in enumerate(ids):
        name = 'concept_id' if len(ids) == 1 else 'concept_id_' + str(i + 1)
        for j in range(0, len(pieces), 2):
            pieces[j] = re.sub(r'(?<![A-Za-z0-9_])' + val + r'(?![A-Za-z0-9_])', '@' + name, pieces[j])
        params.append(dict(name=name, type='concept_id', required=False, default=int(val), min=0))
    sql = ''.join(pieces)
    likes = list(dict.fromkeys(re.findall(r"\bLIKE\s+(?:LOWER\()?('(?:[^']|'')*')", sql, re.I)))
    for i, value in enumerate(likes):
        name = 'keyword' if len(likes) == 1 else 'keyword_' + str(i+1)
        sql = sql.replace(value, '@' + name)
        params.append(dict(name=name, type='reference_text', required=False, default=value[1:-1].replace("''", "'")))
    for name, value in ({'source_code': "'070.0'", 'vocabulary_id': "'ICD9CM'"} if qid in {'C05','G05'} else
                        {'source_code': "'410.0'", 'vocabulary_id': "'ICD9CM'"} if qid == 'G06' else
                        {'source_code': "'74474003'", 'vocabulary_id': "'SNOMED'"} if qid == 'G02' else
                        {'dose_form': "'Nasal spray'"} if qid == 'D22' else {}).items():
        assert value in sql, (qid,value)
        sql = sql.replace(value, '@' + name)
        params.append(dict(name=name,type='reference_text',required=False,default=value[1:-1]))
    if re.search(r'getdate\(\)', sql, re.I):
        sql = re.sub(r'getdate\(\)', '@as_of_date', sql, flags=re.I)
        params.append(dict(name='as_of_date',type='reference_text',format='date',required=False,default='2026-12-01'))
    probe = sql.replace('@vocab.', '')
    for param in sorted(params,key=lambda p:len(p['name']),reverse=True):
        value = str(param['default']) if param['type']=='concept_id' else "'"+param['default'].replace("'","''")+"'"
        probe = probe.replace('@'+param['name'],value)
    try:
        fields = [c[0].lower() for c in schema.execute(probe).description]
    except Exception as error:
        raise ValueError(f'{qid}: {error}\n{probe}') from error
    assert len(fields) == len(set(fields)), (qid,fields)
    ports.append(dict(upstream_id=qid, source_sha256=query['sha256'], sql=sql,
                      sql_sha256=hashlib.sha256(sql.encode()).hexdigest(),
                      tables=sorted(deps), output_fields=fields, params=params,
                      corrections=corrections))
for filename, payload in [('querylibrary_reference_ports.json', dict(schema_version=1,source_commit=AUDIT['commit'],ports=ports)),
                          ('querylibrary_definitions.json',dict(schema_version=1,source_commit=AUDIT['commit'],queries=definitions))]:
    (ROOT / 'inst/queries' / filename).write_text(json.dumps(payload,indent=2,ensure_ascii=False)+'\n')
print(f'Wrote {len(ports)} reviewed vocabulary ports and {len(definitions)} source definitions.')
