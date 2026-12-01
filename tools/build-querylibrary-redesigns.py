#!/usr/bin/env python3
"""Extend the reviewed primitive registry; re-running is idempotent.

No patient/event rows or observed labels are released by these alternatives.
The original output remains explicitly different from its protected aggregate.
"""
import json
from pathlib import Path
root = Path(__file__).resolve().parents[1]
path = root/'inst/queries/dp_redesign_registry.json'
x=json.loads(path.read_text())
new=[
 dict(id='fixed_public_source_histogram',statistic='categorical_histogram',reducer='records',
      contribution_mode='at_most_k_ordered_records_per_person',record_cap_required=True,order_by_required=True,
      redesign_scope='public_domain_aggregate',upstream_ids=['CO20','DEX17','DEX38','PP02']),
 dict(id='coarse_public_geography_histogram',statistic='numeric_histogram',reducer='mean',
      contribution_mode='one_binned_reduced_value_per_person',redesign_scope='coarse_public_geography',upstream_ids=['PE08']),
 dict(id='private_rows_person_count',statistic='count',reducer='any',
      contribution_mode='one_boolean_per_person',redesign_scope='aggregate_of_private_rows',upstream_ids=['COC07','COC08']),
 dict(id='private_rows_numeric_histogram',statistic='numeric_histogram',reducer='mean',
      contribution_mode='one_binned_reduced_value_per_person',redesign_scope='aggregate_of_private_rows',
      upstream_ids=['CO16','DER14','DER16','DEX30','DEX32','DEX43','OP09'])]
added={g['id'] for g in new}
x['executable_catalog']['mapping_groups']=[g for g in x['executable_catalog']['mapping_groups'] if g['id'] not in added]+new
count=sum(len(g['upstream_ids']) for g in x['executable_catalog']['mapping_groups'])
x['scope']['typed_redesigns_enabled']=count
x['executable_catalog']['mapped_query_count']=count
ids={i for g in new for i in g['upstream_ids']}
for block in x['blocked']:
 block['upstream_ids']=[i for i in block['upstream_ids'] if i not in ids]
x['blocked']=[b for b in x['blocked'] if b['upstream_ids']]
x['executable_catalog']['protected_alternatives']={
 'public_domain_aggregate':'Labels are analyst-declared public values; the complete domain is always emitted. No observed source/free-text labels are returned. Records are deterministically capped per person.',
 'coarse_public_geography':'The prepared value is a numeric three-digit ZIP prefix. Fixed width-100 bins coarsen it to the leading ZIP digit; missing values use the primitive missing cell. Exact ZIP output remains unavailable.',
 'aggregate_of_private_rows':'The preparation retains person/event rows privately. Only a bounded count of matching persons or a public-bin histogram of the prepared per-person value is released; it is not the original row output.'}
path.write_text(json.dumps(x,indent=2)+'\n')
print('Enabled',count,'reviewed primitive alternatives; literal patient SQL remains disabled.')
