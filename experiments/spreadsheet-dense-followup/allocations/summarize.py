#!/usr/bin/env python3
"""Report allocator families by actual source site (constructor tags overlap)."""
from pathlib import Path
import json
import re

d = json.loads(Path(__file__).with_name("results.json").read_text())
for mode, scenarios in d['variants'].items():
    for scenario, v in scenarios.items():
        print(mode, scenario, 'effective', v['effective'], 'formula', v['statsDelta']['derivedComputations'])
        if mode == 'js':
            continue
        m=v['metrics']
        print('  requests, bytes, PAPs, PAP bytes, RC mutations:',
              *(m[k] for k in ('malloc_calls','malloc_requested_bytes','pap_alloc','pap_bytes','rc_mutations')))
        print('  destination',v['destination'],'index',v['indexDelta'])
        families={}
        for i,c in v['sites'].items():
            if not c['mallocs']:
                continue
            site=d['metadata']['locations'][i]
            if 'rz_lift_c_fun(' in site or ('runtime:core.h:412:' in site):
                family='PAP'
            elif 'rz_signal' in site or 'rz_destination_signal' in site:
                family='signal'
            elif 'rz_ctor_var(' in site:
                tag=int(re.search(r'rz_ctor_var\((\d+),',site)[1])
                # These tags are interpreted at the generated site, not by
                # assuming tag 0 always means Delay for arbitrary constructors.
                if ':rizz_mk_sig:' in site or ':rizz_map:' in site or ':rizz_map2:' in site or ':rizz_sheet_selected:' in site or ':rizz_mk_sig_of_channel:' in site:
                    family={0:'Delay',1:'Later Wait',2:'Later Tail',4:'Later Sync',6:'Later App'}[tag]
                else:
                    family='other ctor: '+site
            else:
                family='other allocation: '+site
            pair=families.setdefault(family,[0,0])
            pair[0]+=c['mallocs'];pair[1]+=c['bytes']
        print('  allocation families (requests, bytes):',families)
        print('  extra:',v['extra'])
        print('  retirement:',v['disposed'])
