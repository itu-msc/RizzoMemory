#!/usr/bin/env python3
"""Change only a scratch copy of cumulative B's heap.h."""
from pathlib import Path
import hashlib
import sys

p = Path(sys.argv[1]) / 'src/runtime/heap.h'
s = p.read_text()
assert hashlib.sha256(p.read_bytes()).hexdigest() == '88ccbd5e4e21d3e953c031d48508cd57f4a22ad2eeee087ca7fd31641f56b91c'

def replace(old, new):
    global s
    assert s.count(old) == 1, old
    s = s.replace(old, new, 1)

replace('    uint64_t destination_attempts, destination_hits;',
        '''    uint64_t destination_attempts, destination_hits;
    /* Internal counted-build diagnostics, not exported host ABI fields. */
    uint64_t retained_direct_publications, retained_refresh_skips, retained_survivor_skips;''')
replace('''                                        rz_box_t *result)
{
    if (!old_head_is_int''', '''                                        rz_box_t *result, bool *published)
{
    if (!old_head_is_int''')
replace('''    *result = rz_destination_signal(dest, head, sig->tail);
    return true;''', '''#if RZ_HEAP_SCHEDULER >= 3
    /* Descriptor equality follows from graph identity; validate the installed
       edge as well. An outstanding unindexed predecessor requires B's
       ordinary survivor attachment path. */
    const rz_heap_edge_t *edge = sig->subscriptions;
    if (sig->prev->queue_pos == RZ_HEAP_UNINDEXED ||
        (rz_heap_index_available &&
         (edge == NULL || edge->next_subscription != NULL ||
          edge->owner != sig || edge->trigger.mask != RZ_DEP_TAIL ||
          edge->trigger.key.source != source)))
    {
        *dest = (rz_destination_t){0};
        *result = rz_destination_signal(dest, head, sig->tail);
        return true;
    }
#endif
    /* The certificate returns an immediate head and does not mutate ownership.
       Keep the existing tail slot and its owned graph intact. */
    sig->head = head;
    sig->updated_epoch = rz_heap_epoch;
    *published = true;
    return true;''')
replace('''                                            rz_signal_t *sig, bool old_head_is_int,
#endif''', '''                                            rz_signal_t *sig, bool old_head_is_int,
                                            bool *published,
#endif''')
replace('''                                     thunk_obj, thunk, formula, dest, result))''',
        '''                                     thunk_obj, thunk, formula, dest, result, published))''')
replace('''    *result = rz_call_destination(target, 2, (rz_box_t[]){capture, arg}, dest);''',
        '''#if RZ_SHARED_ROOT_INSPECTION
    *dest = (rz_destination_t){0};
#endif
    *result = rz_call_destination(target, 2, (rz_box_t[]){capture, arg}, dest);''')
replace('''    rz_destination_t dest = {0};
    RZ_HEAP_STAT(destination_attempts, +=, 1);''',
        '''    rz_destination_t dest;
#if RZ_SHARED_ROOT_INSPECTION
    bool published = false;
#else
    dest = (rz_destination_t){0};
    RZ_HEAP_STAT(destination_attempts, +=, 1);
#endif''')
replace('''                                          sig, old_head_is_int,
#endif
                                          &result))
#endif
#if RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
        result = rz_advance_root_destination(tail, chan, v, &dest);
#else
        result = rz_advance_destination(tail, chan, v, &dest);
#endif''',
        '''                                          sig, old_head_is_int, &published,
#endif
                                          &result))
#endif
    {
#if RZ_SHARED_ROOT_INSPECTION
        dest = (rz_destination_t){0};
#endif
#if RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
        result = rz_advance_root_destination(tail, chan, v, &dest);
#else
        result = rz_advance_destination(tail, chan, v, &dest);
#endif
    }
#if RZ_SHARED_ROOT_INSPECTION
    if (published)
    {
#if defined(RZ_HEAP_STATS) || defined(__RZ_DEBUG_INFO)
        assert(rz_pending_destination == NULL && rz_pending_destination_fn == NULL);
#endif
        RZ_HEAP_STAT(retained_direct_publications, +=, 1);
#if RZ_HEAP_SCHEDULER >= 3
        rz_heap_transitioning = NULL;
        if (rz_heap_index_available)
            RZ_HEAP_STAT(retained_refresh_skips, +=, 1);
        else
            rz_heap_delta_update(sig, true); /* Existing unavailable-index no-op. */
        RZ_HEAP_STAT(retained_survivor_skips, +=, 1);
#elif RZ_HEAP_SCHEDULER != 0
        rz_heap_attach(sig);
#endif
#if RZ_HEAP_SCHEDULER != 0
        rz_heap_notify(sig);
#endif
        return;
    }
    RZ_HEAP_STAT(destination_attempts, +=, 1);
#endif''')
p.write_text(s)
