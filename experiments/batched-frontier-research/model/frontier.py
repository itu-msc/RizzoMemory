"""Operation-count model of mode-4 heap blocks. No wall-clock measurements."""
from collections import Counter
from dataclasses import dataclass, field

TAIL, WATCH = 1, 2
CAP, MIN, MERGE = 32, 8, 24


@dataclass(eq=False)
class Block:
    ident: int
    slots: list = field(default_factory=list)
    ready: int = 0
    pending: int = 0
    prev: object = None
    next: object = None
    parent: object = None
    left: object = None
    right: object = None
    first: object = None
    height: int = 1
    size: int = 1


def height(b):
    return b.height if b else 0


def size(b):
    return b.size if b else 0


def first(b):
    return b.first if b else None


def earliest(b):
    return first(b.left) or (b if b.ready else first(b.right))


class Frontier:
    MODES = ("eager", "shortcut", "batch", "drain", "activation", "interval", "interval_drain")

    def __init__(self, mode, cap=CAP):
        assert mode in self.MODES and cap % 4 == 0
        self.mode, self.cap = mode, cap
        self.root = self.head = None
        self.blocks = {}
        self.loc = {}
        self.seq = 0
        self.c = Counter()
        self.dirty_start = self.dirty_end = self.drain_next = None
        self.dirty_count = 0
        self.drain_on = False
        self.in_notify = False
        self.activation_batch = False
        self.activation_prior = 0
        self.activation_dirty = set()
        self.activation_start = self.activation_end = None
        self.activation_count = 0

    @property
    def drains(self):
        return self.mode in ("drain", "interval_drain")

    def begin_activation(self):
        assert not self.activation_batch
        self.activation_batch = self.mode in ("activation", "interval", "interval_drain")
        self.activation_prior = self.c["activations"]

    def end_activation(self):
        if self.activation_batch:
            self.flush_activation()
        self.activation_batch = False

    def flush_activation(self):
        if self.activation_dirty:
            self.c["activation_dirty_flushes"] += 1
            def repair(b):
                if not b:
                    return
                self.c["activation_dirty_checks"] += 1
                if b not in self.activation_dirty:
                    return
                repair(b.left)
                repair(b.right)
                self.c["activation_dirty_repairs"] += 1
                b.first = earliest(b)
                self.activation_dirty.remove(b)
            repair(self.root)
            assert not self.activation_dirty
        if self.activation_count:
            self.c["activation_interval_flushes"] += 1
            self.interval_repair(self.activation_start, self.activation_end,
                                 self.activation_count, "activation_interval")
            self.activation_start = self.activation_end = None
            self.activation_count = 0

    def maybe_defer_activation(self, b):
        if not self.activation_batch:
            return False
        self.c["activation_gate_tests"] += 1
        if self.c["activations"] - self.activation_prior <= max(4, height(self.root)):
            return False
        if self.mode == "activation":
            p = b
            while p:
                self.c["activation_dirty_mark_tests"] += 1
                if p in self.activation_dirty:
                    break
                self.activation_dirty.add(p)
                self.c["activation_dirty_marks"] += 1
                p = p.parent
        else:
            if self.activation_count:
                self.c["activation_neighbor_tests"] += 1
                if b.next is self.activation_start:
                    self.activation_start = b
                elif b.prev is self.activation_end:
                    self.activation_end = b
                else:
                    self.flush_activation()
            if not self.activation_count:
                self.activation_start = self.activation_end = b
            self.activation_count += 1
        self.c["activation_deferred_blocks"] += 1
        return True

    def reset_counts(self):
        self.c.clear()
        self.c["peak_blocks"] = len(self.blocks)

    def refresh_ready(self, b, kind):
        while b:
            self.c[kind + "_steps"] += 1
            new = earliest(b)
            if b.first is new:
                break
            b.first = new
            self.c[kind + "_changes"] += 1
            b = b.parent

    def refresh(self, b):
        self.c["structural_steps"] += 1
        b.height = 1 + max(height(b.left), height(b.right))
        b.size = 1 + size(b.left) + size(b.right)
        b.first = earliest(b)

    def replace(self, b, other):
        p = b.parent
        if p is None:
            self.root = other
        elif p.left is b:
            p.left = other
        else:
            assert p.right is b
            p.right = other
        if other:
            other.parent = p

    def rotate(self, b, left):
        r = b.right if left else b.left
        self.replace(b, r)
        if left:
            b.right = r.left
            if b.right:
                b.right.parent = b
            r.left = b
        else:
            b.left = r.right
            if b.left:
                b.left.parent = b
            r.right = b
        b.parent = r
        self.refresh(b)
        self.refresh(r)
        self.c["rotations"] += 1
        return r

    def rebalance(self, b):
        while b:
            self.refresh(b)
            if height(b.left) > height(b.right) + 1:
                if height(b.left.right) > height(b.left.left):
                    self.rotate(b.left, True)
                b = self.rotate(b, False)
            elif height(b.right) > height(b.left) + 1:
                if height(b.right.left) > height(b.right.right):
                    self.rotate(b.right, False)
                b = self.rotate(b, True)
            b = b.parent

    def allocate(self):
        self.seq += 1
        b = self.blocks[self.seq] = Block(self.seq)
        self.c["allocations"] += 1
        self.c["peak_blocks"] = max(self.c["peak_blocks"], len(self.blocks))
        return b

    def link(self, b, prev):
        self.refresh(b)
        if prev is None:
            assert self.root is None
            self.root = self.head = b
            return
        nxt = prev.next
        b.prev, b.next, prev.next = prev, nxt, b
        if nxt:
            nxt.prev = b
        if prev.right is None:
            prev.right, b.parent = b, prev
        else:
            assert nxt.left is None
            nxt.left, b.parent = b, nxt
        self.rebalance(b.parent)

    def unlink(self, b):
        nxt = b.next
        if b.prev:
            b.prev.next = nxt
        else:
            self.head = nxt
        if nxt:
            nxt.prev = b.prev
        repair = b.parent
        if not b.left or not b.right:
            self.replace(b, b.left or b.right)
        else:
            repair = nxt
            if nxt.parent is not b:
                repair = nxt.parent
                self.replace(nxt, nxt.right)
                nxt.right = b.right
                nxt.right.parent = nxt
            self.replace(b, nxt)
            nxt.left = b.left
            nxt.left.parent = nxt
        self.rebalance(repair)
        del self.blocks[b.ident]
        self.c["frees"] += 1

    def reindex(self, b):
        for i, sig in enumerate(b.slots):
            self.loc[sig] = b, i

    def place(self, b, i, sig):
        low = (1 << i) - 1
        b.ready = (b.ready & low) | ((b.ready & ~low) << 1)
        self.c["block_moves"] += len(b.slots) - i
        b.slots.insert(i, sig)
        self.reindex(b)

    def boundary(self, left, right, count):
        old = len(left.slots)
        bits = left.ready | (right.ready << old)
        signals = left.slots + right.slots
        self.c["block_moves"] += len(signals) - count if count < old else len(right.slots)
        left.slots, right.slots = signals[:count], signals[count:]
        left.ready, right.ready = bits & ((1 << count) - 1), bits >> count
        self.reindex(left)
        self.reindex(right)

    def insert(self, sig, prev, nxt):
        self.barrier()
        assert sig not in self.loc
        b, i = self.loc.get(prev, (None, -1))
        i += 1
        nb, ni = self.loc.get(nxt, (None, 0))
        if b is None or (len(b.slots) == self.cap and nb and len(nb.slots) < self.cap):
            b, i = nb, ni
        if b is None:
            assert not self.root
            b = self.allocate()
            self.place(b, 0, sig)
            self.link(b, None)
        elif len(b.slots) < self.cap:
            self.place(b, i, sig)
        else:
            right = self.allocate()
            split = self.cap // 4 if i == 0 else 3 * self.cap // 4 if i == self.cap else self.cap // 2
            self.boundary(b, right, split)
            if i < split:
                self.place(b, i, sig)
            else:
                self.place(right, i - split, sig)
            self.link(right, b)
            self.c["splits"] += 1

    def remove(self, sig):
        self.barrier()
        b, i = self.loc.pop(sig)
        was = bool(b.ready)
        low = (1 << i) - 1
        b.ready = (b.ready & low) | ((b.ready >> 1) & ~low)
        b.slots.pop(i)
        self.c["block_moves"] += len(b.slots) - i
        self.reindex(b)
        if not b.slots:
            self.unlink(b)
        elif len(b.slots) >= self.cap // 4 or not (b.prev or b.next):
            if was and not b.ready:
                self.refresh_ready(b, "structural_ready")
        else:
            left, right = b, b.next
            if right is None or (b.prev and len(b.prev.slots) < len(right.slots)):
                left, right = b.prev, b
            total = len(left.slots) + len(right.slots)
            if total <= 3 * self.cap // 4:
                self.boundary(left, right, total)
                self.refresh_ready(left, "structural_ready")
                self.unlink(right)
                self.c["merges"] += 1
            else:
                self.boundary(left, right, total // 2)
                self.refresh_ready(left, "structural_ready")
                self.refresh_ready(right, "structural_ready")
                self.c["redistributions"] += 1

    def rank(self, b, counter="rank_steps"):
        rank = size(b.left)
        while b.parent:
            self.c[counter] += 1
            p = b.parent
            if p.right is b:
                rank += 1 + size(p.left)
            b = p
        return rank

    def before(self, a, b):
        self.c["order_tests"] += 1
        ab, ai = self.loc[a]
        bb, bi = self.loc[b]
        if ab is bb:
            return ai < bi
        if ab.next is bb:
            return True
        if bb.next is ab:
            return False
        return self.rank(ab) < self.rank(bb)

    def enqueue_raw(self, sig):
        self.c["enqueue_attempts"] += 1
        if sig not in self.loc:
            return
        b, i = self.loc[sig]
        bit = 1 << i
        if b.ready & bit:
            return
        old = b.ready
        defer = False
        if not old:
            self.c["activations"] += 1
            # Flush an old nonadjacent activation interval before the new
            # ready bit is published. All summaries outside the old interval
            # are exact at its repair boundary.
            defer = self.maybe_defer_activation(b)
        b.ready |= bit
        self.c["enqueues"] += 1
        if not old and not defer:
            self.refresh_ready(b, "activation")

    def enqueue(self, sig):
        self.barrier()
        self.enqueue_raw(sig)

    def arm(self, prior):
        if self.drains:
            self.c["drain_arm_tests"] += 1
            if self.c["activations"] - prior >= max(4, height(self.root)):
                self.drain_on = True
                self.c["drain_arms"] += 1

    def seed(self, owners):
        self.barrier()
        prior = self.c["activations"]
        self.begin_activation()
        for sig in owners:
            self.enqueue_raw(sig)
        self.end_activation()
        self.arm(prior)

    def notify(self, source, edges, some, first_live):
        assert not self.in_notify
        if not edges:
            return
        self.barrier()
        self.in_notify = True
        self.begin_activation()
        prior_activation = self.c["activations"]
        prior_rank = self.c["rank_steps"]
        shortcut = self.mode != "eager" and first_live
        batched = marked = False
        checked_watch = watch_some = False
        budget = 2 * size(self.root)
        if self.mode == "batch":
            self.c["batch_notifications"] += 1
        for owner, mask in edges:
            self.c["edges"] += 1
            if self.mode == "batch" and not shortcut and not batched:
                self.c["batch_guard_tests"] += 1
                if self.c["rank_steps"] - prior_rank >= budget:
                    batched = True
                    self.c["batch_switches"] += 1
            if batched:
                # C reads the source head lazily only after a WATCH-only
                # owner passes order. Until that first read, use eager order
                # for such edges; an earlier-only WATCH can have an unrelated
                # head representation. Combined TAIL/WATCH needs no read.
                if mask == WATCH and not checked_watch:
                    self.c["batch_watch_order_tests"] += 1
                    if not self.before(source, owner):
                        continue
                    assert some is not None, "read of non-option source head"
                    self.c["watch_tag_reads"] += 1
                    checked_watch, watch_some = True, some
                if not (mask & TAIL or watch_some and mask & WATCH):
                    continue
                b, i = self.loc[owner]
                bit = 1 << i
                self.c["pending_attempts"] += 1
                if not ((b.pending | b.ready) & bit):
                    b.pending |= bit
                    self.c["pending_writes"] += 1
                    marked = True
                continue
            if shortcut:
                self.c["shortcut_tests"] += 1
                later = source != owner
            else:
                later = self.before(source, owner)
            if later:
                if mask == WATCH and not checked_watch:
                    assert some is not None, "read of non-option source head"
                    self.c["watch_tag_reads"] += 1
                    checked_watch, watch_some = True, some
                if mask & TAIL or watch_some and mask & WATCH:
                    self.enqueue_raw(owner)
        if marked:
            self.commit(source)
        self.end_activation()
        self.in_notify = False
        self.arm(prior_activation)

    def commit(self, source):
        self.c["batch_commits"] += 1
        sb, si = self.loc[source]
        later = False
        b = self.head
        while b:
            self.c["batch_list_visits"] += 1
            bits = b.pending
            if b is sb:
                bits &= ~((1 << (si + 1)) - 1)
                later = True
            elif not later:
                bits = 0
            if bits:
                assert not (b.ready & bits)
                self.c["enqueues"] += bits.bit_count()
                if not b.ready:
                    self.c["activations"] += 1
                b.ready |= bits
            if b.pending:
                self.c["pending_clears"] += 1
                b.pending = 0
            b = b.next
        assert later

        def rebuild(b):
            if not b:
                return
            rebuild(b.left)
            rebuild(b.right)
            self.c["batch_rebuild_steps"] += 1
            b.first = earliest(b)

        rebuild(self.root)

    def interval_repair(self, start, end, count, prefix):
        if count <= 2:
            b = start
            for _ in range(count):
                self.c[prefix + "_list_visits"] += 1
                self.refresh_ready(b, prefix + "_repair")
                b = b.next
        else:
            self.c[prefix + "_range_repairs"] += 1
            lo = self.rank(start, prefix + "_rank_steps")
            hi = self.rank(end, prefix + "_rank_steps")
            assert hi - lo + 1 == count

            def repair(b, start_rank):
                if not b:
                    return
                self.c[prefix + "_interval_checks"] += 1
                if start_rank > hi or start_rank + b.size <= lo:
                    return
                self.c[prefix + "_interval_visits"] += 1
                pos = start_rank + size(b.left)
                repair(b.left, start_rank)
                repair(b.right, pos + 1)
                b.first = earliest(b)

            repair(self.root, 0)

    def flush(self):
        if not self.dirty_count:
            return
        self.c["drain_flushes"] += 1
        self.c["drain_flushed_blocks"] += self.dirty_count
        self.interval_repair(self.dirty_start, self.dirty_end, self.dirty_count, "drain")
        self.dirty_count = 0
        self.dirty_start = self.dirty_end = self.drain_next = None

    def barrier(self):
        assert not self.in_notify
        if self.drains:
            self.c["drain_barrier_tests"] += 1
            self.flush()
            self.drain_on = False

    def pop(self):
        if self.drains:
            self.c["drain_select_tests"] += 1
        b = self.drain_next if self.dirty_count else first(self.root)
        if not b:
            assert not self.dirty_count
            return None
        self.c["pops"] += 1
        if self.drains:
            self.c["drain_pop_tests"] += 1
        assert b.ready
        bit = b.ready & -b.ready
        i = bit.bit_length() - 1
        sig = b.slots[i]
        b.ready ^= bit
        if not b.ready:
            self.c["deactivations"] += 1
            if self.drains:
                self.c["drain_gate_tests"] += 1
            if self.drains and self.drain_on:
                self.c["drain_neighbor_tests"] += 1
                if self.dirty_count:
                    assert self.dirty_end.next is b
                if b.next and b.next.ready or self.dirty_count:
                    if not self.dirty_count:
                        self.dirty_start = b
                    self.dirty_end = b
                    self.dirty_count += 1
                    self.c["drain_deferred_blocks"] += 1
                    self.drain_next = b.next
                    if not (b.next and b.next.ready):
                        self.flush()
                        self.drain_on = False
                    return sig
            self.refresh_ready(b, "deactivation")
        return sig

    def clear(self):
        self.barrier()
        while first(self.root):
            b = first(self.root)
            b.ready = 0
            self.c["clear_visits"] += 1
            self.refresh_ready(b, "clear")

    def release(self):
        # Index disable / shutdown must flush before releasing the nodes.
        self.barrier()
        self.c["release_visits"] += len(self.blocks)
        self.c["frees"] += len(self.blocks)
        self.blocks.clear()
        self.loc.clear()
        self.root = self.head = None

    def live_blocks(self):
        b = self.head
        while b:
            yield b
            b = b.next

    def ready_signals(self):
        return {s for b in self.live_blocks() for i, s in enumerate(b.slots) if b.ready >> i & 1}

    def validate(self):
        seen = []

        def walk(b, parent):
            if not b:
                return 0, 0, None
            assert b.parent is parent
            lh, ls, lf = walk(b.left, b)
            seen.append(b)
            rh, rs, rf = walk(b.right, b)
            expected = lf or (b if b.ready else rf)
            assert abs(lh - rh) <= 1 and b.height == 1 + max(lh, rh)
            assert b.size == 1 + ls + rs
            if not self.dirty_count or not self.intersects_dirty(b):
                assert b.first is expected
            assert not b.pending and b.ready >> len(b.slots) == 0
            assert 0 < len(b.slots) <= self.cap
            assert all(self.loc[s] == (b, i) for i, s in enumerate(b.slots))
            return b.height, b.size, expected

        _, _, expected = walk(self.root, None)
        linked = list(self.live_blocks())
        assert seen == linked and len(seen) == len(self.blocks)
        assert len(self.loc) == sum(len(b.slots) for b in seen)
        for i, b in enumerate(seen):
            assert b.prev is (seen[i - 1] if i else None)
        if self.dirty_count:
            assert self.drain_next is expected and expected.ready
            start, end = seen.index(self.dirty_start), seen.index(self.dirty_end)
            assert end - start + 1 == self.dirty_count and seen[end + 1] is expected
            assert all(not b.ready for b in seen[start:end + 1])

    def intersects_dirty(self, b):
        node = self.dirty_start
        for _ in range(self.dirty_count):
            p = node
            while p:
                if p is b:
                    return True
                p = p.parent
            node = node.next
        return False
