import re

def combined(source):
    def read_mapping(name):
        m = re.search(r"static rz_fun \*" + name + r"\(rz_fun \*fn\) \{(.*?)\n\}", source, re.S)
        if not m:
            return None, {}
        entries = re.findall(r"if \(fn == (\w+)\) return (\w+);", m[1])
        assert len(dict(entries)) == len(entries)
        assert m[1].strip() == "\n".join([f"if (fn == {fn}) return {to};" if i == 0 else f"    if (fn == {fn}) return {to};" for i,(fn,to) in enumerate(entries)] + ["    return NULL;"])
        return m, dict(entries)
    fusion, targets = read_mapping("rz_delay_fusion_target")
    retention, formulas = read_mapping("rz_tail_replacement_formula")
    if retention is None:
        return source, targets, formulas
    assert fusion and set(formulas) <= set(targets)
    lines = ["#if RZ_SHARED_ROOT_INSPECTION", "static rz_fun *rz_shared_root_target(rz_fun *fn, rz_fun **formula) {"]
    for fn, target in targets.items():
        if fn in formulas:
            lines += [f"    if (fn == {fn}) {{", f"        *formula = {formulas[fn]};", f"        return {target};", "    }"]
        else:
            lines.append(f"    if (fn == {fn}) return {target};")
    lines += ["    return NULL;", "}", "#endif"]
    return source[:fusion.end()] + source[fusion.end():].replace("\n#endif", "\n#endif\n" + "\n".join(lines), 1), targets, formulas

