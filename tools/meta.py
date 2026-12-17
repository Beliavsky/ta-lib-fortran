"""The interface of each TA-Lib function: its inputs, optional parameters (with the
defaults and ranges of ta_func_api.xml) and outputs, from the C signature."""
import json
import os
import re
import sys
import xml.etree.ElementTree as ET

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from extract import TALIB, all_names, functions  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))


def signature(name):
    text = open(os.path.join(TALIB, 'src', 'ta_func', f'ta_{name}.c'), encoding='utf-8',
                errors='replace').read()
    for fname, body in functions(text):
        if fname == f'TA_{name}':
            head = body[:body.index('{')]
            args = head[head.index('(') + 1:head.rindex(')')]
            params = []
            for a in args.split(','):
                a = a.strip()
                m = re.match(r'(const\s+)?(\w+)\s*(\*?)\s*(\w+)\s*(\[\])?$', a)
                params.append((m.group(4), m.group(2), bool(m.group(3) or m.group(5))))
            return params
    raise KeyError(name)


def xml_info():
    root = ET.parse(os.path.join(TALIB, 'ta_func_api.xml')).getroot()
    info = {}
    for f in root.iter('FinancialFunction'):
        abbr = f.find('Abbreviation').text
        opts = []
        for o in f.iter('OptionalInputArgument'):
            d = {'name': o.find('Name').text, 'type': o.find('Type').text,
                 'default': o.find('DefaultValue').text}
            r = o.find('Range')
            if r is not None:
                d['min'] = r.find('Minimum').text
                d['max'] = r.find('Maximum').text
            opts.append(d)
        info[abbr] = {'opts': opts, 'group': f.find('GroupId').text,
                      'desc': f.find('ShortDescription').text}
    return info


def meta(name, xml):
    params = signature(name)
    inputs, opts, outputs = [], [], []
    for pname, ctype, arr in params:
        if pname in ('startIdx', 'endIdx', 'outBegIdx', 'outNBElement'):
            continue
        kind = 'dbl' if ctype in ('double', 'float') else 'int'
        if pname.startswith('in'):
            inputs.append((pname, kind))
        elif pname.startswith('optIn'):
            opts.append((pname, kind))
        elif pname.startswith('out'):
            outputs.append((pname, kind))
        else:
            raise ValueError(f'{name}: parameter {pname}')
    x = xml.get(name, {'opts': [], 'group': '', 'desc': ''})
    if len(x['opts']) != len(opts):
        raise ValueError(f'{name}: {len(opts)} optional inputs, xml {len(x["opts"])}')
    o = []
    for (pname, kind), d in zip(opts, x['opts']):
        e = dict(d)
        e['cname'] = pname
        e['kind'] = kind
        o.append(e)
    return {'name': name, 'inputs': inputs, 'opts': o, 'outputs': outputs, 'group': x['group'],
            'desc': x['desc']}


def all_meta():
    xml = xml_info()
    return [meta(n, xml) for n in all_names()]


if __name__ == '__main__':
    m = all_meta()
    json.dump(m, open(os.path.join(HERE, 'meta.json'), 'w'), indent=1)
    import collections
    print(collections.Counter(i for f in m for i, _ in f['inputs']))
    print(collections.Counter(o['type'] for f in m for o in f['opts']))
    print(collections.Counter(k for f in m for _, k in f['outputs']))
    print([f['name'] for f in m if not f['group']])
