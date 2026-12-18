"""Generates the a/r/u yaml files of the comparison and relationship analyses,
which share most options and results. Run from the module root:
    python3 tools/gen_secim_yaml.py
"""

LANG = '''
    - name: lang
      title: Sonuç dili / Results language
      type: List
      options:
        - name: auto
          title: jamovi
        - name: tr
          title: Türkçe
        - name: en
          title: English
      default: auto
'''


def var(name, title, multi=False, perm=('numeric', 'factor'), sugg=('continuous', 'ordinal', 'nominal')):
    t = 'Variables' if multi else 'Variable'
    s = f"\n    - name: {name}\n      title: {title}\n      type: {t}\n      default: null\n      suggested:\n"
    s += ''.join(f"        - {x}\n" for x in sugg)
    s += "      permitted:\n" + ''.join(f"        - {x}\n" for x in perm)
    return s


def boolopt(name, title, default):
    return f"\n    - name: {name}\n      title: {title}\n      type: Bool\n      default: {'true' if default else 'false'}\n"


def listopt(name, title, opts, default):
    s = f"\n    - name: {name}\n      title: {title}\n      type: List\n      options:\n"
    for n, t in opts:
        s += f"        - name: {n}\n          title: {t}\n"
    return s + f"      default: {default}\n"


RULES = '''
    - name: largeN
      title: Large sample (n per group ≥)
      type: Integer
      default: 30
      min: 3

    - name: swAlpha
      title: Shapiro-Wilk α
      type: Number
      default: 0.05
      min: 0.001
      max: 0.5
''' + listopt('outlierMethod', 'Extreme values',
              [('iqr', 'Box plot 3×IQR (Tukey)'), ('none', 'Do not check'),
               # values of earlier versions stay valid so that saved analyses still open; they now mean Tukey
               ('both', 'Tukey 3×IQR (setting from an earlier version)'), ('mz', 'Tukey 3×IQR (setting from an earlier version)')], 'iqr')
PADJ = listopt('padjust', 'p-value correction', [('bonferroni', 'Bonferroni'), ('holm', 'Holm')], 'holm')
TWO = listopt('twoGroupTest', 'Two groups, parametric',
              [('welch', 'Welch t-test (recommended)'), ('levene', 'Student or Welch by Levene')], 'welch')
MULTI = listopt('multiNonpar', '3+ groups, non-parametric',
                [('kw', 'Kruskal-Wallis + Dunn'), ('robust', 'Robust ANOVA (trimmed means)')], 'kw')
FRIED = listopt('friedmanPost', 'Post-hoc after Friedman',
                [('dunn', 'Dunn (mean ranks)'), ('wilcoxon', 'Pairwise Wilcoxon')], 'dunn')
ORDTEST = listopt('ordinalTest', 'Ordinal outcome',
                  [('rank', 'Rank-based test (recommended)'), ('nominal', 'Treat as nominal (chi-square)')], 'rank')
PCT = listopt('pct', 'Percentages in the table',
              [('row', 'Row (within groups)'), ('col', 'Column'), ('total', 'Total')], 'row')
OUT_BASE = boolopt('runTest', 'Run the recommended test', True) + boolopt('showReport', 'Reporting suggestion', True) \
    + boolopt('showPlot', 'Plot suited to the decision', True)
NORM = boolopt('showNormality', 'Normality (tests, histogram, Q-Q)', False) \
    + boolopt('showExtremes', 'List outliers and extreme values', False)
PLOT_NUM = boolopt('plotPoints', 'Show all data points', True) + boolopt('plotZero', 'Axis starts at zero', False)
PLOT_COMMON = boolopt('plotStats', 'Show p value on the plot', True)
PLOT_DIFF = boolopt('plotDiff', 'Show the difference (95% CI)', False)
EXTRA = boolopt('showWelch', "Always show Welch's t-test / Welch's ANOVA", True) \
    + boolopt('showRobust', 'Always show the robust test (trimmed means)', True)
MEDDIFF = boolopt('showMedDiff', 'Median difference in addition to Hodges-Lehmann', False)
ORDER_CHOICES = [('data', 'As in the data'), ('reverse', 'Reversed'), ('freq', 'By frequency (largest first)')]
GORDER = listopt('groupOrder', 'Order of the groups', ORDER_CHOICES, 'data')
DORDER = listopt('depOrder', 'Order of the outcome categories', ORDER_CHOICES, 'data')
DLEVEL = '''
    - name: depLevel
      title: Category for the % differences
      type: String
      default: ''
'''
REV = boolopt('rev1', 'Reverse the categories (Variables)', False) \
    + boolopt('rev2', 'Reverse the categories (With)', False)
PLOT_REL = boolopt('plotRegLine', 'Regression line', True) \
    + boolopt('plotStats', 'Show the coefficient, 95% CI and p value', True)
PLOT_TITLES = '''
    - name: plotXTitle
      title: X axis title
      type: String
      default: ''

    - name: plotYTitle
      title: Y axis title
      type: String
      default: ''
''' + listopt('plotXAngle', 'X axis label angle', [('a0', "'0°'"), ('a45', "'45°'"), ('a90', "'90°'")], 'a0')

SPECS = {
    'sayisalbagimsiz': dict(
        menu='Independent Groups', group='Comparison of Numerical Outcome', title='Numeric Outcome: Independent Groups', sub='t-test, Mann-Whitney, ANOVA, Kruskal-Wallis',
        desc='Compares a numeric outcome between independent groups (different cases). Checks normality, sample size and extreme values, selects the test following the Akamedika decision rules, runs it with post-hoc comparisons, plots and reports it.',
        opts=var('deps', 'Outcome variables', multi=True, perm=('numeric',), sugg=('continuous',))
        + var('group', 'Grouping variable', perm=('factor',), sugg=('nominal', 'ordinal'))
        + OUT_BASE + EXTRA + MEDDIFF + NORM + RULES + TWO + MULTI + PADJ + GORDER + PLOT_NUM + PLOT_COMMON + PLOT_DIFF
        + PLOT_TITLES,
        numeric=True, targets=[('Outcome variables', 'deps', False), ('Grouping variable', 'group', True)],
        multi='deps', levels=[('groupOrder', 'ComboBox', None)],
        rules=['largeN', 'swAlpha', 'outlierMethod', 'twoGroupTest', 'multiNonpar', 'padjust']),
    'sayisalbagimli': dict(
        menu='Dependent Groups (repeated measures)', group='Comparison of Numerical Outcome', title='Numeric Outcome: Dependent Groups', sub='Paired t, Wilcoxon, repeated measures ANOVA, Friedman',
        desc='Compares two or more numeric measurements taken on the same cases (before-after, follow-up). Checks normality, sample size and extreme values, selects the test following the Akamedika decision rules, runs it with post-hoc comparisons, plots and reports it.',
        opts=var('measures', 'Repeated measurements', multi=True, perm=('numeric',), sugg=('continuous',))
        + OUT_BASE + MEDDIFF + NORM + RULES + FRIED + PADJ + PLOT_NUM + PLOT_COMMON + PLOT_DIFF + PLOT_TITLES,
        numeric=True, targets=[('Repeated measurements (one column per time point)', 'measures', False)],
        rules=['largeN', 'swAlpha', 'outlierMethod', 'friedmanPost', 'padjust']),
    'kategorikbagimsiz': dict(
        menu='Independent Groups', group='Comparison of Categorical Outcome', title='Categorical Outcome: Independent Groups', sub='Chi-square, Fisher, Mann-Whitney / Kruskal-Wallis for ordinal',
        desc='Compares a categorical (nominal or ordinal) outcome between independent groups. Builds the contingency table, checks expected counts, selects chi-square, Fisher or Fisher-Freeman-Halton (rank-based tests for ordinal outcomes), runs post-hoc comparisons, plots and reports it.',
        opts=var('deps', 'Outcome variables', multi=True, perm=('factor',), sugg=('nominal', 'ordinal'))
        + var('group', 'Grouping variable', perm=('factor',), sugg=('nominal', 'ordinal'))
        + OUT_BASE + ORDTEST + PCT + PADJ + DLEVEL + GORDER + DORDER + PLOT_COMMON + PLOT_DIFF + PLOT_TITLES,
        numeric=False, targets=[('Outcome variables', 'deps', False), ('Grouping variable', 'group', True)],
        multi='deps', levels=[('depLevel', 'TextBox', None), ('groupOrder', 'ComboBox', None), ('depOrder', 'ComboBox', None)],
        rules=['ordinalTest', 'pct', 'padjust']),
    'kategorikbagimli': dict(
        menu='Dependent Groups (repeated measures)', group='Comparison of Categorical Outcome', title='Categorical Outcome: Dependent Groups', sub='McNemar, Cochran Q, Wilcoxon / Friedman for ordinal',
        desc='Compares a categorical (nominal or ordinal) outcome measured two or more times on the same cases. Selects McNemar, McNemar-Bowker or Cochran Q (rank-based tests for ordinal outcomes), runs post-hoc comparisons, plots and reports it.',
        opts=var('measures', 'Repeated measurements', multi=True, perm=('factor',), sugg=('nominal', 'ordinal'))
        + OUT_BASE + ORDTEST + FRIED + PADJ + listopt('depOrder', 'Order of the categories', ORDER_CHOICES, 'data')
        + PLOT_COMMON + PLOT_TITLES,
        numeric=False, targets=[('Repeated measurements (one column per time point)', 'measures', False)],
        levels=[('depOrder', 'ComboBox', None)],
        rules=['ordinalTest', 'friedmanPost', 'padjust']),
    'iliski': dict(
        menu='Correlation', group='Relationship, Agreement and Risk', title='Relationship / Correlation', sub='Chooses the correlation coefficient',
        desc='Examines the relationship between two variables. Chooses Pearson, Spearman, Kendall tau-b, point-biserial, phi or Cramér V from the variable types, distribution and ties, runs it and suggests how to report it.',
        opts=var('var1', 'Variables', multi=True) + var('var2', 'With (optional)', multi=True) + '''
    - name: swAlpha
      title: Shapiro-Wilk α
      type: Number
      default: 0.05
      min: 0.001
      max: 0.5
''' + OUT_BASE + NORM + REV + PLOT_NUM + PLOT_REL + PLOT_TITLES,
        numeric=True, targets=[('Variables', 'var1', False), ('With (optional; empty = all pairs of Variables)', 'var2', False)],
        multi='pairs',
        levels=[('rev1', 'CheckBox', 'var1'), ('rev2', 'CheckBox', 'var2')],
        rules=['swAlpha']),
}

KIND = {'largeN': 'TextBox', 'swAlpha': 'TextBox'}


SUMMARY = '''
    - name: summary
      title: Summary
      type: Table
      rows: 0
      columns:
        - name: var
          title: ''
          type: text
        - name: n
          title: 'n'
          type: integer
        - name: test
          title: Test
          type: text
        - name: stat
          title: Statistic
          type: text
        - name: p
          title: p
          type: number
          format: zto,pvalue
        - name: q
          title: q
          type: number
          format: zto,pvalue
        - name: es
          title: Effect size
          type: text
'''


def results(name, title, numeric, multi=None):
    head = f'''---
name: {name}
title: "{title}"
jrs: '1.1'

items:
    - name: instructions
      title: How to use
      type: Html
      visible: true
'''
    s = '''
    - name: decision
      title: Decision path
      type: Html

    - name: checks
      title: Checks
      type: Table
      rows: 0
      columns:
        - name: step
          title: Question
          type: text
        - name: finding
          title: Finding
          type: text
        - name: result
          title: Decision
          type: text

    - name: groupChecks
      title: Descriptives, normality and extreme values
      type: Table
      rows: 0
      columns:
        - name: group
          title: ''
          type: text
        - name: n
          title: 'n'
          type: integer
        - name: mean
          title: Mean
          type: number
        - name: sd
          title: SD
          type: number
        - name: q1
          title: IQR 25p
          type: number
        - name: median
          title: Median 50p
          type: number
        - name: q3
          title: IQR 75p
          type: number
        - name: swp
          title: Shapiro-Wilk p
          type: number
          format: zto,pvalue
        - name: extremes
          title: Extreme values
          type: integer

    - name: crosstab
      title: Contingency table
      type: Table
      rows: 0
      visible: false
      columns:
        - name: row
          title: ''
          type: text

    - name: test
      title: Recommended test
      type: Table
      rows: 0
      columns:
        - name: test
          title: Test
          type: text
        - name: statName
          title: ''
          type: text
        - name: stat
          title: Statistic
          type: number
        - name: df
          title: df
          type: text
        - name: p
          title: p
          type: number
          format: zto,pvalue
        - name: esName
          title: Effect size
          type: text
        - name: es
          title: Value
          type: number

    - name: extra
      title: Additional tests
      type: Table
      rows: 0
      visible: false
      columns:
        - name: test
          title: Test
          type: text
        - name: statName
          title: ''
          type: text
        - name: stat
          title: Statistic
          type: number
        - name: df
          title: df
          type: text
        - name: p
          title: p
          type: number
          format: zto,pvalue

    - name: estimates
      title: Differences and 95% confidence intervals
      type: Table
      rows: 0
      visible: (runTest)
      columns:
        - name: g1
          title: ''
          type: text
        - name: vs
          title: ''
          type: text
        - name: g2
          title: ''
          type: text
        - name: measure
          title: Estimate
          type: text
        - name: v1
          title: Group 1
          type: number
        - name: v2
          title: Group 2
          type: number
        - name: est
          title: Difference
          type: number
        - name: lower
          title: Lower
          type: number
          superTitle: 95% CI
        - name: upper
          title: Upper
          type: number
          superTitle: 95% CI

    - name: posthoc
      title: Post-hoc comparisons
      type: Table
      rows: 0
      visible: false
      columns:
        - name: g1
          title: ''
          type: text
        - name: vs
          title: ''
          type: text
        - name: g2
          title: ''
          type: text
        - name: diff
          title: Difference
          type: number
        - name: stat
          title: Statistic
          type: number
        - name: p
          title: p
          type: number
          format: zto,pvalue
        - name: padj
          title: p (adjusted)
          type: number
          format: zto,pvalue

    - name: report
      title: Reporting suggestion
      type: Html
      visible: (showReport)

    - name: plot
      title: Plot
      type: Image
      width: 560
      height: 420
      renderFun: .plot
      visible: (showPlot)
'''
    if numeric:
        s += '''
    - name: normality
      title: Normality tests
      type: Table
      rows: 0
      visible: (showNormality)
      columns:
        - name: group
          title: ''
          type: text
          combineBelow: true
        - name: test
          title: Test
          type: text
        - name: stat
          title: Statistic
          type: number
        - name: p
          title: p
          type: number
          format: zto,pvalue

    - name: hist
      title: Histograms
      type: Image
      width: 560
      height: 320
      renderFun: .hist
      visible: (showNormality)

    - name: qq
      title: Q-Q plots
      type: Image
      width: 560
      height: 320
      renderFun: .qq
      visible: (showNormality)

    - name: outliers
      title: Outliers and extreme values
      type: Table
      rows: 0
      visible: (showExtremes)
      columns:
        - name: group
          title: ''
          type: text
          combineBelow: true
        - name: row
          title: Row
          type: integer
        - name: value
          title: Value
          type: number
        - name: side
          title: Direction
          type: text
        - name: tukey
          title: Box plot (Tukey)
          type: text
        - name: dist
          title: Distance (×IQR)
          type: number
'''
    if multi:
        arr = 'Results by outcome' if multi == 'deps' else 'Results by pair'
        items = '(deps)' if multi == 'deps' else '(var1)'
        body = ''.join(('        ' + ln if ln.strip() else ln) for ln in s.splitlines(True))
        s = SUMMARY + f'''
    - name: {multi}
      title: {arr}
      type: Array
      items: {items}
      template:
          title: $key
          type: Group
          items:
''' + body.lstrip('\n')
    return head + s + '''
    - name: akmStyle
      title: ''
      type: Html
...
'''


def ui(name, sp):
    s = f'''title: "{sp['title']}"
name: {name}
jus: '3.0'
stage: 0
compilerMode: tame
children:
  - type: VariableSupplier
    persistentItems: false
    stretchFactor: 1
    children:
'''
    for label, opt, single in sp['targets']:
        s += f'''      - type: TargetLayoutBox
        label: {label}
        children:
          - type: VariablesListBox
            name: {opt}
'''
        if single:
            s += '            maxItemCount: 1\n'
        s += '            isTarget: true\n'
    opts = sp['opts']
    out = ['runTest'] + [x for x in ['showWelch', 'showRobust', 'showMedDiff'] if f'name: {x}\n' in opts] \
        + ['showReport', 'showPlot'] + (['showNormality', 'showExtremes'] if 'showNormality' in opts else [])
    s += '''  - type: LayoutBox
    margin: large
    children:
      - type: Label
        label: Output
        children:
'''
    for o in out:
        s += f'          - type: CheckBox\n            name: {o}\n'
    if sp.get('levels'):
        s += '''  - type: CollapseBox
    label: Levels and order
    collapsed: true
    stretchFactor: 1
    children:
      - type: LayoutBox
        margin: large
        children:
'''
        for name, kind, en in sp['levels']:
            s += f'          - type: {kind}\n            name: {name}\n'
            if kind == 'TextBox':
                s += '            format: string\n'
            if en:
                s += f'            enable: ({en})\n'
    s += '''  - type: CollapseBox
    label: Plot
    collapsed: true
    stretchFactor: 1
    children:
      - type: LayoutBox
        margin: large
        children:
'''
    for o in ['plotPoints', 'plotZero', 'plotRegLine', 'plotStats', 'plotDiff']:
        if f'name: {o}\n' in opts:
            s += f'          - type: CheckBox\n            name: {o}\n            enable: (showPlot)\n'
    for o in ['plotXTitle', 'plotYTitle']:
        s += f'          - type: TextBox\n            name: {o}\n            format: string\n            enable: (showPlot)\n'
    s += '          - type: ComboBox\n            name: plotXAngle\n            enable: (showPlot)\n'
    s += '''  - type: CollapseBox
    label: Decision rules
    collapsed: true
    stretchFactor: 1
    children:
      - type: LayoutBox
        margin: large
        children:
'''
    for r in sp['rules']:
        k = KIND.get(r, 'ComboBox')
        s += f'          - type: {k}\n            name: {r}\n'
        if k == 'TextBox':
            s += '            format: number\n'
    s += '''  - type: LayoutBox
    margin: large
    children:
      - type: ComboBox
        name: lang
'''
    return s


if __name__ == '__main__':
    for name, sp in SPECS.items():
        a = f'''---
name: {name}
title: "{sp['title']}"
menuGroup: Akamedika
menuSubgroup: {sp['group']}
menuTitle: "{sp.get('menu', sp['title'])}"
version: '0.4.0'
jas: '1.2'

description:
    main: >-
        {sp['desc']}

options:
    - name: data
      type: Data
{sp['opts']}{LANG}...
'''
        open(f'jamovi/{name}.a.yaml', 'w', encoding='utf-8').write(a)
        open(f'jamovi/{name}.r.yaml', 'w', encoding='utf-8').write(results(name, sp['title'], sp['numeric'], sp.get('multi')))
        open(f'jamovi/{name}.u.yaml', 'w', encoding='utf-8').write(ui(name, sp))
        print('wrote', name)
