# EduIRT 분석 정의(yaml) 생성기 — irtint(인터랙티브)·irtsyn(syntax)·irtmg(다집단·DIF)
# 같은 옵션·결과를 세 분석이 나눠 쓰므로 여기서 한 번에 만든다.  실행: python tools/make_yaml.py
import os, yaml

HERE = os.path.dirname(os.path.abspath(__file__))
JDIR = os.path.join(HERE, '..', 'jamovi')
VERSION = '1.0.0'


# 결과창 참고문헌: {분석: {결과 항목: [참고문헌 키]}} — 키의 서지 정보는 jamovi/00refs.yaml
REFS = {
    'irtint': {'info': ['mirt', 'ggplot2'], 'm2tab': ['maydeu']},
    'irtsyn': {'info': ['mirt', 'ggplot2'], 'm2tab': ['maydeu']},
    'irtmg': {'info': ['mirt', 'ggplot2'], 'sib': ['sibtest']},
    'irtexpl': {'info': ['mirt', 'ggplot2']},
    'irtmix': {'info': ['mirt', 'ggplot2']},
    'irtlink': {'info': ['mirt', 'ggplot2'], 'eqtab': ['kolenBrennan']},
    'irtcat': {'bank': ['mirt', 'ggplot2']},
    'irtmst': {'bank': ['mirt', 'ggplot2'], 'modules': ['yanMst']},
    'irtrasch': {'info': ['eRm', 'TAM', 'psychotools', 'ggplot2'], 'sep': ['wrightMasters'], 'lr': ['andersen']},
    'irtmfrm': {'info': ['TAM', 'linacre', 'ggplot2']},
    'cdm': {'info': ['GDINA', 'gdina', 'seqgdina', 'ggplot2'], 'abs': ['maydeu'], 'qv': ['pvaf'], 'difTab': ['CDM']},
    'npcd': {'info': ['npc', 'gnpc', 'ggplot2']},
}


def add_refs(obj):
    m = REFS.get(obj.get('name'), {})
    for it in obj.get('items', []):
        if it.get('name') in m:
            it['refs'] = m[it['name']]
    return obj


# ---------------------------------------------------------------- 논문용 결과 (APA, 1.5.0) — 모든 분석 끝에 자동으로 붙임
APA_OPTS = [
    {'name': 'apaOut', 'title': '논문용 결과 (APA 표·그림·결과 기술)', 'type': 'Bool', 'default': False},
    {'name': 'apaNum', 'title': '표·그림 시작 번호', 'type': 'Integer', 'min': 1, 'max': 99, 'default': 1},
]


def apa_group(w=560, h=420):
    return {'name': 'apa', 'title': '논문용 결과 (APA 양식)', 'type': 'Group', 'visible': '(apaOut)', 'items': [
        {'name': 'tabs', 'title': '', 'type': 'Html'},
        {'name': 'cap1', 'title': '', 'type': 'Html'},
        {'name': 'fig1', 'title': '', 'type': 'Image', 'width': w, 'height': h, 'renderFun': '.plotApa'},
        {'name': 'note1', 'title': '', 'type': 'Html'},
        {'name': 'cap2', 'title': '', 'type': 'Html'},
        {'name': 'fig2', 'title': '', 'type': 'Image', 'width': w, 'height': h, 'renderFun': '.plotApa'},
        {'name': 'note2', 'title': '', 'type': 'Html'},
        {'name': 'text', 'title': '', 'type': 'Html'},
    ]}


def ui_apa():
    return {'type': 'CollapseBox', 'label': '논문용 결과 (APA)', 'collapsed': True, 'stretchFactor': 1, 'children': [
        {'type': 'LayoutBox', 'margin': 'large', 'children': [
            {'type': 'CheckBox', 'name': 'apaOut', 'children': [
                {'type': 'TextBox', 'name': 'apaNum', 'format': 'number', 'enable': '(apaOut)'}]}]}]}


def add_apa(obj):
    if 'menuGroup' in obj and 'options' in obj:
        if not any(o.get('name') == 'apaOut' for o in obj['options']):
            obj['options'] = obj['options'] + APA_OPTS
    elif 'jrs' in obj:
        items = obj['items']
        k = next((i for i, it in enumerate(items) if it.get('type') == 'Output'), len(items))
        obj['items'] = items[:k] + [apa_group()] + items[k:]
    elif 'jus' in obj:
        obj['children'] = obj['children'] + [ui_apa()]
    return obj


def dump(path, obj):
    obj = add_apa(obj)
    if 'jrs' in obj:
        obj = add_refs(obj)
    txt = yaml.safe_dump(obj, allow_unicode=True, sort_keys=False, width=110)
    with open(path, 'w', encoding='utf-8', newline='\n') as f:
        f.write('---\n' + txt + '...\n')


def opt(name, type_, title=None, **kw):
    d = {'name': name}
    if title is not None:
        d['title'] = title
    d['type'] = type_
    d.update(kw)
    return d


def lst(name, title, options, default):
    return opt(name, 'List', title, options=[{'name': n, 'title': t} for n, t in options], default=default)


ITEMTYPES = [
    ('auto', '자동 (2PL·GRM)'),
    ('Rasch', 'Rasch (1PL·PCM)'),
    ('2PL', '2PL'), ('3PL', '3PL'), ('3PLu', '3PLu (상한)'), ('4PL', '4PL'),
    ('graded', 'GRM (등급반응)'), ('grsm', 'GRSM'),
    ('gpcm', 'GPCM (일반화)'), ('gpcmIRT', 'GPCM (IRT 모수화)'),
    ('rsm', 'RSM (평정척도)'), ('nominal', '명목반응'),
    ('sequential', '순차반응'), ('Tutz', 'Tutz 순차'),
    ('ggum', 'GGUM (일반화 전개)'), ('ideal', '이상점'),
    ('monopoly', '단조 다항'),
]

# ---------------------------------------------------------------- 공통 옵션
def common_model_opts():
    return [
        lst('itemtype', '문항 모형', ITEMTYPES, 'auto'),
        opt('itemtypeSpec', 'String', '문항별 모형 (예: 3PL: 1-5)', default=''),
        opt('answerKey', 'String', '정답 키 (예: 3,1,4,2)', default=''),
    ]


MISSING_OPTS = [
    lst('missing', '결측 처리', [('asis', '그대로 결측'), ('zero', '모두 0점 (오답)'),
                                  ('omitzero', '생략 0점·미도달 결측')], 'asis'),
    opt('missTab', 'Bool', '결측 응답 요약 (문항별 생략·미도달)', default=False),
]


def estimation_opts(mg=False):
    o = [
        lst('method', '추정 방법', [('EM', 'EM (고정 구적점)'), ('QMCEM', 'QMCEM (준몬테카를로)'),
                                ('MHRM', 'MH-RM'), ('MCEM', 'MCEM')], 'EM'),
        opt('quadpts', 'Integer', '구적점 수 (0 = 자동)', min=0, max=200, default=0),
        opt('tol', 'Number', '수렴 기준 TOL (0 = 기본값)', min=0, default=0),
        opt('ncycles', 'Integer', '최대 반복 수', min=10, max=100000, default=500),
        opt('se', 'Bool', '모수 표준오차', default=False),
        lst('setype', '표준오차 방법', [('Oakes', 'Oakes'), ('crossprod', '교차곱'), ('Louis', 'Louis'),
                                  ('sandwich', '샌드위치'), ('Richardson', 'Richardson'),
                                  ('Fisher', 'Fisher 정보'), ('complete', '완전자료'), ('MHRM', 'MH-RM')], 'Oakes'),
    ]
    if not mg:
        o.append(lst('dentype', '잠재 분포', [('Gaussian', '정규'), ('empiricalhist', '경험적 히스토그램'),
                                            ('empiricalhist_Woods', '경험적 (Woods)'),
                                            ('Davidian-4', 'Davidian 곡선 (4차)')], 'Gaussian'))
    return o


def output_opts():
    return [
        opt('m2', 'Bool', '제한정보 적합도 (M2)', default=True),
        lst('m2type', 'M2 종류', [('auto', '자동 (M2*·C2)'), ('M2*', 'M2*'), ('M2', 'M2'), ('C2', 'C2')], 'auto'),
        lst('parType', '모수 표기', [('irt', 'IRT 모수 (a, b, g, u)'), ('si', '기울기-절편 (a, d)')], 'irt'),
        opt('loadings', 'Bool', '요인부하량·공통성', default=True),
        opt('groupPars', 'Bool', '잠재 분포 모수 (평균·공분산)', default=False),
        opt('itemfit', 'Bool', '문항 적합도', default=True),
        opt('fitStats', 'NMXList', '문항 적합도 통계',
            options=[{'name': 'S_X2', 'title': 'S-X²'}, {'name': 'Zh', 'title': 'Zh'},
                     {'name': 'infit', 'title': 'infit·outfit'}, {'name': 'X2', 'title': 'X² (Bock)'},
                     {'name': 'G2', 'title': 'G²'}, {'name': 'PV_Q1', 'title': 'PV-Q1'}],
            default=['S_X2']),
        lst('padjust', 'p값 보정', [('none', '안 함'), ('holm', 'Holm'), ('BH', 'Benjamini-Hochberg'),
                                 ('bonferroni', 'Bonferroni')], 'none'),
        opt('ld', 'Bool', '지역 의존성', default=False),
        lst('ldType', 'LD 지표', [('Q3', 'Yen Q3'), ('LD', 'LD χ² · Cramér V')], 'Q3'),
        opt('ldCut', 'Number', '표시 기준 (|Q3| 또는 |V| 이상)', min=0, max=1, default=0.2),
        opt('personfit', 'Bool', '피험자 적합도 (Zh·infit·outfit)', default=False),
        opt('personList', 'Bool', '적합하지 않은 피험자 목록', default=False),
        opt('personN', 'Integer', '목록에 보일 인원 (Zh가 낮은 순)', min=1, max=500, default=20),
        opt('reliability', 'Bool', '신뢰도 (주변·경험적)', default=True),
        lst('scoreMethod', '능력 추정 방법', [('EAP', 'EAP'), ('MAP', 'MAP'), ('ML', 'ML'), ('WLE', 'WLE'),
                                         ('EAPsum', 'EAP (합산점수)'), ('plausible', '유의측정값')], 'EAP'),
        opt('scores', 'Bool', '능력 추정값 요약', default=True),
        opt('sumTable', 'Bool', '합산점수–θ 변환표', default=False),
        opt('plotTrace', 'Bool', '문항특성곡선 / 범주반응곡선', default=False),
        opt('plotInfo', 'Bool', '문항정보함수', default=False),
        opt('plotItemScore', 'Bool', '문항 기대점수 곡선', default=False),
        lst('groupMode', '묶음 그래프', [('none', '그리지 않음'), ('all', '모든 문항'),
                                               ('chunk', 'N문항씩'), ('custom', '직접 지정')], 'none'),
        opt('groupSize', 'Integer', '한 그래프의 문항 수', min=2, max=50, default=5),
        opt('groupSpec', 'String', '묶음 (예: 1-5; 6, 8, 10)', default=''),
        opt('groupTrace', 'Bool', '묶음 문항특성곡선', default=True),
        opt('groupInfo', 'Bool', '묶음 문항정보함수', default=False),
        opt('plotTif', 'Bool', '검사정보함수와 표준오차', default=True),
        opt('plotTcc', 'Bool', '검사특성곡선 (기대 총점)', default=False),
        opt('plotRxx', 'Bool', '조건부 신뢰도', default=False),
        opt('plotTheta', 'Bool', '능력 추정값 분포', default=False),
        opt('plotWright', 'Bool', '문항-피험자 지도 (Wright map)', default=False),
        opt('wald', 'String', 'Wald 제약식', default=''),
        opt('boot', 'Bool', '부트스트랩 표준오차·신뢰구간', default=False),
        opt('bootR', 'Integer', '부트스트랩 반복 수', min=10, max=5000, default=100),
        opt('areaInfo', 'Bool', '구간 정보량', default=False),
        opt('areaLo', 'Number', '구간 하한 θ', default=-2),
        opt('areaHi', 'Number', '구간 상한 θ', default=2),
        opt('multiIdx', 'Bool', '다차원 문항 지수 (MDISC·MDIFF)', default=False),
        opt('plotEmp', 'Bool', '경험적 문항특성곡선 (관찰 vs 모형)', default=False),
        opt('empBins', 'Integer', '능력 구간 수', min=3, max=30, default=10),
        opt('thetaOut', 'Output', '능력 추정값'),
        opt('seOut', 'Output', '능력 추정 표준오차'),
        opt('zhOut', 'Output', '피험자 적합도 Zh'),
    ]


def syntax_hidden():
    return [
        opt('syntax', 'String', hidden=True, default=''),
        opt('code', 'String', hidden=True, default=''),
        opt('toggle', 'Bool', hidden=True, default=False),
    ]


DATA = opt('data', 'Data')
ITEMS = opt('items', 'Variables', '문항', suggested=['nominal', 'ordinal', 'continuous'], permitted=['numeric'])

INT_MODEL = [
    opt('factors', 'Array', '요인', default=[{'label': 'F1', 'vars': []}],
        template={'type': 'Group', 'elements': [
            {'name': 'label', 'type': 'String'},
            {'name': 'vars', 'type': 'Variables', 'suggested': ['nominal', 'ordinal', 'continuous'],
             'permitted': ['numeric']}]}),
    lst('structure', '모형 구조', [('cfa', '확인적 (요인 상자)'), ('efa', '탐색적 (요인 수 지정)'),
                                ('bifactor', '이중요인')], 'cfa'),
    opt('factorCor', 'Bool', '요인 간 상관 추정', default=True),
    opt('twoTier', 'String', 'Two-tier 일반 요인', default=''),
    opt('nfact', 'Integer', '탐색적 요인 수', min=1, max=10, default=2),
    lst('rotate', '회전', [('oblimin', 'oblimin'), ('geominQ', 'geomin (사각)'), ('promax', 'promax'),
                          ('varimax', 'varimax'), ('geominT', 'geomin (직각)'), ('none', '안 함')], 'oblimin'),
]

MODEL_OPTS = ['factors', 'structure', 'factorCor', 'nfact', 'twoTier', 'items', 'code', 'toggle', 'itemtype', 'itemtypeSpec', 'answerKey', 'missing',
              'method', 'quadpts', 'tol', 'ncycles', 'se', 'setype', 'dentype']


def a_yaml(name, title, desc, options, usage):
    return {'name': name, 'title': title, 'menuGroup': 'EduIRT', 'version': VERSION, 'jas': '1.2',
            'description': {'main': desc, 'R': {'dontrun': True, 'usage': usage}},
            'options': options}


# ---------------------------------------------------------------- 결과
def tbl(name, title, columns, **kw):
    d = {'name': name, 'title': title, 'type': 'Table'}
    d.update(kw)
    d['columns'] = columns
    return d


def col(name, title, type_='number', **kw):
    d = {'name': name, 'title': title, 'type': type_}
    d.update(kw)
    return d


def img(name, title, render, w=500, h=380, **kw):
    d = {'name': name, 'title': title, 'type': 'Image', 'width': w, 'height': h, 'renderFun': render}
    d.update(kw)
    return d


def arr_img(name, title, render, visible, clear, w=500, h=380):
    return {'name': name, 'title': title, 'type': 'Array', 'visible': visible,
            'template': {'title': '($key)', 'type': 'Image', 'width': w, 'height': h, 'renderFun': render,
                         'clearWith': clear}}


def results_main(name, title, model_opts):
    M = model_opts
    out = [
        {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
        {'name': 'mstate', 'title': 'state', 'type': 'Image', 'visible': False, 'width': 1, 'height': 1,
         'clearWith': M},
        tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=M),
        tbl('fit', '모형 적합도', [col('n', 'N', 'integer'), col('npar', '모수 수', 'integer'),
                                 col('ll', '로그우도'), col('aic', 'AIC'), col('bic', 'BIC'),
                                 col('sabic', 'SABIC'), col('hq', 'HQ')], rows=1, clearWith=M),
        tbl('m2tab', '제한정보 적합도', [col('stat', 'M2'), col('df', 'df', 'integer'), col('p', 'p', format='zto,pvalue'),
                                    col('rmsea', 'RMSEA'), col('rmseaLo', '90% 하한'), col('rmseaHi', '90% 상한'),
                                    col('srmsr', 'SRMSR'), col('tli', 'TLI'), col('cfi', 'CFI')],
            rows=1, visible='(m2)', clearWith=M + ['m2type']),
        tbl('pars', '문항 모수', [col('item', '문항', 'text'), col('itype', '모형', 'text')],
            clearWith=M + ['parType']),
        tbl('load', '요인부하량 (표준화)', [col('item', '문항', 'text')], visible='(loadings)', clearWith=M + ['rotate']),
        tbl('fcor', '요인 간 상관', [col('f', '', 'text')], visible='(loadings)', clearWith=M + ['rotate']),
        tbl('gpars', '잠재 분포 모수', [col('par', '모수', 'text'), col('est', '추정값'), col('se', 'SE')],
            visible='(groupPars)', clearWith=M),
        tbl('ifit', '문항 적합도', [col('item', '문항', 'text')], visible='(itemfit)',
            clearWith=M + ['fitStats', 'padjust', 'scoreMethod']),
        tbl('ldtab', '지역 의존성', [col('i1', '문항 1', 'text'), col('i2', '문항 2', 'text'), col('val', '값'),
                                 col('x2', 'χ²'), col('p', 'p', format='zto,pvalue')],
            visible='(ld)', clearWith=M + ['ldType', 'ldCut']),
        tbl('misstab', '결측 응답 요약', [col('item', '문항', 'text'), col('n', '응답', 'integer'),
                                       col('omit', '생략', 'integer'), col('nr', '미도달', 'integer'), col('pct', '결측 %')],
            visible='(missTab)', clearWith=M),
        tbl('pfit', '피험자 적합도', [col('stat', '', 'text'), col('value', '')], visible='(personfit)',
            clearWith=M + ['scoreMethod']),
        tbl('pflag', '적합하지 않은 피험자', [col('row', '행', 'integer'), col('sum', '합산점수'), col('nresp', '응답 수', 'integer'),
                                          col('theta', 'θ'), col('zh', 'Zh'), col('outfit', 'outfit'), col('infit', 'infit')],
            visible='(personList)', clearWith=M + ['scoreMethod', 'personN']),
        tbl('rel', '신뢰도', [col('f', '요인', 'text'), col('marg', '주변 신뢰도'), col('emp', '경험적 신뢰도')],
            visible='(reliability)', clearWith=M + ['scoreMethod']),
        tbl('scoreTab', '능력 추정값 요약', [col('f', '요인', 'text'), col('n', 'N', 'integer'), col('mean', '평균'),
                                         col('sd', 'SD'), col('min', '최솟값'), col('max', '최댓값'),
                                         col('mse', '평균 SE')],
            visible='(scores)', clearWith=M + ['scoreMethod']),
        tbl('sumtab', '합산점수–θ 변환표', [col('sum', '합산점수', 'integer'), col('theta', 'θ (EAP)'), col('se', 'SE'),
                                         col('obs', '관찰 빈도', 'integer'), col('exp', '기대 빈도')],
            visible='(sumTable)', clearWith=M),
        tbl('waldtab', 'Wald 검정', [col('test', '제약', 'text'), col('w', 'W'), col('df', 'df', 'integer'),
                                   col('p', 'p', format='zto,pvalue')], clearWith=M + ['wald']),
        tbl('boottab', '부트스트랩 표준오차', [col('item', '문항', 'text'), col('par', '모수', 'text'), col('est', '추정값'),
                                         col('se', '부트스트랩 SE'), col('lo', '2.5%', superTitle='95% 백분위 CI'),
                                         col('hi', '97.5%', superTitle='95% 백분위 CI')],
            visible='(boot)', clearWith=M + ['bootR']),
        tbl('areatab', '구간 정보량', [col('item', '문항', 'text'), col('info', '구간 정보'), col('total', '전체 정보'),
                                   col('prop', '비율')], visible='(areaInfo)', clearWith=M + ['areaLo', 'areaHi']),
        tbl('mdtab', '다차원 문항 지수', [col('item', '문항', 'text'), col('mdisc', 'MDISC')], visible='(multiIdx)', clearWith=M),
        arr_img('itemTrace', '문항특성곡선', '.plotItemTrace', '(plotTrace)', M),
        arr_img('itemEmp', '경험적 문항특성곡선', '.plotItemEmp', '(plotEmp)', M + ['empBins']),
        arr_img('itemInfo', '문항정보함수', '.plotItemInfo', '(plotInfo)', M),
        arr_img('itemScore', '문항 기대점수 곡선', '.plotItemScore', '(plotItemScore)', M),
        arr_img('groupTrace', '묶음 문항특성곡선', '.plotGroup', '(groupTrace)', M + ['groupMode', 'groupSize', 'groupSpec'], 600, 420),
        arr_img('groupInfo', '묶음 문항정보함수', '.plotGroup', '(groupInfo)', M + ['groupMode', 'groupSize', 'groupSpec'], 600, 420),
        img('tif', '검사정보함수와 표준오차', '.plotTif', visible='(plotTif)', clearWith=M),
        img('tcc', '검사특성곡선', '.plotTcc', visible='(plotTcc)', clearWith=M),
        img('rxx', '조건부 신뢰도', '.plotRxx', visible='(plotRxx)', clearWith=M),
        img('thetaHist', '능력 추정값 분포', '.plotThetaHist', visible='(plotTheta)', clearWith=M + ['scoreMethod']),
        img('wright', '문항-피험자 지도', '.plotWright', 600, 420, visible='(plotWright)', clearWith=M + ['scoreMethod']),
        {'name': 'thetaOut', 'title': '능력 추정값', 'type': 'Output', 'initInRun': True,
         'measureType': 'continuous', 'clearWith': M + ['scoreMethod']},
        {'name': 'seOut', 'title': '능력 추정 표준오차', 'type': 'Output', 'initInRun': True,
         'measureType': 'continuous', 'clearWith': M + ['scoreMethod']},
        {'name': 'zhOut', 'title': '피험자 적합도 Zh', 'type': 'Output', 'measureType': 'continuous',
         'clearWith': M + ['scoreMethod']},
    ]
    return {'name': name, 'title': title, 'jrs': '1.1', 'items': out}


# ---------------------------------------------------------------- UI
def cb(name, **kw):
    d = {'type': 'CheckBox', 'name': name}
    d.update(kw)
    return d


def combo(name, **kw):
    d = {'type': 'ComboBox', 'name': name}
    d.update(kw)
    return d


def tbox(name, fmt='number', **kw):
    d = {'type': 'TextBox', 'name': name, 'format': fmt}
    d.update(kw)
    return d


def label(text, children):
    return {'type': 'Label', 'label': text, 'children': children}


def collapse(text, children, collapsed=True):
    return {'type': 'CollapseBox', 'label': text, 'collapsed': collapsed, 'stretchFactor': 1, 'children': children}


def layout(children, margin='large'):
    return {'type': 'LayoutBox', 'margin': margin, 'children': children}


def ui_model_common(key=True):
    return [combo('itemtype'), tbox('itemtypeSpec', 'string', width='largest')] +         ([tbox('answerKey', 'string', width='largest')] if key else [])


def ui_estimation(mg=False):
    ch = [combo('method'), tbox('quadpts'), tbox('tol'), tbox('ncycles'),
          cb('se', children=[combo('setype', enable='(se)')])]
    if not mg:
        ch.append(combo('dentype'))
    return collapse('추정', [layout(ch)])


def ui_outputs():
    return [
        collapse('적합도', [layout([
            cb('m2', children=[combo('m2type', enable='(m2)')]),
            cb('itemfit', children=[{'type': 'ComboBox', 'name': 'padjust', 'enable': '(itemfit)'}]),
            label('문항 적합도 통계', [cb('fitStats_S_X2', optionPart='S_X2', optionName='fitStats', enable='(itemfit)'),
                                cb('fitStats_Zh', optionPart='Zh', optionName='fitStats', enable='(itemfit)'),
                                cb('fitStats_infit', optionPart='infit', optionName='fitStats', enable='(itemfit)'),
                                cb('fitStats_X2', optionPart='X2', optionName='fitStats', enable='(itemfit)'),
                                cb('fitStats_G2', optionPart='G2', optionName='fitStats', enable='(itemfit)'),
                                cb('fitStats_PV_Q1', optionPart='PV_Q1', optionName='fitStats', enable='(itemfit)')]),
            cb('ld', children=[combo('ldType', enable='(ld)'), tbox('ldCut', enable='(ld)')]),
            cb('personfit'),
            cb('personList', children=[tbox('personN', enable='(personList)')]),
        ])], collapsed=False),
        collapse('검정·정밀도', [layout([
            tbox('wald', 'string', width='largest'),
            cb('boot', children=[tbox('bootR', enable='(boot)')]),
            cb('areaInfo', children=[tbox('areaLo', enable='(areaInfo)'), tbox('areaHi', enable='(areaInfo)')]),
            cb('multiIdx'),
        ])]),
        collapse('모수·점수', [layout([
            combo('parType'), cb('loadings'), cb('groupPars'), cb('reliability'),
            combo('scoreMethod'), cb('scores'), cb('sumTable'),
        ])]),
        collapse('그래프', [
            label('문항별', [cb('plotTrace'), cb('plotInfo'), cb('plotItemScore'),
                          cb('plotEmp', children=[tbox('empBins', enable='(plotEmp)')])]),
            label('여러 문항 묶음', [combo('groupMode'), tbox('groupSize', enable='(groupMode:chunk)'),
                                tbox('groupSpec', 'string', width='large', enable='(groupMode:custom)'),
                                cb('groupTrace'), cb('groupInfo')]),
            label('검사 전체', [cb('plotTif'), cb('plotTcc'), cb('plotRxx'), cb('plotTheta'), cb('plotWright')]),
        ]),
        collapse('저장', [layout([{'type': 'Output', 'name': 'thetaOut'}, {'type': 'Output', 'name': 'seOut'},
                                 {'type': 'Output', 'name': 'zhOut'}])]),
    ]


def ui_root(name, title, children, events=None):
    d = {'title': title, 'name': name, 'jus': '3.0', 'stage': 0, 'compilerMode': 'tame'}
    if events:
        d['events'] = events
    d['children'] = children
    return d


SYN_EDITOR = {'type': 'CustomControl', 'name': 'syntax', 'stretchFactor': 1,
              'events': {'creating': './syneditor::editor_creating'}}
SYN_EVENTS = {'update': './syneditor::update'}

# ================================================================= irtint
int_opts = [DATA] + INT_MODEL + common_model_opts() + MISSING_OPTS + estimation_opts() + output_opts()
dump(os.path.join(JDIR, 'irtint.a.yaml'), a_yaml(
    'irtint', 'IRT 분석 (인터랙티브)',
    '문항을 요인 상자에 끌어 넣어 일차원·다차원(확인적·탐색적)·이중요인 IRT 모형을 mirt로 추정한다.',
    int_opts, 'irtint(data, factors = list(list(label = "F1", vars = paste0("item_", sprintf("%02d", 1:20)))))'))
dump(os.path.join(JDIR, 'irtint.r.yaml'), results_main('irtint', 'IRT 분석', MODEL_OPTS))
dump(os.path.join(JDIR, 'irtint.u.yaml'), ui_root('irtint', 'IRT 분석 (인터랙티브)', [
    {'type': 'VariableSupplier', 'persistentItems': True, 'stretchFactor': 1, 'children': [
        {'type': 'TargetLayoutBox', 'label': '요인', 'children': [
            {'type': 'ListBox', 'name': 'factors', 'height': 'large', 'addButton': '요인 추가',
             'templateName': 'linreg-block-template',
             'events': {'listItemAdded': './intevents::onFactorAdded',
                        'listItemRemoved': './intevents::onFactorsChanged',
                        'change': './intevents::onFactorVarsChanged'},
             'template': {'type': 'LayoutBox', 'margin': 'normal', 'children': [
                 {'type': 'TextBox', 'valueKey': ['label'], 'borderless': True, 'name': 'blockName',
                  'stretchFactor': 1, 'margin': 'normal', 'events': {'change': './intevents::onFactorNameChange'}},
                 {'type': 'VariablesListBox', 'valueFilter': 'unique', 'valueKey': ['vars'], 'name': 'blockList',
                  'isTarget': True, 'height': 'auto', 'ghostText': '문항을 여기로 끌어 오세요'}]}}]}]},
    collapse('모형', [layout([
        combo('structure'), cb('factorCor', enable='(structure:cfa)'),
        tbox('nfact', enable='(structure:efa)'), combo('rotate', enable='(structure:efa)'),
        tbox('twoTier', 'string', width='largest', enable='(structure:bifactor)'),
    ] + ui_model_common() + [combo('missing'), cb('missTab')])], collapsed=False),
    ui_estimation(),
] + ui_outputs(), {'update': './intevents::update'}))

# ================================================================= irtsyn
syn_opts = [DATA, ITEMS] + syntax_hidden() + common_model_opts() + MISSING_OPTS + estimation_opts() + output_opts()
dump(os.path.join(JDIR, 'irtsyn.a.yaml'), a_yaml(
    'irtsyn', 'IRT 분석 (syntax)',
    'mirt.model 문법(F1 = 1-10, COV = F1*F2, CONSTRAIN, PRIOR, FIXED, START 등)으로 모형을 직접 써서 mirt로 추정한다.',
    syn_opts, 'irtsyn(data, items = paste0("item_", sprintf("%02d", 1:20)), code = "F1 = 1-20")'))
dump(os.path.join(JDIR, 'irtsyn.r.yaml'), results_main('irtsyn', 'IRT 분석', MODEL_OPTS))
dump(os.path.join(JDIR, 'irtsyn.u.yaml'), ui_root('irtsyn', 'IRT 분석 (syntax)', [
    {'type': 'VariableSupplier', 'persistentItems': False, 'stretchFactor': 1, 'children': [
        {'type': 'TargetLayoutBox', 'label': '문항', 'children': [
            {'type': 'VariablesListBox', 'name': 'items', 'isTarget': True}]}]},
    {'type': 'LayoutBox', 'stretchFactor': 1, 'children': [SYN_EDITOR]},
    collapse('모형', [layout(ui_model_common() + [combo('missing'), cb('missTab')])], collapsed=False),
    ui_estimation(),
] + ui_outputs(), SYN_EVENTS))

# ================================================================= irtmg (다집단·DIF)
MG_MODEL = ['items', 'group', 'code', 'toggle', 'itemtype', 'itemtypeSpec', 'answerKey', 'method', 'quadpts', 'tol', 'ncycles',
            'se', 'setype', 'invariance', 'anchors']
mg_opts = [DATA, ITEMS,
           opt('group', 'Variable', '집단', suggested=['nominal', 'ordinal'], permitted=['factor', 'numeric']),
           opt('anchors', 'Variables', '앵커 문항', suggested=['nominal', 'ordinal', 'continuous'], permitted=['numeric'], default=None),
           ] + syntax_hidden() + common_model_opts() + [
    lst('invariance', '동일성 수준', [('configural', '형태 동일'),
                                              ('metric', '기울기 동일'),
                                              ('scalar', '기울기·절편 동일'),
                                              ('anchor', '앵커 문항만 동일')], 'scalar'),
    opt('compareInv', 'Bool', '동일성 수준 비교 (형태·기울기·절편)', default=True),
    opt('dif', 'Bool', 'DIF 검정 (우도비)', default=True),
    lst('difPars', '검정할 모수', [('all', '기울기 + 절편'), ('int', '절편(난이도)만'), ('slope', '기울기(변별도)만')], 'all'),
    lst('difScheme', '절차', [('auto', '자동'), ('drop', 'drop (하나씩 풀기)'),
                            ('add', 'add (하나씩 고정)'), ('drop_sequential', 'drop 순차 (앵커 정화)'),
                            ('add_sequential', 'add 순차')], 'auto'),
    lst('padjust', 'p값 보정', [('none', '안 함'), ('holm', 'Holm'), ('BH', 'Benjamini-Hochberg'),
                             ('bonferroni', 'Bonferroni')], 'holm'),
    opt('drf', 'Bool', 'DRF·DTF 효과크기', default=False),
    opt('sibtest', 'Bool', 'SIBTEST (문항별)', default=False),
    opt('groupParsTab', 'Bool', '집단별 문항 모수', default=True),
    lst('parType', '모수 표기', [('irt', 'IRT 모수 (a, b, g, u)'), ('si', '기울기-절편 (a, d)')], 'irt'),
    opt('latentTab', 'Bool', '집단별 잠재 평균·분산', default=True),
    opt('plotGroupTrace', 'Bool', '집단별 문항특성곡선', default=True),
    lst('plotWhich', '그릴 문항', [('dif', 'DIF 문항만'), ('all', '모든 문항')], 'dif'),
    opt('plotGroupTcc', 'Bool', '집단별 검사특성곡선', default=False),
] + [o for o in estimation_opts(mg=True)]

dump(os.path.join(JDIR, 'irtmg.a.yaml'), a_yaml(
    'irtmg', '다집단 IRT·DIF',
    'mirt::multipleGroup으로 집단 간 측정동일성을 비교하고, DIF(우도비)·DRF/DTF·SIBTEST로 차별기능문항을 찾는다.',
    mg_opts, 'irtmg(data, items = paste0("item_", sprintf("%02d", 1:20)), group = "gender")'))
MGc = MG_MODEL
dump(os.path.join(JDIR, 'irtmg.r.yaml'), {'name': 'irtmg', 'title': '다집단 IRT·DIF', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=MGc),
    tbl('inv', '측정동일성 비교', [col('model', '모형', 'text'), col('npar', '모수 수', 'integer'), col('ll', '로그우도'),
                               col('aic', 'AIC'), col('bic', 'BIC'), col('x2', 'Δχ²'), col('df', 'Δdf', 'integer'),
                               col('p', 'p', format='zto,pvalue')], visible='(compareInv)', clearWith=MGc),
    tbl('latent', '집단별 잠재 평균·분산', [col('group', '집단', 'text'), col('dim', '요인', 'text'),
                                      col('mean', '평균'), col('var', '분산')],
        visible='(latentTab)', clearWith=MGc),
    tbl('pars', '집단별 문항 모수', [col('group', '집단', 'text'), col('item', '문항', 'text')],
        visible='(groupParsTab)', clearWith=MGc + ['parType']),
    tbl('dif', 'DIF 검정 (우도비)', [col('item', '문항', 'text'), col('aic', 'ΔAIC'), col('sabic', 'ΔSABIC'),
                                   col('bic', 'ΔBIC'), col('x2', 'χ²'), col('df', 'df', 'integer'),
                                   col('p', 'p', format='zto,pvalue'), col('padj', '보정 p', format='zto,pvalue'),
                                   col('flag', '판정', 'text')],
        visible='(dif)', clearWith=MGc + ['dif', 'difPars', 'difScheme', 'padjust']),
    tbl('drfItem', '문항별 DRF (sDIF·uDIF)', [col('item', '문항', 'text'), col('sdif', 'sDIF'), col('udif', 'uDIF'),
                                           col('ddif', 'dDIF')], visible='(drf)', clearWith=MGc),
    tbl('drfTest', '검사 수준 DTF', [col('stat', '', 'text'), col('value', '값')], visible='(drf)', clearWith=MGc),
    tbl('sib', 'SIBTEST', [col('item', '문항', 'text'), col('type', '종류', 'text'), col('beta', 'β'),
                           col('x2', 'χ²'), col('df', 'df', 'integer'), col('p', 'p', format='zto,pvalue')],
        visible='(sibtest)', clearWith=['items', 'group']),
    arr_img('groupTrace', '집단별 문항특성곡선', '.plotGroupTrace', '(plotGroupTrace)',
            MGc + ['dif', 'difPars', 'difScheme', 'padjust', 'plotWhich']),
    img('groupTcc', '집단별 검사특성곡선', '.plotGroupTcc', visible='(plotGroupTcc)', clearWith=MGc),
]})
dump(os.path.join(JDIR, 'irtmg.u.yaml'), ui_root('irtmg', '다집단 IRT·DIF', [
    # 앵커는 문항 상자에 넣은 문항 중에서 고르므로 변수 목록에 문항이 남아 있어야 한다(persistentItems)
    {'type': 'VariableSupplier', 'persistentItems': True, 'stretchFactor': 1, 'children': [
        {'type': 'TargetLayoutBox', 'label': '문항', 'children': [
            {'type': 'VariablesListBox', 'name': 'items', 'isTarget': True}]},
        {'type': 'TargetLayoutBox', 'label': '집단', 'children': [
            {'type': 'VariablesListBox', 'name': 'group', 'maxItemCount': 1, 'isTarget': True}]},
        {'type': 'TargetLayoutBox', 'label': '앵커 문항 (선택)', 'children': [
            {'type': 'VariablesListBox', 'name': 'anchors', 'isTarget': True}]}]},
    collapse('모형 syntax (선택 — 비우면 일차원)', [{'type': 'LayoutBox', 'stretchFactor': 1, 'children': [SYN_EDITOR]}]),
    collapse('모형', [layout(ui_model_common() + [combo('invariance'), cb('compareInv')])], collapsed=False),
    collapse('DIF', [layout([
        cb('dif', children=[combo('difPars', enable='(dif)'), combo('difScheme', enable='(dif)'),
                            combo('padjust', enable='(dif)')]),
        cb('drf'), cb('sibtest')])], collapsed=False),
    collapse('출력', [layout([combo('parType'), cb('groupParsTab'), cb('latentTab'),
                             cb('plotGroupTrace', children=[combo('plotWhich', enable='(plotGroupTrace)')]),
                             cb('plotGroupTcc')])]),
    ui_estimation(mg=True),
], SYN_EVENTS))


# ================================================================= 공통: 단순 문항 상자 UI
def ui_items(extra=None, persistent=False):
    ch = [{'type': 'TargetLayoutBox', 'label': '문항', 'children': [
        {'type': 'VariablesListBox', 'name': 'items', 'isTarget': True}]}]
    for nm, lab, single in (extra or []):
        lb = {'type': 'VariablesListBox', 'name': nm, 'isTarget': True}
        if single:
            lb['maxItemCount'] = 1
        ch.append({'type': 'TargetLayoutBox', 'label': lab, 'children': [lb]})
    return {'type': 'VariableSupplier', 'persistentItems': persistent, 'stretchFactor': 1, 'children': ch}


def simple_est():
    return [opt('ncycles', 'Integer', '최대 반복 수', min=10, max=100000, default=2000)]


# ================================================================= irtexpl (설명적 IRT)
EX_M = ['items', 'covs', 'cluster', 'modelType', 'itemtype', 'itemtypeSpec', 'answerKey', 'design', 'ncycles']
ex_opts = [DATA, ITEMS,
    opt('covs', 'Variables', '피험자 공변인', suggested=['continuous', 'nominal', 'ordinal'], permitted=['numeric', 'factor'], default=None),
    opt('cluster', 'Variable', '군집 (학급·학교)', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    lst('modelType', '모형', [('lr', '잠재 회귀 (θ ~ 공변인)'), ('lltm', 'LLTM (문항 특성)'),
                             ('ml', '다층 (무선 절편)')], 'lr'),
] + common_model_opts() + [
    opt('design', 'String', '문항 특성 (특성 = 값)', default=''),
    opt('compare', 'Bool', '기저 모형과 비교', default=True),
    opt('plotLltm', 'Bool', 'Rasch 난이도 vs LLTM 예측 난이도', default=True),
    opt('plotLr', 'Bool', '공변인 효과 그래프', default=False),
    opt('code', 'String', hidden=True, default=''), opt('toggle', 'Bool', hidden=True, default=False),
    opt('syntax', 'String', hidden=True, default=''),
] + simple_est()
dump(os.path.join(JDIR, 'irtexpl.a.yaml'), a_yaml('irtexpl', '설명적 IRT',
    '피험자 공변인으로 능력을 설명하는 잠재 회귀, 문항 특성으로 난이도를 설명하는 LLTM, 군집 무선 절편을 넣은 다층 IRT(mixedmirt).',
    ex_opts, 'irtexpl(data, items = paste0("item_", sprintf("%02d", 1:20)), covs = "x")'))
dump(os.path.join(JDIR, 'irtexpl.r.yaml'), {'name': 'irtexpl', 'title': '설명적 IRT', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=EX_M),
    tbl('coef', '효과 추정값', [col('term', '항', 'text'), col('est', '추정값'), col('se', 'SE'), col('z', 'z'),
                             col('p', 'p', format='zto,pvalue')], clearWith=EX_M),
    tbl('rand', '무선 효과', [col('term', '', 'text'), col('var', '분산'), col('lo', '95% 하한'), col('hi', '95% 상한')],
        clearWith=EX_M),
    tbl('comp', '기저 모형과 비교', [col('model', '모형', 'text'), col('npar', '모수 수', 'integer'), col('ll', '로그우도'),
                                  col('aic', 'AIC'), col('bic', 'BIC'), col('x2', 'χ²'), col('df', 'df', 'integer'),
                                  col('p', 'p', format='zto,pvalue')], visible='(compare)', clearWith=EX_M + ['compare']),
    tbl('items', '문항 모수', [col('item', '문항', 'text')], clearWith=EX_M),
    img('lltmPlot', 'Rasch 난이도 vs LLTM 예측 난이도', '.plotLltm', visible='(plotLltm)', clearWith=EX_M),
    img('lrPlot', '공변인 효과', '.plotLr', visible='(plotLr)', clearWith=EX_M),
]})
dump(os.path.join(JDIR, 'irtexpl.u.yaml'), ui_root('irtexpl', '설명적 IRT', [
    ui_items([('covs', '피험자 공변인', False), ('cluster', '군집 (다층 모형)', True)]),
    collapse('모형', [layout([combo('modelType')] + ui_model_common() + [
        tbox('design', 'string', width='largest', enable='(modelType:lltm)')])], collapsed=False),
    collapse('출력', [layout([cb('compare'), cb('plotLltm'), cb('plotLr')]), layout([tbox('ncycles')])]),
]))

# ================================================================= irtmix (혼합 IRT)
MX_M = ['items', 'itemtype', 'itemtypeSpec', 'answerKey', 'nclass', 'nstarts', 'ncycles', 'seed']
mx_opts = [DATA, ITEMS] + common_model_opts() + [
    opt('nclass', 'Integer', '잠재 집단 수', min=2, max=8, default=2),
    opt('compareK', 'Bool', '집단 수 1~K 비교', default=True),
    opt('nstarts', 'Integer', '무선 시작값 수 (지역 최대 방지)', min=1, max=50, default=3),
    opt('seed', 'Integer', '난수 시드', default=1234),
    opt('classPars', 'Bool', '집단별 문항 모수', default=True),
    opt('plotProfile', 'Bool', '집단별 문항 난이도 프로파일', default=True),
    opt('plotTrace', 'Bool', '집단별 문항특성곡선', default=False),
    opt('classOut', 'Output', '잠재 집단'),
    opt('postOut', 'Output', '소속 확률 (최대)'),
] + simple_est()
dump(os.path.join(JDIR, 'irtmix.a.yaml'), a_yaml('irtmix', '혼합 IRT (잠재 집단)',
    'multipleGroup(dentype = "mixture-K")로 문항 모수가 다른 잠재 집단을 찾는다. 집단 수 비교, 집단 비율·문항 모수, 소속 확률.',
    mx_opts, 'irtmix(data, items = paste0("item_", sprintf("%02d", 1:20)), nclass = 2)'))
dump(os.path.join(JDIR, 'irtmix.r.yaml'), {'name': 'irtmix', 'title': '혼합 IRT', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=MX_M),
    tbl('kcomp', '잠재 집단 수 비교', [col('k', '집단 수', 'integer'), col('npar', '모수 수', 'integer'), col('ll', '로그우도'),
                                   col('aic', 'AIC'), col('bic', 'BIC'), col('sabic', 'SABIC'), col('entropy', '엔트로피')],
        visible='(compareK)', clearWith=MX_M + ['compareK']),
    tbl('classes', '잠재 집단', [col('cls', '집단', 'text'), col('pi', '추정 비율'), col('n', '배정 인원', 'integer'),
                                col('pct', '배정 %'), col('post', '평균 소속 확률')], clearWith=MX_M),
    tbl('cpars', '집단별 문항 모수', [col('cls', '집단', 'text'), col('item', '문항', 'text')],
        visible='(classPars)', clearWith=MX_M),
    img('profile', '집단별 문항 난이도 프로파일', '.plotProfile', 650, 400, visible='(plotProfile)', clearWith=MX_M),
    {'name': 'ctrace', 'title': '집단별 문항특성곡선', 'type': 'Array', 'visible': '(plotTrace)',
     'template': {'title': '($key)', 'type': 'Image', 'width': 500, 'height': 380, 'renderFun': '.plotCTrace', 'clearWith': MX_M}},
    {'name': 'classOut', 'title': '잠재 집단', 'type': 'Output', 'measureType': 'nominal', 'clearWith': MX_M},
    {'name': 'postOut', 'title': '소속 확률', 'type': 'Output', 'measureType': 'continuous', 'clearWith': MX_M},
]})
dump(os.path.join(JDIR, 'irtmix.u.yaml'), ui_root('irtmix', '혼합 IRT (잠재 집단)', [
    ui_items(),
    collapse('모형', [layout(ui_model_common() + [tbox('nclass'), cb('compareK'), tbox('nstarts'), tbox('seed'), tbox('ncycles')])],
             collapsed=False),
    collapse('출력', [layout([cb('classPars'), cb('plotProfile'), cb('plotTrace')])]),
    collapse('저장', [layout([{'type': 'Output', 'name': 'classOut'}, {'type': 'Output', 'name': 'postOut'}])]),
]))

# ================================================================= irtlink (연계화·동등화)
LK_M = ['items', 'form', 'anchors', 'itemtype', 'itemtypeSpec', 'answerKey', 'ncycles']
lk_opts = [DATA, ITEMS,
    opt('form', 'Variable', '검사지 (집단)', suggested=['nominal'], permitted=['factor', 'numeric']),
    opt('anchors', 'Variables', '공통 문항', suggested=['nominal', 'ordinal', 'continuous'], permitted=['numeric']),
] + common_model_opts() + [
    opt('concurrent', 'Bool', '동시 추정 (다집단, 공통 문항 고정)', default=True),
    opt('separate', 'Bool', '분리 추정 + 연계화 상수', default=True),
    opt('linkMethods', 'NMXList', '연계화 방법', options=[{'name': 'mm', 'title': 'Mean/Mean'}, {'name': 'ms', 'title': 'Mean/Sigma'},
        {'name': 'hb', 'title': 'Haebara'}, {'name': 'sl', 'title': 'Stocking-Lord'}], default=['mm', 'ms', 'hb', 'sl']),
    opt('trueScore', 'Bool', 'IRT 진점수 동등화', default=True),
    opt('obsScore', 'Bool', 'IRT 관찰점수 동등화', default=True),
    opt('synW', 'Number', '새 검사지 비중 (0 ~ 1)', min=0, max=1, default=0.5),
    opt('scoreDist', 'Bool', '점수 분포 요약 (합성 집단)', default=True),
    opt('plotTcc', 'Bool', '두 검사지의 검사특성곡선', default=True),
    opt('plotEq', 'Bool', '동등화 함수', default=True),
] + simple_est()
dump(os.path.join(JDIR, 'irtlink.a.yaml'), a_yaml('irtlink', 'IRT 연계화·동등화',
    '공통 문항 비동등 집단(NEAT) 설계: 동시 추정, 분리 추정 후 Mean/Mean·Mean/Sigma·Haebara·Stocking-Lord 척도 연계화, IRT 진점수·관찰점수 동등화.',
    lk_opts, 'irtlink(data, items = paste0("item_", sprintf("%02d", 1:30)), form = "form", anchors = paste0("item_", sprintf("%02d", 11:20)))'))
dump(os.path.join(JDIR, 'irtlink.r.yaml'), {'name': 'irtlink', 'title': 'IRT 연계화·동등화', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '설계', [col('name', '', 'text'), col('value', '', 'text')], clearWith=LK_M),
    tbl('conc', '동시 추정: 검사지 집단의 잠재 분포', [col('form', '검사지', 'text'), col('mean', '평균'), col('sd', 'SD')],
        visible='(concurrent)', clearWith=LK_M),
    tbl('consts', '연계화 상수 (새 검사지 → 기준 척도: θ* = Aθ + B)', [col('method', '방법', 'text'), col('A', 'A'), col('B', 'B')],
        visible='(separate)', clearWith=LK_M + ['linkMethods']),
    tbl('anch', '공통 문항 모수 (분리 추정)', [col('item', '문항', 'text'), col('a_ref', 'a', superTitle='기준'),
        col('b_ref', 'b', superTitle='기준'), col('a_new', 'a', superTitle='새 검사지'), col('b_new', 'b', superTitle='새 검사지'),
        col('a_sl', 'a', superTitle='새 → 기준 (SL)'), col('b_sl', 'b', superTitle='새 → 기준 (SL)')],
        visible='(separate)', clearWith=LK_M),
    tbl('pars', '문항 모수 (기준 척도, 동시 추정)', [col('item', '문항', 'text'), col('forms', '검사지', 'text')],
        visible='(concurrent)', clearWith=LK_M),
    tbl('eqtab', '동등화표 (새 검사지 → 기준 검사지)', [col('x', '새 검사지 점수', 'integer'),
        col('theta', 'θ', superTitle='진점수 동등화', visible='(trueScore)'),
        col('y', '기준 등가 점수', superTitle='진점수 동등화', visible='(trueScore)'),
        col('fx', '점수 확률 f(x)', superTitle='관찰점수 동등화', visible='(obsScore)'),
        col('yo', '기준 등가 점수', superTitle='관찰점수 동등화', visible='(obsScore)')],
        visible='(trueScore || obsScore)', clearWith=LK_M + ['synW']),
    tbl('dist', '점수 분포 요약 (합성 집단, IRT 모형 기반)', [col('score', '점수', 'text'), col('mean', '평균'), col('sd', 'SD'),
        col('skew', '왜도'), col('kurt', '첨도')], visible='(obsScore && scoreDist)', clearWith=LK_M + ['synW']),
    img('tccPlot', '검사특성곡선', '.plotTcc', visible='(plotTcc)', clearWith=LK_M),
    img('eqPlot', '동등화 함수', '.plotEq', visible='(plotEq)', clearWith=LK_M + ['synW', 'trueScore', 'obsScore']),
]})
dump(os.path.join(JDIR, 'irtlink.u.yaml'), ui_root('irtlink', 'IRT 연계화·동등화', [
    ui_items([('form', '검사지 (집단)', True), ('anchors', '공통 문항 (비우면 자동)', False)], persistent=True),
    collapse('모형', [layout(ui_model_common() + [tbox('ncycles')])], collapsed=False),
    collapse('방법', [layout([cb('concurrent'), cb('separate'),
        label('연계화 방법', [cb('linkMethods_mm', optionName='linkMethods', optionPart='mm', enable='(separate)'),
                         cb('linkMethods_ms', optionName='linkMethods', optionPart='ms', enable='(separate)'),
                         cb('linkMethods_hb', optionName='linkMethods', optionPart='hb', enable='(separate)'),
                         cb('linkMethods_sl', optionName='linkMethods', optionPart='sl', enable='(separate)')]),
        cb('trueScore'), cb('obsScore', children=[tbox('synW', enable='(obsScore)'), cb('scoreDist', enable='(obsScore)')]),
        cb('plotTcc'), cb('plotEq')])], collapsed=False),
]))

# ================================================================= irtcat (CAT 시뮬레이션)
CT_M = ['items', 'itemtype', 'itemtypeSpec', 'answerKey', 'ncycles']
CT_S = CT_M + ['nsim', 'thetaSource', 'select', 'randomesque', 'startTheta', 'estimator', 'maxItems', 'minItems', 'seStop', 'seed']
ct_opts = [DATA, ITEMS] + common_model_opts() + [
    opt('nsim', 'Integer', '가상 피험자 수', min=10, max=20000, default=500),
    lst('thetaSource', '피험자 능력', [('normal', '정규분포 N(0, 1)'), ('estimated', '자료의 EAP 추정값'),
                                         ('grid', '−3 ~ 3 균등 격자')], 'normal'),
    lst('select', '문항 선택', [('MI', '최대 정보 (MI)'), ('KL', 'KL (사후 가중)'), ('random', '무선')], 'MI'),
    opt('randomesque', 'Integer', '노출 제어 k (1 = 안 함)', min=1, max=20, default=1),
    opt('startTheta', 'Number', '시작 θ', default=0),
    lst('estimator', '능력 추정', [('EAP', 'EAP'), ('MAP', 'MAP')], 'EAP'),
    opt('maxItems', 'Integer', '최대 문항 수', min=1, max=500, default=20),
    opt('minItems', 'Integer', '최소 문항 수', min=1, max=500, default=5),
    opt('seStop', 'Number', '종료 기준 SE (0 = 고정 길이)', min=0, max=2, default=0.3),
    opt('seed', 'Integer', '난수 시드', default=1234),
    opt('exampleTheta', 'Number', '예시 피험자의 참 θ', default=1),
    opt('plotExample', 'Bool', '예시 피험자의 추정 과정', default=True),
    opt('plotCond', 'Bool', '능력 구간별 정확도·검사 길이', default=True),
    opt('plotExpo', 'Bool', '문항 노출률', default=True),
] + simple_est()
dump(os.path.join(JDIR, 'irtcat.a.yaml'), a_yaml('irtcat', 'CAT 시뮬레이션',
    '응답 자료로 문제은행을 보정하고 컴퓨터 적응형 검사(최대 정보·KL·무선 선택, 노출 제어, SE 종료)를 모의 실험한다.',
    ct_opts, 'irtcat(data, items = paste0("item_", sprintf("%02d", 1:20)))'))
dump(os.path.join(JDIR, 'irtcat.r.yaml'), {'name': 'irtcat', 'title': 'CAT 시뮬레이션', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('bank', '문제은행', [col('name', '', 'text'), col('value', '', 'text')], clearWith=CT_M),
    tbl('summ', 'CAT 결과 요약', [col('name', '', 'text'), col('cat', 'CAT'), col('fixed', '무선 고정형 (같은 길이)'),
                                col('full', '전체 문항')], clearWith=CT_S),
    tbl('cond', '능력 구간별 결과', [col('bin', 'θ 구간', 'text'), col('n', 'N', 'integer'), col('len', '평균 문항 수'),
                                  col('bias', '편향'), col('rmse', 'RMSE'), col('se', '평균 SE')], clearWith=CT_S),
    tbl('expo', '문항 노출률', [col('item', '문항', 'text'), col('rate', '노출률'), col('a', 'a'), col('b', 'b (평균)')],
        clearWith=CT_S),
    img('exPlot', '예시 피험자의 추정 과정', '.plotExample', 600, 380, visible='(plotExample)', clearWith=CT_S + ['exampleTheta']),
    img('condPlot', '능력 구간별 정확도·검사 길이', '.plotCond', 650, 380, visible='(plotCond)', clearWith=CT_S),
    img('expoPlot', '문항 노출률', '.plotExpo', 650, 380, visible='(plotExpo)', clearWith=CT_S),
]})
dump(os.path.join(JDIR, 'irtcat.u.yaml'), ui_root('irtcat', 'CAT 시뮬레이션', [
    ui_items(),
    collapse('문제은행 보정', [layout(ui_model_common() + [tbox('ncycles')])]),
    collapse('CAT 설정', [layout([tbox('nsim'), combo('thetaSource'), combo('select'), tbox('randomesque'),
        tbox('startTheta'), combo('estimator'), tbox('maxItems'), tbox('minItems'), tbox('seStop'), tbox('seed')])],
        collapsed=False),
    collapse('출력', [layout([cb('plotExample', children=[tbox('exampleTheta', enable='(plotExample)')]),
                             cb('plotCond'), cb('plotExpo')])]),
]))


# ================================================================= irtmst (MST 시뮬레이션)
MS_S = CT_M + ['design', 'pathLen', 'routeLen', 'target2', 'cut2', 'target3', 'cut3', 'routing', 'nsim', 'thetaSource', 'estimator', 'seed']
ms_opts = [DATA, ITEMS] + common_model_opts() + [
    lst('design', '설계 (단계별 모듈 수)', [('13', '1-3'), ('133', '1-3-3'), ('12', '1-2'), ('123', '1-2-3')], '13'),
    opt('pathLen', 'Integer', '한 학생이 푸는 문항 수', min=3, max=200, default=20),
    opt('routeLen', 'Integer', '라우팅 모듈 문항 수 (0 = 자동)', min=0, max=199, default=0),
    opt('target2', 'String', '2단계 목표 θ (빈칸 = 자동)', default=''),
    opt('cut2', 'String', '2단계 라우팅 기준 θ (빈칸 = 자동)', default=''),
    opt('target3', 'String', '3단계 목표 θ (빈칸 = 자동)', default=''),
    opt('cut3', 'String', '3단계 라우팅 기준 θ (빈칸 = 자동)', default=''),
    lst('routing', '라우팅 방법', [('theta', '능력 추정값'), ('nc', '정답 수(합산점수)')], 'theta'),
    opt('nsim', 'Integer', '가상 피험자 수', min=10, max=20000, default=1000),
    lst('thetaSource', '피험자 능력', [('normal', '정규분포 N(0, 1)'), ('estimated', '자료의 EAP 추정값'),
                                         ('grid', '−3 ~ 3 균등 격자')], 'normal'),
    lst('estimator', '능력 추정', [('EAP', 'EAP'), ('MAP', 'MAP')], 'EAP'),
    opt('seed', 'Integer', '난수 시드', default=1234),
    opt('plotInfo', 'Bool', '모듈 정보함수', default=True),
    opt('plotCond', 'Bool', '능력 구간별 정확도', default=True),
] + simple_est()
dump(os.path.join(JDIR, 'irtmst.a.yaml'), a_yaml('irtmst', 'MST 시뮬레이션',
    '응답 자료로 문제은행을 보정하고 모듈을 조립해 단계적 적응형 검사(MST)를 모의 실시한 뒤 CAT·고정형 검사와 비교한다.',
    ms_opts, 'irtmst(data, items = paste0("item_", sprintf("%02d", 1:60)))'))
dump(os.path.join(JDIR, 'irtmst.r.yaml'), {'name': 'irtmst', 'title': 'MST 시뮬레이션', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('bank', '문제은행', [col('name', '', 'text'), col('value', '', 'text')], clearWith=CT_M),
    tbl('modules', '조립한 모듈', [col('stage', '단계', 'integer'), col('module', '모듈', 'text'), col('n', '문항 수', 'integer'),
                                  col('target', '목표 θ'), col('a', 'a 평균'), col('b', 'b 평균'), col('expo', '노출률'),
                                  col('items', '문항', 'text')], clearWith=MS_S),
    tbl('summ', 'MST 결과 요약', [col('name', '검사', 'text'), col('len', '문항 수', 'integer'), col('bank', '쓰인 은행 문항', 'integer'),
                                col('r', '상관 r(θ, θ̂)'), col('bias', '편향'), col('rmse', 'RMSE'), col('se', '평균 SE')], clearWith=MS_S),
    tbl('cond', '능력 구간별 RMSE', [col('bin', 'θ 구간', 'text'), col('n', 'N', 'integer'), col('mst', 'MST'), col('cat', 'CAT'),
                                   col('fixed', '고정형'), col('full', '전체 문항')], clearWith=MS_S),
    tbl('route', '라우팅 결과', [col('stage', '단계', 'integer'), col('true', '참 θ로 본 모듈', 'text'), col('n', 'N', 'integer'),
                              col('e', '쉬움', 'integer', superTitle='실제로 간 모듈'), col('m', '보통', 'integer', superTitle='실제로 간 모듈'),
                              col('h', '어려움', 'integer', superTitle='실제로 간 모듈'), col('hit', '맞게 간 비율')], clearWith=MS_S),
    tbl('paths', '경로별 결과', [col('path', '경로', 'text'), col('n', 'N', 'integer'), col('pct', '비율'), col('th', '참 θ 평균'),
                              col('rmse', 'RMSE'), col('se', '평균 SE')], clearWith=MS_S),
    img('infoPlot', '모듈 정보함수', '.plotInfo', 650, 380, visible='(plotInfo)', clearWith=MS_S),
    img('condPlot', '능력 구간별 정확도', '.plotCond', 650, 380, visible='(plotCond)', clearWith=MS_S),
]})
dump(os.path.join(JDIR, 'irtmst.u.yaml'), ui_root('irtmst', 'MST 시뮬레이션', [
    ui_items(),
    collapse('문제은행 보정', [layout(ui_model_common() + [tbox('ncycles')])]),
    collapse('MST 설계', [layout([combo('design'), tbox('pathLen'), tbox('routeLen'), combo('routing'),
        tbox('target2', 'string', width='large'), tbox('cut2', 'string', width='large'),
        tbox('target3', 'string', width='large', enable="(design:133 || design:123)"),
        tbox('cut3', 'string', width='large', enable="(design:133 || design:123)")])], collapsed=False),
    collapse('모의 실험', [layout([tbox('nsim'), combo('thetaSource'), combo('estimator'), tbox('seed')])], collapsed=False),
    collapse('출력', [layout([cb('plotInfo'), cb('plotCond')])]),
]))


# ================================================================= irtrasch (Rasch 추정 방식 비교)
RA_M = ['items', 'answerKey', 'model', 'methods']
ra_opts = [DATA, ITEMS,
    opt('answerKey', 'String', '정답 키 (예: 3,1,4,2)', default=''),
    lst('model', '모형', [('auto', '자동 (Rasch·PCM)'), ('pcm', '부분점수모형 (PCM)'), ('rsm', '평정척도모형 (RSM)')], 'auto'),
    opt('methods', 'NMXList', '추정 방식', options=[{'name': 'cml', 'title': 'CMLE (조건부, eRm)'},
        {'name': 'mml', 'title': 'MMLE (주변, TAM)'}, {'name': 'jml', 'title': 'JMLE (결합, TAM)'}],
        default=['cml', 'mml', 'jml']),
    opt('thresholds', 'Bool', '범주 문턱 (다분)', default=True),
    lst('fitMethod', '적합도·신뢰도 기준 추정', [('cml', 'CMLE'), ('mml', 'MMLE')], 'cml'),
    opt('itemfit', 'Bool', '문항 적합도 (infit·outfit)', default=True),
    opt('sepRel', 'Bool', '분리 지수·분리 신뢰도', default=True),
    opt('lrTest', 'Bool', 'Andersen 우도비 검정 (CMLE)', default=False),
    lst('lrSplit', '집단 나누기', [('median', '원점수 중앙값'), ('mean', '원점수 평균'), ('var', '변수로')], 'median'),
    opt('splitVar', 'Variable', '나눌 변수', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    opt('waldTest', 'Bool', '문항별 Wald 검정 (CMLE)', default=False),
    opt('plotCompare', 'Bool', '추정 방식별 난이도 비교', default=True),
    opt('plotLR', 'Bool', '두 집단 난이도 비교 그래프', default=False),
    opt('plotWright', 'Bool', '문항-피험자 지도 (Wright map)', default=False),
    opt('wleOut', 'Output', '능력 추정값 (WLE)'),
]
dump(os.path.join(JDIR, 'irtrasch.a.yaml'), a_yaml('irtrasch', 'Rasch 분석 (추정 방식 비교)',
    'Rasch 계열 모형(이분 Rasch·PCM·RSM)을 조건부(CMLE, eRm)·주변(MMLE, TAM)·결합(JMLE, TAM) 최대우도로 추정해 나란히 비교하고, infit·outfit, 분리 신뢰도, Andersen 우도비 검정을 제공한다.',
    ra_opts, 'irtrasch(data, items = paste0("item_", sprintf("%02d", 1:20)))'))
dump(os.path.join(JDIR, 'irtrasch.r.yaml'), {'name': 'irtrasch', 'title': 'Rasch 분석', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=RA_M),
    tbl('est', '문항 난이도 (추정 방식별, 문항 평균 0으로 맞춤)', [col('item', '문항', 'text')], clearWith=RA_M),
    tbl('thr', '범주 문턱', [col('item', '문항', 'text')], visible='(thresholds)', clearWith=RA_M + ['fitMethod']),
    tbl('ifit', '문항 적합도', [col('item', '문항', 'text'), col('outfit', 'outfit MSQ'), col('outz', 'outfit t'),
                             col('infit', 'infit MSQ'), col('inz', 'infit t')], visible='(itemfit)', clearWith=RA_M + ['fitMethod']),
    tbl('sep', '분리 지수·신뢰도', [col('facet', '', 'text'), col('sd', '관찰 SD'), col('rmse', 'RMSE'), col('g', '분리 지수 G'),
                                 col('strata', '층 수'), col('rel', '분리 신뢰도')], visible='(sepRel)', clearWith=RA_M + ['fitMethod']),
    tbl('lr', 'Andersen 우도비 검정', [col('test', '', 'text'), col('lr', 'LR χ²'), col('df', 'df', 'integer'),
                                    col('p', 'p', format='zto,pvalue')], visible='(lrTest)', clearWith=RA_M + ['lrSplit', 'splitVar']),
    tbl('wald', '문항별 Wald 검정', [col('item', '문항', 'text'), col('b1', '집단 1 난이도'), col('b2', '집단 2 난이도'),
                                  col('z', 'z'), col('p', 'p', format='zto,pvalue')], visible='(waldTest)', clearWith=RA_M + ['lrSplit', 'splitVar']),
    img('cmpPlot', '추정 방식별 난이도 비교', '.plotCompare', 600, 420, visible='(plotCompare)', clearWith=RA_M),
    img('lrPlot', '두 집단 난이도 비교', '.plotLR', 500, 450, visible='(plotLR)', clearWith=RA_M + ['lrSplit', 'splitVar']),
    img('wright', '문항-피험자 지도', '.plotWright', 600, 450, visible='(plotWright)', clearWith=RA_M),
    {'name': 'wleOut', 'title': '능력 추정값 (WLE)', 'type': 'Output', 'measureType': 'continuous', 'clearWith': RA_M},
]})
dump(os.path.join(JDIR, 'irtrasch.u.yaml'), ui_root('irtrasch', 'Rasch 분석 (추정 방식 비교)', [
    ui_items([('splitVar', '집단 나누기 변수 (선택)', True)]),
    collapse('모형', [layout([combo('model'), tbox('answerKey', 'string', width='largest'),
        label('추정 방식', [cb('methods_cml', optionName='methods', optionPart='cml'),
                         cb('methods_mml', optionName='methods', optionPart='mml'),
                         cb('methods_jml', optionName='methods', optionPart='jml')])])], collapsed=False),
    collapse('출력', [layout([cb('thresholds'), combo('fitMethod'), cb('itemfit'), cb('sepRel'),
        cb('lrTest'), combo('lrSplit'), cb('waldTest'), cb('plotCompare'), cb('plotLR'), cb('plotWright')])], collapsed=False),
    collapse('저장', [layout([{'type': 'Output', 'name': 'wleOut'}])]),
]))

# ================================================================= irtmfrm (다국면 Rasch)
MF_M = ['person', 'facets', 'items', 'stepType', 'inter', 'ncycles']
mf_opts = [DATA,
    opt('person', 'Variable', '피험자 ID', suggested=['nominal'], permitted=['factor', 'numeric', 'id'], default=None),
    opt('facets', 'Variables', '국면 (채점자·과제 등)', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    opt('items', 'Variables', '채점 기준 (점수)', suggested=['ordinal', 'continuous'], permitted=['numeric'], default=None),
    lst('stepType', '평정 척도', [('rsm', '공통 척도 (평정척도형)'), ('item', '기준마다 (부분점수형)'),
                                ('facet', '첫 국면마다')], 'rsm'),
    lst('inter', '편향 분석', [('none', '안 함'), ('itemFacet', '채점 기준 × 첫 국면'),
                                     ('facetFacet', '첫 국면 × 둘째 국면')], 'none'),
    opt('facetFit', 'Bool', '국면별 측정값·적합도', default=True),
    opt('sepTab', 'Bool', '분리 지수·신뢰도·동질성 검정', default=True),
    opt('personTab', 'Bool', '피험자 측정값 요약', default=True),
    opt('interN', 'Number', '편향 표시 기준 |t| 이상', min=0, default=2),
    opt('plotWright', 'Bool', '국면 지도 (Wright map)', default=True),
    opt('plotCat', 'Bool', '범주 확률 곡선', default=False),
    opt('plotInter', 'Bool', '편향 그래프', default=False),
    opt('ncycles', 'Integer', '최대 반복 수', min=10, max=100000, default=1000),
    opt('thetaOut', 'Output', '피험자 측정값 (WLE)'),
    opt('fairOut', 'Output', '공정 평균 (평균 채점자 기준)'),
]
dump(os.path.join(JDIR, 'irtmfrm.a.yaml'), a_yaml('irtmfrm', '다국면 Rasch 모형',
    'TAM::tam.mml.mfr로 다국면 Rasch 모형(MFRM)을 추정한다. 한 행 = 피험자 × 채점자(× 과제) 조합, 열 = 채점 기준 점수. 채점자 엄격성, 국면별 infit·outfit, 분리 신뢰도, 편향(상호작용) 분석, 공정 평균.',
    mf_opts, 'irtmfrm(data, person = "student", facets = "rater", items = c("content", "organization", "expression", "mechanics"))'))
dump(os.path.join(JDIR, 'irtmfrm.r.yaml'), {'name': 'irtmfrm', 'title': '다국면 Rasch 모형', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=MF_M),
    {'name': 'facetTabs', 'title': '국면별 측정값', 'type': 'Array', 'visible': '(facetFit)',
     'template': {'title': '($key)', 'type': 'Table', 'clearWith': MF_M, 'columns': [
        col('el', '요소', 'text'), col('n', '관찰 수', 'integer'), col('obs', '관찰 평균'), col('fair', '공정 평균'),
        col('m', '측정값 (로짓)'), col('se', 'SE'), col('infit', 'infit MSQ'), col('inz', 'infit t'),
        col('outfit', 'outfit MSQ'), col('outz', 'outfit t')]}},
    tbl('steps', '평정 척도 문턱', [col('scale', '척도', 'text'), col('step', '문턱', 'text'), col('est', '추정값'), col('se', 'SE')],
        clearWith=MF_M),
    tbl('sep', '분리 지수·신뢰도·동질성 검정', [col('facet', '국면', 'text'), col('sd', '관찰 SD'), col('rmse', 'RMSE'),
        col('g', '분리 지수 G'), col('strata', '층 수'), col('rel', '분리 신뢰도'), col('x2', '고정 χ²'),
        col('df', 'df', 'integer'), col('p', 'p', format='zto,pvalue')], visible='(sepTab)', clearWith=MF_M),
    tbl('persons', '피험자 측정값 요약', [col('name', '', 'text'), col('value', '')], visible='(personTab)', clearWith=MF_M),
    tbl('bias', '편향 분석', [col('a', '', 'text'), col('b', '', 'text'), col('est', '편향 (로짓)'), col('se', 'SE'),
        col('t', 't'), col('flag', '', 'text')], clearWith=MF_M + ['interN']),
    tbl('comp', '상호작용 모형 비교', [col('model', '모형', 'text'), col('npar', '모수 수', 'integer'), col('ll', '로그우도'),
        col('aic', 'AIC'), col('bic', 'BIC'), col('x2', 'χ²'), col('df', 'df', 'integer'), col('p', 'p', format='zto,pvalue')],
        clearWith=MF_M),
    img('wright', '국면 지도', '.plotWright', 650, 480, visible='(plotWright)', clearWith=MF_M),
    img('catPlot', '범주 확률 곡선', '.plotCat', 550, 400, visible='(plotCat)', clearWith=MF_M),
    img('biasPlot', '편향', '.plotBias', 650, 420, visible='(plotInter)', clearWith=MF_M),
    {'name': 'thetaOut', 'title': '피험자 측정값 (WLE)', 'type': 'Output', 'measureType': 'continuous', 'clearWith': MF_M},
    {'name': 'fairOut', 'title': '공정 평균', 'type': 'Output', 'measureType': 'continuous', 'clearWith': MF_M},
]})
dump(os.path.join(JDIR, 'irtmfrm.u.yaml'), ui_root('irtmfrm', '다국면 Rasch 모형', [
    # 변수 목록(VariableSupplier)에도 id를 허용해야 ID 형식 변수가 회색 처리되지 않는다(jamovi는 목록의 permitted로 거른다)
    {'type': 'VariableSupplier', 'persistentItems': False, 'stretchFactor': 1, 'permitted': ['numeric', 'factor', 'id'], 'children': [
        {'type': 'TargetLayoutBox', 'label': '피험자 ID', 'children': [
            {'type': 'VariablesListBox', 'name': 'person', 'isTarget': True, 'maxItemCount': 1}]},
        {'type': 'TargetLayoutBox', 'label': '국면 (채점자·과제 등)', 'children': [
            {'type': 'VariablesListBox', 'name': 'facets', 'isTarget': True}]},
        {'type': 'TargetLayoutBox', 'label': '채점 기준 (점수)', 'children': [
            {'type': 'VariablesListBox', 'name': 'items', 'isTarget': True}]}]},
    collapse('모형', [layout([combo('stepType'), combo('inter'), tbox('ncycles')])], collapsed=False),
    collapse('출력', [layout([cb('facetFit'), cb('sepTab'), cb('personTab'), tbox('interN'),
        cb('plotWright'), cb('plotCat'), cb('plotInter')])], collapsed=False),
    collapse('저장', [layout([{'type': 'Output', 'name': 'thetaOut'}, {'type': 'Output', 'name': 'fairOut'}])]),
]))

# ================================================================= cdm (인지진단 모형)
CD_M = ['items', 'code', 'toggle', 'model', 'modelSpec', 'attDist', 'hierarchy', 'mono', 'answerKey']
CDM_MODELS = [('GDINA', 'G-DINA (일반)'), ('DINA', 'DINA (비보상)'), ('DINO', 'DINO (보상)'),
              ('ACDM', 'A-CDM (가산)'), ('LLM', 'LLM (선형 로짓)'), ('RRUM', 'R-RUM')]
cd_opts = [DATA, ITEMS,
    opt('group', 'Variable', '집단 (DIF)', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    opt('cluster', 'Variable', '학급 (학급 인지요소 지도)', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    opt('syntax', 'String', hidden=True, default=''), opt('code', 'String', hidden=True, default=''),
    opt('toggle', 'Bool', hidden=True, default=False),
    opt('answerKey', 'String', '정답 키 (예: 3,1,4,2)', default=''),
    lst('model', '모형 (모든 문항)', CDM_MODELS, 'GDINA'),
    opt('modelSpec', 'String', '문항별 모형 (예: DINA: 1-12)', default=''),
    lst('attDist', '인지요소 분포', [('saturated', '포화'), ('higher.order', '고차 (일반 능력)'),
                               ('independent', '인지요소 독립')], 'saturated'),
    opt('hierarchy', 'String', '인지요소 위계 (예: A1 > A2; A2 > A3)', default=''),
    opt('mono', 'Bool', '단조성 제약', default=False),
    opt('absFit', 'Bool', '절대 적합도 (M2·RMSEA2·SRMSR)', default=True),
    lst('parType', '문항 모수', [('auto', '자동'), ('prob', '잠재 집단별 정답 확률'), ('delta', 'δ (G-DINA 효과)')], 'auto'),
    opt('prevTab', 'Bool', '인지요소 숙달률', default=True),
    opt('classTab', 'Bool', '잠재 집단(숙달 프로파일) 비율', default=True),
    opt('accTab', 'Bool', '분류 정확도·일관성', default=True),
    opt('itemFit', 'Bool', '문항 적합도', default=False),
    opt('qval', 'Bool', 'Q행렬 타당화 (PVAF)', default=False),
    opt('qvalEps', 'Number', 'PVAF 기준', min=0.5, max=1, default=0.95),
    opt('itemModel', 'Bool', '문항별 모형 선택 (Wald)', default=False),
    opt('compareModels', 'Bool', '모형 비교 (여섯 모형)', default=False),
    opt('dif', 'Bool', 'DIF (집단 변수 필요)', default=False),
    opt('plotPrev', 'Bool', '인지요소 숙달률 그래프', default=True),
    opt('plotItem', 'Bool', '문항별 정답 확률 그래프', default=False),
    opt('plotCluster', 'Bool', '학급 인지요소 지도', default=False),
    opt('student', 'Integer', '학생 보고서 행 (0 = 안 함)', min=0, default=0),
    opt('probOut', 'Output', '인지요소 숙달 확률'),
    opt('profOut', 'Output', '숙달 프로파일 (MAP)'),
    opt('countOut', 'Output', '숙달 인지요소 수'),
]
dump(os.path.join(JDIR, 'cdm.a.yaml'), a_yaml('cdm', '인지진단 모형',
    'GDINA 패키지로 인지진단 모형(G-DINA, DINA, DINO, A-CDM, LLM, R-RUM)을 추정한다. 부분 점수 문항은 순차 모형. Q행렬 입력, 인지요소 숙달률·잠재 집단, 분류 정확도, 절대 적합도, Q행렬 타당화, 문항별 모형 선택, 모형 비교, 인지요소 위계·고차 모형, DIF(CDM 패키지), 학급·학생 진단 보고.',
    cd_opts, 'cdm(data, items = paste0("item_", sprintf("%02d", 1:20)), code = "1 0 0 0")'))
dump(os.path.join(JDIR, 'cdm.r.yaml'), {'name': 'cdm', 'title': '인지진단 모형', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '모형 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=CD_M),
    tbl('qtab', 'Q행렬', [col('item', '문항', 'text')], clearWith=CD_M),
    tbl('fit', '상대 적합도', [col('model', '모형', 'text'), col('npar', '모수 수', 'integer'), col('dev', '−2LL'),
        col('aic', 'AIC'), col('bic', 'BIC'), col('caic', 'CAIC'), col('sabic', 'SABIC')], clearWith=CD_M),
    tbl('abs', '절대 적합도', [col('m2', 'M2'), col('df', 'df', 'integer'), col('p', 'p', format='zto,pvalue'),
        col('rmsea', 'RMSEA2'), col('lo', '90% 하한'), col('hi', '90% 상한'), col('srmsr', 'SRMSR')],
        rows=1, visible='(absFit)', clearWith=CD_M),
    tbl('pars', '문항 모수', [col('item', '문항', 'text'), col('model', '모형', 'text')], clearWith=CD_M + ['parType']),
    tbl('prev', '인지요소 숙달률', [col('att', '인지요소', 'text'), col('label', '이름', 'text'), col('p', '숙달률'),
        col('acc', '분류 정확도'), col('cons', '분류 일관성')], visible='(prevTab)', clearWith=CD_M),
    tbl('classes', '잠재 집단(숙달 프로파일) 비율', [col('pattern', '프로파일', 'text'), col('label', '숙달한 인지요소', 'text'),
        col('prop', '추정 비율'), col('n', 'MAP 배정 인원', 'integer'), col('acc', '분류 정확도')],
        visible='(classTab)', clearWith=CD_M),
    tbl('acc', '분류 정확도·일관성', [col('level', '수준', 'text'), col('acc', '정확도'), col('cons', '일관성')],
        visible='(accTab)', clearWith=CD_M),
    tbl('ho', '고차 인지요소 모형', [col('att', '인지요소', 'text'), col('slope', '기울기'), col('int', '절편')], clearWith=CD_M),
    tbl('ifit', '문항 적합도', [col('item', '문항', 'text'), col('rmax', '최대 |z| (상관)'), col('rp', '조정 p (상관)', format='zto,pvalue'),
        col('lmax', '최대 |z| (로그 오즈비)'), col('lp', '조정 p (로그 오즈비)', format='zto,pvalue')],
        visible='(itemFit)', clearWith=CD_M),
    tbl('qv', 'Q행렬 타당화 (PVAF)', [col('item', '문항', 'text'), col('orig', '지정 q벡터', 'text'), col('pvafo', 'PVAF (지정)'),
        col('sug', '제안 q벡터', 'text'), col('pvafs', 'PVAF (제안)')], visible='(qval)', clearWith=CD_M + ['qvalEps']),
    tbl('imod', '문항별 모형 선택 (Wald)', [col('item', '문항', 'text'), col('sel', '선택 모형', 'text')],
        visible='(itemModel)', clearWith=CD_M),
    tbl('mcomp', '모형 비교 (모든 문항에 같은 모형)', [col('model', '모형', 'text'), col('npar', '모수 수', 'integer'),
        col('ll', '로그우도'), col('aic', 'AIC'), col('bic', 'BIC'), col('x2', 'LR χ² (vs G-DINA)'), col('df', 'df', 'integer'),
        col('p', 'p', format='zto,pvalue')], visible='(compareModels)', clearWith=CD_M),
    tbl('difTab', 'DIF (집단 간 문항 모수 Wald 검정)', [col('item', '문항', 'text'), col('x2', 'χ²'), col('df', 'df', 'integer'),
        col('p', 'p', format='zto,pvalue'), col('ph', 'Holm p', format='zto,pvalue'), col('ua', 'UA (효과크기)')],
        visible='(dif)', clearWith=CD_M + ['group']),
    tbl('clusterTab', '학급 인지요소 지도 (평균 숙달 확률)', [col('cl', '학급', 'text'), col('n', 'N', 'integer')],
        visible='(plotCluster)', clearWith=CD_M + ['cluster']),
    tbl('stuTab', '학생 진단 보고서', [col('att', '인지요소', 'text'), col('label', '이름', 'text'), col('p', '숙달 확률'),
        col('dec', '판정', 'text')], clearWith=CD_M + ['student']),
    img('prevPlot', '인지요소 숙달률', '.plotPrev', 550, 380, visible='(plotPrev)', clearWith=CD_M),
    {'name': 'itemPlots', 'title': '문항별 정답 확률', 'type': 'Array', 'visible': '(plotItem)',
     'template': {'title': '($key)', 'type': 'Image', 'width': 520, 'height': 360, 'renderFun': '.plotItem', 'clearWith': CD_M}},
    img('clusterPlot', '학급 인지요소 지도', '.plotCluster', 650, 450, visible='(plotCluster)', clearWith=CD_M + ['cluster']),
    img('stuPlot', '학생 진단 보고서', '.plotStudent', 550, 360, clearWith=CD_M + ['student']),
    {'name': 'probOut', 'title': '인지요소 숙달 확률', 'type': 'Output', 'initInRun': True, 'measureType': 'continuous', 'clearWith': CD_M},
    {'name': 'profOut', 'title': '숙달 프로파일 (MAP)', 'type': 'Output', 'measureType': 'nominal', 'clearWith': CD_M},
    {'name': 'countOut', 'title': '숙달 인지요소 수', 'type': 'Output', 'measureType': 'continuous', 'clearWith': CD_M},
]})
Q_EDITOR = {'type': 'CustomControl', 'name': 'syntax', 'stretchFactor': 1,
            'events': {'creating': './qeditor::editor_creating'}}
dump(os.path.join(JDIR, 'cdm.u.yaml'), ui_root('cdm', '인지진단 모형', [
    ui_items([('group', '집단 (DIF, 선택)', True), ('cluster', '학급 (선택)', True)]),
    {'type': 'LayoutBox', 'stretchFactor': 1, 'children': [Q_EDITOR]},
    collapse('모형', [layout([combo('model'), tbox('modelSpec', 'string', width='largest'), combo('attDist'),
        tbox('hierarchy', 'string', width='largest'), cb('mono'), tbox('answerKey', 'string', width='largest')])], collapsed=False),
    collapse('출력', [layout([cb('absFit'), combo('parType'), cb('prevTab'), cb('classTab'), cb('accTab'), cb('itemFit'),
        cb('qval', children=[tbox('qvalEps', enable='(qval)')]), cb('itemModel'), cb('compareModels'), cb('dif')])], collapsed=False),
    collapse('그래프·보고', [layout([cb('plotPrev'), cb('plotItem'), cb('plotCluster'), tbox('student')])]),
    collapse('저장', [layout([{'type': 'Output', 'name': 'probOut'}, {'type': 'Output', 'name': 'profOut'},
                             {'type': 'Output', 'name': 'countOut'}])]),
], {'update': './qeditor::update'}))

# ================================================================= npcd (비모수 인지진단, 1.6.0)
NP_M = ['items', 'code', 'toggle', 'method', 'hierarchy', 'answerKey']
np_opts = [DATA, ITEMS,
    opt('cluster', 'Variable', '학급 (학급 인지요소 지도)', suggested=['nominal'], permitted=['factor', 'numeric'], default=None),
    opt('syntax', 'String', hidden=True, default=''), opt('code', 'String', hidden=True, default=''),
    opt('toggle', 'Bool', hidden=True, default=False),
    opt('answerKey', 'String', '정답 키 (예: 3,1,4,2)', default=''),
    lst('method', '분류 방법', [('conj', 'NPC 결합형 (DINA형)'),
                             ('disj', 'NPC 이접형 (DINO형)'),
                             ('wconj', '가중 NPC'),
                             ('gnpc', 'G-NPC')], 'conj'),
    opt('hierarchy', 'String', '인지요소 위계 (예: A1 > A2; A2 > A3)', default=''),
    opt('prevTab', 'Bool', '인지요소 숙달 인원', default=True),
    opt('classTab', 'Bool', '숙달 프로파일 인원', default=True),
    opt('itemTab', 'Bool', '문항 점검 (분류 결과로 본 실수·추측)', default=True),
    opt('stuList', 'Bool', '학생별 판정표', default=False),
    opt('plotPrev', 'Bool', '인지요소 숙달 그래프', default=True),
    opt('plotCluster', 'Bool', '학급 인지요소 지도', default=False),
    opt('student', 'Integer', '학생 보고서 행 (0 = 안 함)', min=0, default=0),
    opt('profOut', 'Output', '숙달 프로파일'),
    opt('attOut', 'Output', '인지요소 판정 (1 숙달, 0 미숙달, 빈칸 보류)'),
]
dump(os.path.join(JDIR, 'npcd.a.yaml'), a_yaml('npcd', '비모수 인지진단 (소규모)',
    '모형을 추정하지 않고 이상 응답과의 거리로 학생을 분류하는 비모수 인지진단(NPC·가중 NPC·G-NPC). 학생이 적은 학급·학년의 진단 평가용. 동점·판정 여유로 판정 보류를 표시하고, 분류 결과로 문항을 점검한다.',
    np_opts, 'npcd(data, items = paste0("item_", sprintf("%02d", 1:20)), code = "1 0 0 0")'))
dump(os.path.join(JDIR, 'npcd.r.yaml'), {'name': 'npcd', 'title': '비모수 인지진단 (소규모)', 'jrs': '1.1', 'items': [
    {'name': 'instructions', 'title': '안내', 'type': 'Html', 'visible': True},
    tbl('info', '분석 정보', [col('name', '', 'text'), col('value', '', 'text')], clearWith=NP_M),
    tbl('qtab', 'Q행렬', [col('item', '문항', 'text')], clearWith=NP_M),
    tbl('prev', '인지요소 숙달 인원', [col('att', '인지요소', 'text'), col('label', '이름', 'text'), col('nm', '숙달', 'integer'),
        col('nn', '미숙달', 'integer'), col('nu', '판정 보류', 'integer'), col('p', '숙달 비율 (판정된 학생)'),
        col('mar', '판정 여유 중앙값')], visible='(prevTab)', clearWith=NP_M),
    tbl('classes', '숙달 프로파일 인원', [col('pattern', '프로파일', 'text'), col('label', '숙달한 인지요소', 'text'),
        col('n', '인원', 'integer'), col('prop', '비율')], visible='(classTab)', clearWith=NP_M),
    tbl('itemTab', '문항 점검', [col('item', '문항', 'text'), col('req', '필요한 인지요소', 'text'), col('p', '정답률'),
        col('n1', '숙달 학생 수', 'integer'), col('slip', '숙달 학생 오답률'), col('n0', '미숙달 학생 수', 'integer'),
        col('guess', '미숙달 학생 정답률'), col('agree', '이상 응답 일치율'), col('flag', '점검', 'text')],
        visible='(itemTab)', clearWith=NP_M),
    tbl('stuList', '학생별 판정표', [col('row', '행', 'text'), col('total', '정답 수', 'integer'), col('prof', '프로파일', 'text'),
        col('ties', '동점 프로파일', 'integer')], visible='(stuList)', clearWith=NP_M),
    tbl('clusterTab', '학급 인지요소 지도 (숙달 비율, 판정된 학생 기준)', [col('cl', '학급', 'text'), col('n', 'N', 'integer')],
        visible='(plotCluster)', clearWith=NP_M + ['cluster']),
    tbl('stuTab', '학생 진단 보고서', [col('att', '인지요소', 'text'), col('label', '이름', 'text'), col('dec', '판정', 'text'),
        col('mar', '판정 여유')], clearWith=NP_M + ['student']),
    img('prevPlot', '인지요소 숙달 인원', '.plotPrev', 550, 380, visible='(plotPrev)', clearWith=NP_M),
    img('clusterPlot', '학급 인지요소 지도', '.plotCluster', 650, 450, visible='(plotCluster)', clearWith=NP_M + ['cluster']),
    {'name': 'profOut', 'title': '숙달 프로파일', 'type': 'Output', 'initInRun': True, 'measureType': 'nominal', 'clearWith': NP_M},
    {'name': 'attOut', 'title': '인지요소 판정', 'type': 'Output', 'measureType': 'nominal', 'clearWith': NP_M},
]})
dump(os.path.join(JDIR, 'npcd.u.yaml'), ui_root('npcd', '비모수 인지진단 (소규모)', [
    ui_items([('cluster', '학급 (선택)', True)]),
    {'type': 'LayoutBox', 'stretchFactor': 1, 'children': [Q_EDITOR]},
    collapse('방법', [layout([combo('method'), tbox('hierarchy', 'string', width='largest'),
        tbox('answerKey', 'string', width='largest')])], collapsed=False),
    collapse('출력', [layout([cb('prevTab'), cb('classTab'), cb('itemTab'), cb('stuList')])], collapsed=False),
    collapse('그래프·보고', [layout([cb('plotPrev'), cb('plotCluster'), tbox('student')])]),
    collapse('저장', [layout([{'type': 'Output', 'name': 'profOut'}, {'type': 'Output', 'name': 'attOut'}])]),
], {'update': './qeditor::update'}))

print('yaml written:', sorted(f for f in os.listdir(JDIR) if f.startswith(('irt', 'cdm', 'npcd'))))
