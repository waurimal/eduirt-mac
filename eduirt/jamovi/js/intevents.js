// 요인 상자: 이름이 비면 F1, F2 … 로 채운다.
const fillNames = function(ui) {
    ui.factors.applyToItems(0, (item, index) => {
        let value = item.controls[0].value();
        if ( ! value || value.trim() === '')
            item.controls[0].setValue('F' + (index + 1));
    });
};

// 한 문항은 한 요인에만: 문항을 다른 요인에 넣으면 원래 요인에서 뺀다.
// (교차 부하는 IRT 분석 (syntax)에서 지정)
// ctx._owner = 지난번에 각 문항이 들어 있던 요인 번호
const oneFactorPerItem = function(ui, ctx) {
    let value = ui.factors.value();
    if ( ! Array.isArray(value))
        return;
    let prev = ctx._owner || {};
    let owner = {};
    // 1) 새로 옮겨 간 요인(지난번과 다른 요인)을 우선
    value.forEach((block, i) => {
        (block.vars || []).forEach((v) => {
            if (owner[v] === undefined && prev[v] !== undefined && prev[v] !== i)
                owner[v] = i;
        });
    });
    // 2) 나머지는 처음 나온 요인
    value.forEach((block, i) => {
        (block.vars || []).forEach((v) => {
            if (owner[v] === undefined)
                owner[v] = i;
        });
    });
    ctx._owner = owner;
    let changed = false;
    let next = value.map((block, i) => {
        let vars = block.vars || [];
        let keep = vars.filter((v) => owner[v] === i);
        if (keep.length !== vars.length)
            changed = true;
        return Object.assign({}, block, { vars: keep });
    });
    if (changed)
        ui.factors.setValue(next);
};

const events = {
    update: function(ui) {
        fillNames(ui);
        oneFactorPerItem(ui, this);
    },
    onFactorAdded: function(ui, data) {
        fillNames(ui);
        setTimeout(() => { data.item.controls[0].$input.focus(); }, 0);
    },
    onFactorsChanged: function(ui) {
        fillNames(ui);
        oneFactorPerItem(ui, this);
    },
    onFactorVarsChanged: function(ui) {
        oneFactorPerItem(ui, this);
    },
    onFactorNameChange: function(ui) { fillNames(ui); }
};

module.exports = events;
