// mirt 모형 syntax 입력 상자 (textarea). 실행 버튼 또는 Ctrl+Shift+Enter로 code 옵션에 반영한다.
const events = {

    editor_creating(ui) {
        let el = ui.syntax.el;
        el.style.display = 'flex';
        el.style.flexDirection = 'column';
        el.insertAdjacentHTML('beforeend', `
            <div class="eduirt-syn" style="display:flex;flex-direction:column;gap:6px;width:100%;">
                <div style="font-size:12px;color:#555;line-height:1.5;">
                    mirt 모형 syntax — 한 줄에 하나씩. 문항은 순번(1-10) 또는 이름(item_01, item_02)으로.<br>
                    예) F1 = 1-10 &nbsp;/&nbsp; F2 = 11-20 &nbsp;/&nbsp; COV = F1*F2 &nbsp;/&nbsp; CONSTRAIN = (1-5, a1)
                </div>
                <textarea class="eduirt-syn-text" spellcheck="false" wrap="off"
                    style="width:100%;min-height:170px;box-sizing:border-box;padding:6px 8px;
                           font-family:Consolas,'D2Coding',monospace;font-size:13px;line-height:1.45;
                           border:1px solid #b8b8b8;border-radius:2px;resize:vertical;tab-size:4;"></textarea>
                <div style="display:flex;align-items:center;gap:10px;">
                    <button class="eduirt-syn-run" type="button"
                        style="padding:3px 14px;border:1px solid #3e6da9;background:#3e6da9;color:#fff;
                               border-radius:2px;cursor:pointer;font-size:12px;">실행</button>
                    <span style="font-size:11px;color:#777;">Ctrl + Shift + Enter</span>
                    <span class="eduirt-syn-state" style="font-size:11px;color:#b05a00;"></span>
                </div>
            </div>`);

        this.$text = el.querySelector('.eduirt-syn-text');
        this.$run = el.querySelector('.eduirt-syn-run');
        this.$state = el.querySelector('.eduirt-syn-state');

        this.markDirty = () => {
            let dirty = this.$text.value !== (ui.code.value() || '');
            this.$state.textContent = dirty ? '실행하지 않은 변경이 있습니다' : '';
        };

        this.runSyntax = () => {
            ui.view.model.options.beginEdit();
            ui.code.setValue(this.$text.value);
            ui.toggle.setValue( ! ui.toggle.value());
            ui.view.model.options.endEdit();
            this.$state.textContent = '';
        };

        this.$run.addEventListener('click', () => this.runSyntax());
        this.$text.addEventListener('input', () => this.markDirty());
        this.$text.addEventListener('keydown', (event) => {
            if (event.keyCode === 13 && (event.ctrlKey || event.metaKey) && event.shiftKey) {
                this.runSyntax();
                event.preventDefault();
            }
            else if (event.keyCode === 9) {   // Tab → 공백 4칸
                let t = this.$text, s = t.selectionStart, e = t.selectionEnd;
                t.value = t.value.substring(0, s) + '    ' + t.value.substring(e);
                t.selectionStart = t.selectionEnd = s + 4;
                event.preventDefault();
            }
            event.stopPropagation();
        });
    },

    update(ui, event) {
        if ( ! this.$text)
            return;
        let id = (event && event.id !== undefined) ? event.id : null;
        if (id === null || this._analysisId !== id) {
            this._analysisId = id;
            this.$text.value = ui.code.value() || '';
            this.$state.textContent = '';
        }
    }
};

module.exports = events;
