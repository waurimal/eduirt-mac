// 인지진단 Q행렬 입력 상자 (textarea). 실행 버튼 또는 Ctrl+Shift+Enter로 code 옵션에 반영한다.
// '파일 불러오기…' 버튼이나 끌어다 놓기로 txt 파일(UTF-8 또는 CP949)을 읽어 바로 실행한다.
const events = {

    editor_creating(ui) {
        let el = ui.syntax.el;
        el.style.display = 'flex';
        el.style.flexDirection = 'column';
        el.insertAdjacentHTML('beforeend', `
            <div class="eduirt-q" style="display:flex;flex-direction:column;gap:6px;width:100%;">
                <div style="font-size:12px;color:#555;line-height:1.5;">
                    Q행렬 — 한 줄에 한 문항, 문항 순서대로 0/1(인지요소 수만큼). 문항 이름을 앞에 붙여도 됨.<br>
                    예) item_01: 1 0 0 0 &nbsp;/&nbsp; 1 1 0 0 &nbsp;/&nbsp; # 주석<br>
                    인지요소 이름(선택): 인지요소: 분수 개념, 통분, 받아내림, 약분<br>
                    부분 점수(0~2점) 문항: 같은 문항 이름으로 단계마다 한 줄(1단계 0→1점, 2단계 1→2점). 한 줄이면 모든 단계에 같은 인지요소
                </div>
                <textarea class="eduirt-q-text" spellcheck="false" wrap="off"
                    style="width:100%;min-height:170px;box-sizing:border-box;padding:6px 8px;
                           font-family:Consolas,'D2Coding',monospace;font-size:13px;line-height:1.45;
                           border:1px solid #b8b8b8;border-radius:2px;resize:vertical;tab-size:4;"></textarea>
                <div style="display:flex;align-items:center;gap:10px;">
                    <button class="eduirt-q-run" type="button"
                        style="padding:3px 14px;border:1px solid #3e6da9;background:#3e6da9;color:#fff;
                               border-radius:2px;cursor:pointer;font-size:12px;">실행</button>
                    <span style="font-size:11px;color:#777;">Ctrl + Shift + Enter</span>
                    <button class="eduirt-q-load" type="button" title="Q행렬 txt 파일을 불러와 바로 실행합니다(상자에 끌어다 놓아도 됨)"
                        style="padding:3px 10px;border:1px solid #9a9a9a;background:#f4f4f4;color:#333;
                               border-radius:2px;cursor:pointer;font-size:12px;">파일 불러오기…</button>
                    <input class="eduirt-q-file" type="file" accept=".txt,.csv,.tsv,text/plain" style="display:none;">
                    <span class="eduirt-q-state" style="font-size:11px;color:#b05a00;"></span>
                </div>
            </div>`);

        this.$text = el.querySelector('.eduirt-q-text');
        this.$run = el.querySelector('.eduirt-q-run');
        this.$state = el.querySelector('.eduirt-q-state');
        this.$load = el.querySelector('.eduirt-q-load');
        this.$file = el.querySelector('.eduirt-q-file');

        // txt 파일 읽기: UTF-8(BOM 포함)을 먼저, 깨지면 한글 Windows 기본(CP949/EUC-KR)으로
        this.readFile = (file) => {
            if ( ! file)
                return;
            let reader = new FileReader();
            reader.onload = () => {
                let buf = new Uint8Array(reader.result), txt;
                try { txt = new TextDecoder('utf-8', { fatal: true }).decode(buf); }
                catch (e) { txt = new TextDecoder('euc-kr').decode(buf); }
                txt = txt.replace(/^\uFEFF/, '').replace(/\r\n?/g, '\n');
                this.$text.value = txt;
                this.runSyntax();
                this.$state.style.color = '#2e6b2e';
                this.$state.textContent = '불러와 실행함: ' + file.name;
            };
            reader.onerror = () => {
                this.$state.style.color = '#b05a00';
                this.$state.textContent = '파일을 읽지 못했습니다: ' + file.name;
            };
            reader.readAsArrayBuffer(file);
        };

        this.markDirty = () => {
            this.$state.style.color = '#b05a00';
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
        this.$load.addEventListener('click', () => { this.$file.value = ''; this.$file.click(); });
        this.$file.addEventListener('change', () => this.readFile(this.$file.files && this.$file.files[0]));
        this.$text.addEventListener('dragover', (event) => { event.preventDefault(); event.stopPropagation(); });
        this.$text.addEventListener('drop', (event) => {
            let f = event.dataTransfer && event.dataTransfer.files && event.dataTransfer.files[0];
            if (f) { event.preventDefault(); event.stopPropagation(); this.readFile(f); }
        });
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
