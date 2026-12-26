// 下拉選單一律浮在整個頁面最上層（不被欄位捲動區裁掉），下方空間不夠就往上開
if (window.Selectize) {
  Selectize.defaults.dropdownParent = 'body';
  var origPos = Selectize.prototype.positionDropdown;
  Selectize.prototype.positionDropdown = function () {
    origPos.apply(this, arguments);
    var $d = this.$dropdown, $c = this.$control, $content = this.$dropdown_content;
    var r = $c[0].getBoundingClientRect(), gap = 8;
    var below = window.innerHeight - r.bottom - gap, above = r.top - gap;
    $content.css('max-height', '');
    var h = $d.outerHeight(true);
    var up = h > below && above > below;
    var room = up ? above : below;
    if (h > room) {
      $content.css('max-height', Math.max(80, room - ($d.outerHeight(true) - $content.outerHeight())) + 'px');
      h = $d.outerHeight(true);
    }
    $d.toggleClass('drop-up', up);
    if (up) $d.css('top', ($c.offset().top - h) + 'px');
  };
  // 欄位捲動時，關掉已開啟的選單（避免選單和欄位錯位）
  document.addEventListener('scroll', function (e) {
    if ($(e.target).closest('.selectize-dropdown').length) return;
    $('.selectized').each(function () { if (this.selectize && this.selectize.isOpen) this.selectize.close(); });
  }, true);
}

// 分析引擎中斷時：顯示說明與「重新啟動」按鈕
$(document).on('shiny:disconnected', function () {
  setTimeout(function () {
    if ($('.conn-lost').length || (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected())) return;
    $('body').append('<div class="conn-lost"><div class="conn-card"><b>分析引擎出了問題</b>' +
      '<p>按「重新啟動」即可繼續使用，並可選擇恢復剛才的資料、設定與報告。若常發生，請把執行紀錄檔傳給開發者：<br><code>%LOCALAPPDATA%\\TuoTuoLaLa\\執行紀錄.log</code></p>' +
      '<button class="btn btn-primary" onclick="location.reload()">重新啟動</button></div></div>');
  }, 4000);
});

// ---------- 程式視窗（exe）：檔案選單、另存新檔、未存檔提醒 ----------
// 視窗 → 網頁：{type:'cmd', cmd:'open'|'save'|'new', path} 轉給 R；{type:'file_saved', path} 顯示存檔完成
// 網頁 → 視窗：R 傳來的 "host" 訊息（state／saved／save_failed）、按鈕與快速鍵 {type:'menu', cmd}
window.hostLog = [];
(function () {
  var host = window.chrome && window.chrome.webview;
  // 用一般瀏覽器開啟（開發測試）時沒有程式視窗：訊息只記錄下來
  if (!host) { if (window.Shiny) Shiny.addCustomMessageHandler('host', function (m) { window.hostLog.push(m); }); return; }
  document.documentElement.classList.add('in-host');
  var ready = false, queue = [];
  function toR(m) {
    if (ready && window.Shiny && Shiny.setInputValue) Shiny.setInputValue('host_cmd', m, {priority: 'event'});
    else queue.push(m);
  }
  $(document).on('shiny:sessioninitialized', function () {
    ready = true;
    setTimeout(function () { queue.splice(0).forEach(toR); host.postMessage({type: 'ready'}); }, 300);
  });
  $(document).on('shiny:disconnected', function () { ready = false; host.postMessage({type: 'disconnected'}); });
  host.addEventListener('message', function (e) {
    var m = e.data || {};
    if (m.type === 'cmd') toR(m);
    else if (m.type === 'file_saved') savedToast(m.path);
  });
  if (window.Shiny) Shiny.addCustomMessageHandler('host', function (m) { host.postMessage(m); });
  // 點到畫面時通知視窗收起開著的「檔案」選單（網頁畫面是另一個視窗元件，選單自己偵測不到）
  document.addEventListener('pointerdown', function () { host.postMessage({type: 'click'}); }, true);
  // 從檔案總管拖進來的檔案：不讓視窗把它當成網頁打開（畫面裡的題目拖拉不受影響）
  ['dragover', 'drop'].forEach(function (ev) {
    window.addEventListener(ev, function (e) {
      var t = e.dataTransfer && e.dataTransfer.types;
      if (t && Array.prototype.indexOf.call(t, 'Files') >= 0) { e.preventDefault(); if (ev === 'dragover') e.dataTransfer.dropEffect = 'none'; }
    });
  });
  $(document).on('click', '.host-btn', function () { host.postMessage({type: 'menu', cmd: this.getAttribute('data-cmd')}); });
  // 快速鍵（視窗的選單沒有接到時的備援）
  document.addEventListener('keydown', function (e) {
    if (!e.ctrlKey || e.altKey) return;
    var k = e.key.toLowerCase(), cmd = null;
    if (k === 's') cmd = e.shiftKey ? 'saveas' : 'save';
    else if (k === 'o' && !e.shiftKey) cmd = 'open';
    else if (k === 'n' && !e.shiftKey) cmd = 'new';
    if (cmd) { e.preventDefault(); host.postMessage({type: 'menu', cmd: cmd}); }
  }, true);
  // 存檔完成：顯示存到哪裡，可直接開啟檔案或所在資料夾
  function savedToast(path) {
    $('.saved-toast').remove();
    var name = path.split('\\').pop();
    var t = $('<div class="saved-toast"><div class="st-text"><b></b><small></small></div>' +
      '<button class="btn btn-xs st-open">開啟檔案</button><button class="btn btn-xs st-folder">開啟資料夾</button>' +
      '<button class="st-x" title="關閉">×</button></div>');
    t.find('b').text('已儲存「' + name + '」'); t.find('small').text(path).attr('title', path);
    t.find('.st-open').on('click', function () { host.postMessage({type: 'reveal', how: 'open', path: path}); t.remove(); });
    t.find('.st-folder').on('click', function () { host.postMessage({type: 'reveal', how: 'folder', path: path}); t.remove(); });
    t.find('.st-x').on('click', function () { t.remove(); });
    $('body').append(t);
    setTimeout(function () { t.fadeOut(300, function () { t.remove(); }); }, 12000);
  }
})();
$(document).on('shiny:connected', function () { $('.conn-lost').remove(); });

// ---------- 清理模式 ----------
$(document).on('click', '.mode-btn', function () {
  var m = this.getAttribute('data-mode');
  $('.mode-btn').removeClass('on'); $(this).addClass('on');
  $('body').toggleClass('mode-clean', m === 'clean');
  $('.ml-menu').remove();
  if (window.Shiny) Shiny.setInputValue('mode', m);
  // 原本隱藏的區塊變成可見：通知 Shiny 重新判斷哪些輸出要更新
  $(m === 'clean' ? '.clean-view' : '.cols').trigger('shown');
  $(m === 'clean' ? '.cols' : '.clean-view').trigger('hidden');
});
// 清理模式中欄：直接修改變項名稱與數值標籤（按 Enter 或點別處儲存）
$(document).on('change', '.cl-varlab', function () {
  if (window.Shiny) Shiny.setInputValue('cl_varlab', {v: this.getAttribute('data-v'), lab: this.value}, {priority: 'event'});
});
$(document).on('change', '.cl-lab', function () {
  if (window.Shiny) Shiny.setInputValue('cl_vlab', {v: this.getAttribute('data-v'), val: this.getAttribute('data-val'), lab: this.value}, {priority: 'event'});
});
$(document).on('keydown', '.cl-varlab, .cl-lab', function (e) { if (e.key === 'Enter') this.blur(); });

// 變項重新命名（改代號）：中欄標題的名稱框，或在左欄雙擊變項
$(document).on('change', '.cl-vcode', function () {
  if (window.Shiny) Shiny.setInputValue('cl_rename', {old: this.getAttribute('data-v'), new: this.value}, {priority: 'event'});
});
$(document).on('keydown', '.cl-vcode', function (e) {
  if (e.key === 'Enter') this.blur();
  if (e.key === 'Escape') { this.value = this.getAttribute('data-v'); this.blur(); }
});
$(document).on('dblclick', '#cl_vars .cl-var:not(.gone)', function (e) {
  if ($(e.target).closest('.vt-click, .cl-del, input').length) return;
  var row = this, v = row.getAttribute('data-v'), nm = $(row).find('.cl-name');
  if (!nm.length || $(row).find('.cl-rn').length) return;
  var box = $('<input type="text" class="cl-rn">').val(v).attr('title', '輸入新的變項名稱，按 Enter 儲存、Esc 取消');
  nm.hide().after(box); box.focus().select();
  var done = false;
  function finish(save) {
    if (done) return; done = true;
    var nv = $.trim(box.val()); box.remove(); nm.show();
    if (save && nv && nv !== v && window.Shiny) Shiny.setInputValue('cl_rename', {old: v, new: nv}, {priority: 'event'});
  }
  box.on('keydown', function (ev) { ev.stopPropagation(); if (ev.key === 'Enter') finish(true); if (ev.key === 'Escape') finish(false); });
  box.on('blur', function () { finish(true); });
  box.on('mousedown click dblclick', function (ev) { ev.stopPropagation(); });
});
if (window.Shiny) Shiny.addCustomMessageHandler('cl_rename_fail', function (m) {
  $('.cl-vcode').filter(function () { return this.getAttribute('data-v') === m.old; }).val(m.old);
});

// 清理模式左欄：拖曳排序、刪除、還原
function initClSort() {
  var el = document.getElementById('cl_vars_list');
  if (!el || el._srt || !window.Sortable) return;
  el._srt = Sortable.create(el, {
    animation: 150, draggable: '.cl-var', filter: '.cl-del, .vt-click, .cl-rn', preventOnFilter: false,
    onEnd: function (evt) {
      if (evt.oldIndex === evt.newIndex) return;
      var o = $(el).children('.cl-var').map(function () { return this.getAttribute('data-v'); }).get();
      if (window.Shiny) Shiny.setInputValue('cl_order', o, {priority: 'event'});
    }
  });
}
$(document).on('shiny:value', function (e) { if (e.name === 'cl_vars') setTimeout(initClSort, 50); });
$(document).on('shiny:idle', function () { setTimeout(initClSort, 0); });
$(document).on('click', '.cl-del', function (e) {
  e.stopPropagation();
  if (window.Shiny) Shiny.setInputValue('cl_drop', {v: this.getAttribute('data-v')}, {priority: 'event'});
});
$(document).on('click', '.cl-restore', function (e) {
  e.stopPropagation();
  if (window.Shiny) Shiny.setInputValue('cl_restore', {v: this.getAttribute('data-v')}, {priority: 'event'});
});
$(document).on('click', '.cl-var', function (e) {
  if ($(e.target).closest('.vt-click, .cl-del, .cl-restore').length || this.classList.contains('gone')) return;
  $('.cl-var').removeClass('on'); $(this).addClass('on');
  if (window.Shiny) Shiny.setInputValue('cl_pick', this.getAttribute('data-v'), {priority: 'event'});
});
$(document).on('click', '.cl-act', function () {
  var vals = $('.cl-mis:checked').map(function () { return this.value; }).get();
  if (window.Shiny) Shiny.setInputValue('cl_act', {act: this.getAttribute('data-act'), v: this.getAttribute('data-v'), vals: vals}, {priority: 'event'});
});
$(document).on('click', '.cl-sbtn', function () {
  if (window.Shiny) Shiny.setInputValue('cl_step', {id: this.getAttribute('data-id'), act: this.getAttribute('data-act')}, {priority: 'event'});
});

// 在左邊清單雙擊題目：修改表格中的名稱
$(document).on('dblclick', '.src-list .rank-list-item', function () {
  if (window.Shiny) Shiny.setInputValue('rename_req', this.getAttribute('data-rank-id'), {priority: 'event'});
});

// 點題目前面的尺度標籤：跳出小選單切換 連續／順序／類別
$(document).on('mousedown pointerdown touchstart', '.vt-click', function (e) { e.stopPropagation(); });
$(document).on('click', '.vt-click', function (e) {
  e.preventDefault(); e.stopPropagation();
  $('.ml-menu').remove();
  var v = this.getAttribute('data-v'), cur = this.className.match(/vt-(c|o|k)\b/);
  cur = cur ? {c: 'cont', o: 'ord', k: 'cat'}[cur[1]] : '';
  var opts = [['cont', 'c', '連', '連續', '可計算平均數，例如年齡、所得、合併量表'],
              ['ord', 'o', '順', '順序', '有高低順序的選項，例如同意程度、教育程度'],
              ['cat', 'k', '類', '類別', '沒有順序的分類，例如性別、居住地區']];
  var m = $('<div class="ml-menu"><div class="ml-head">尺度</div></div>');
  opts.forEach(function (o) {
    var row = $('<div class="ml-opt' + (o[0] === cur ? ' on' : '') + '"><span class="vt vt-' + o[1] + '">' + o[2] + '</span>' +
                '<div><b>' + o[3] + '</b><small>' + o[4] + '</small></div></div>');
    row.on('click', function (ev) {
      ev.stopPropagation(); m.remove();
      if (window.Shiny && o[0] !== cur) Shiny.setInputValue('set_mlevel', {v: v, ml: o[0]}, {priority: 'event'});
    });
    m.append(row);
  });
  var r = this.getBoundingClientRect();
  m.css({left: Math.min(r.left, window.innerWidth - 270) + 'px', top: Math.min(r.bottom + 4, window.innerHeight - 190) + 'px'});
  $('body').append(m);
});
$(document).on('click', function () { $('.ml-menu').remove(); });
$(document).on('keydown', function (e) { if (e.key === 'Escape') $('.ml-menu').remove(); });

// ---------- 合併變項盒子 ----------
function sendRankList(list) {
  var ids = $.map(list.children, function (c) { return c.getAttribute('data-rank-id') || c.innerText; });
  if (window.Shiny) Shiny.setInputValue(list.id + ':sortablejs.rank_list', ids);
}
function sameId(id) { return function () { return this.getAttribute('data-rank-id') === id; }; }
// 題目放進盒子時：合併變項不能再放進盒子；同一盒子不重複；一題只屬於一個盒子（從其他盒子移出）
window.compOnAdd = function (evt) {
  var item = evt.item, list = evt.to, id = item.getAttribute('data-rank-id');
  if (item.querySelector('.vt-m') || $(list).children().not(item).filter(sameId(id)).length) {
    item.remove(); sendRankList(list); return;
  }
  $('.cbox-list .rank-list').not(list).each(function () {
    var dup = $(this).children().filter(sameId(id));
    if (dup.length) { dup.remove(); sendRankList(this); }
  });
};
// 改名：按 Enter 或點到別處時送出（拖曳用的「合」標籤也換成新名稱）
$(document).on('change', '.comp-name', function () {
  var nm = this.value.trim();
  if (nm) $(this).closest('.comp-head').find('.cgrab-list .rank-list-item').attr('data-rank-id', nm).find('.cg-name').text(nm);
  if (window.Shiny) Shiny.setInputValue('box_name', {id: this.getAttribute('data-box'), name: this.value}, {priority: 'event'});
});
$(document).on('keydown', '.comp-name', function (e) { if (e.key === 'Enter') this.blur(); });
// 每個盒子底下的題數、α 或提醒
var compStatus = [];
function applyCompStatus() {
  compStatus.forEach(function (s) {
    var el = document.getElementById('cstat_' + s.id);
    if (el) { el.innerHTML = s.html; $(el).closest('.comp-card').toggleClass('incomplete', !s.ok); }
  });
}
if (window.Shiny) Shiny.addCustomMessageHandler('comp_status', function (msg) { compStatus = msg || []; applyCompStatus(); });
$(document).on('shiny:value', function (e) { if (e.name === 'comp_boxes') setTimeout(applyCompStatus, 50); });
$(document).on('shiny:idle', function () { setTimeout(applyCompStatus, 0); });

// 在格子裡雙擊項目即可移除
$(document).on('dblclick', '.role-box .rank-list-item, .comp-box .rank-list-item', function () {
  var list = this.parentElement;
  $(this).remove();
  sendRankList(list);
});

// 復原／重做（Ctrl+Z、Ctrl+Y、Ctrl+Shift+Z）：在文字框裡打字時保留原本的文字復原
document.addEventListener('keydown', function (e) {
  if (!e.ctrlKey || e.altKey) return;
  var k = (e.key || '').toLowerCase();
  if (k !== 'z' && k !== 'y') return;
  if ($(e.target).is('input, textarea, select, [contenteditable]')) return;
  e.preventDefault();
  if (window.Shiny) Shiny.setInputValue((k === 'y' || e.shiftKey) ? 'redo' : 'undo', Date.now(), {priority: 'event'});
}, true);