open Std

(** Embedded dashboard page (HTML/JS, no logic). *)

let index_html =
  {|<!DOCTYPE html>
<html lang="zh-CN">
<head>
<meta charset="UTF-8" />
<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover" />
<title>Oasis Console</title>
<style>
:root{
  --bg:#0a0c10;--panel:#0f1217;--panel2:#13171e;--line:#1e232c;--line2:#2a303b;
  --text:#d6dbe3;--muted:#7a8391;--dim:#525a66;--accent:#5b8cff;--accent2:#7aa2ff;
  --ok:#3fb950;--warn:#d29922;--err:#f85149;--violet:#a371f7;--cyan:#39c5cf;
  --mono:"SF Mono",ui-monospace,Menlo,Consolas,monospace;
}
*{box-sizing:border-box}
html,body{height:100%}
body{margin:0;background:var(--bg);color:var(--text);font:13px/1.5 -apple-system,BlinkMacSystemFont,"PingFang SC","Segoe UI",sans-serif;display:flex;flex-direction:column;overflow:hidden}
button,select,textarea,input{font:inherit;color:inherit}
.mono{font-family:var(--mono)}
.muted{color:var(--muted)}
.dim{color:var(--dim)}

/* top bar */
.top{display:flex;align-items:center;gap:18px;height:44px;padding:0 16px;border-bottom:1px solid var(--line);background:var(--panel);flex:none}
.brand{display:flex;align-items:center;gap:8px;font-weight:600;letter-spacing:.2px}
.brand i{width:10px;height:10px;border-radius:2px;background:linear-gradient(135deg,var(--accent),var(--cyan));display:inline-block}
.tabs{display:flex;gap:2px}
.tab{padding:5px 11px;border-radius:5px;color:var(--muted);cursor:pointer;border:0;background:none}
.tab:hover{color:var(--text);background:var(--panel2)}
.tab.on{color:var(--text);background:var(--line)}
.health{margin-left:auto;display:flex;gap:14px;align-items:center;font-size:12px;color:var(--muted)}
.health b{color:var(--text);font-weight:600}
.dot{width:7px;height:7px;border-radius:50%;display:inline-block;background:var(--dim);vertical-align:middle;margin-right:5px}
.dot.ok{background:var(--ok)}.dot.warn{background:var(--warn)}.dot.err{background:var(--err)}
.dot.live{background:var(--ok);box-shadow:0 0 0 3px rgba(63,185,80,.15)}

/* command bar */
.cmd{flex:none;border-bottom:1px solid var(--line);background:var(--panel);padding:10px 16px;display:flex;gap:12px;align-items:flex-start}
.cmd textarea{flex:1;min-height:38px;max-height:180px;resize:vertical;background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:9px 11px;outline:none;line-height:1.45}
.cmd textarea:focus{border-color:var(--accent)}
.opts{display:flex;gap:8px;align-items:center;flex-wrap:wrap}
.seg{display:flex;border:1px solid var(--line2);border-radius:6px;overflow:hidden}
.seg button{background:none;border:0;padding:6px 10px;color:var(--muted);cursor:pointer;border-right:1px solid var(--line2)}
.seg button:last-child{border-right:0}
.seg button.on{background:var(--line);color:var(--text)}
select{background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:6px 8px;outline:none}
#workdir,#repo{background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:6px 8px;outline:none;min-width:180px;max-width:280px;font-family:var(--mono);font-size:12px}
#workdir:focus,#repo:focus{border-color:var(--accent)}
.run{background:var(--accent);border:0;color:#fff;border-radius:6px;padding:7px 14px;font-weight:600;cursor:pointer;white-space:nowrap}
.run:hover{background:var(--accent2)}
.run:disabled{opacity:.5;cursor:default}
kbd{font-family:var(--mono);font-size:10.5px;color:var(--muted);border:1px solid var(--line2);border-bottom-width:2px;border-radius:4px;padding:0 4px;margin-left:6px}

/* workspace */
.work{--lw:320px;--rw:340px;flex:1;display:grid;grid-template-columns:var(--lw) minmax(0,1fr) var(--rw);min-height:0}
.work > .col.list{grid-column:1;position:relative}
.work > #detail{grid-column:2}
.work > .col.rail{grid-column:3}
.work.list-off{grid-template-columns:0 minmax(0,1fr) var(--rw)}
.work.list-off > .col.list{display:none}
.work.list-off.rail-off{grid-template-columns:0 minmax(0,1fr) 0}
.lresize{position:absolute;top:0;bottom:0;right:-3px;width:6px;cursor:col-resize;z-index:3}
.lresize:hover,.lresize.drag{background:var(--accent);opacity:.45}
body.resizing{cursor:col-resize;user-select:none}
.msel{position:relative}
.msel > button{background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:6px 10px;color:var(--text);cursor:pointer;font:inherit}
.pop{display:none;position:absolute;top:calc(100% + 4px);left:0;z-index:20;background:var(--panel2);border:1px solid var(--line2);border-radius:6px;padding:4px 0;min-width:280px;max-height:320px;overflow:auto;box-shadow:0 8px 24px rgba(0,0,0,.45)}
.pop.on{display:block}
.pop label{display:flex;gap:8px;align-items:center;padding:5px 10px;cursor:pointer;font-size:12px}
.pop label:hover{background:var(--line)}
.pop label.off{opacity:.45}
.col{display:flex;flex-direction:column;min-height:0;border-right:1px solid var(--line)}
.col:last-child{border-right:0}
.work.rail-off{grid-template-columns:var(--lw) minmax(0,1fr) 0}
.work.rail-off > .col.rail{display:none}
.railbtn{background:none;border:1px solid var(--line2);border-radius:5px;color:var(--muted);cursor:pointer;padding:2px 8px;font-size:12px}
.railbtn:hover{color:var(--text);border-color:var(--accent)}
.railbtn.on{color:var(--text);background:var(--line)}
#h-alerts{cursor:pointer}
.colhead{flex:none;display:flex;align-items:center;gap:8px;height:38px;padding:0 14px;border-bottom:1px solid var(--line);font-size:11.5px;text-transform:uppercase;letter-spacing:.6px;color:var(--muted);font-weight:600}
.colhead .r{margin-left:auto;text-transform:none;letter-spacing:0;font-weight:400}
.scroll{flex:1;overflow-y:auto;min-height:0}
.scroll::-webkit-scrollbar{width:8px}.scroll::-webkit-scrollbar-thumb{background:var(--line2);border-radius:4px}

/* task list */
.filters{display:flex;gap:2px}
.filters button{background:none;border:0;color:var(--dim);cursor:pointer;padding:2px 6px;border-radius:4px;font-size:11.5px}
.filters button.on{color:var(--text);background:var(--line)}
.task{padding:9px 14px;border-bottom:1px solid var(--line);cursor:pointer;display:grid;grid-template-columns:16px 1fr;gap:4px 8px}
.task:hover{background:var(--panel2)}
.task.sel{background:#151b26;box-shadow:inset 2px 0 0 var(--accent)}
.task .t{display:flex;align-items:center;gap:6px;min-width:0}
.task .tt{flex:1;min-width:0;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.task .xdel{flex:none;display:none;background:none;border:0;color:var(--dim);cursor:pointer;font-size:15px;line-height:16px;padding:0 3px;border-radius:4px}
.task:hover .xdel,.task.sel .xdel{display:block}
.task .xdel:hover{color:var(--err);background:rgba(248,81,73,.12)}
.task .m{grid-column:2;font-size:11.5px;color:var(--muted);display:flex;gap:8px;white-space:nowrap;overflow:hidden}
.st{font-family:var(--mono);font-size:12px;line-height:20px;text-align:center}
.st.ok{color:var(--ok)}.st.failed{color:var(--err)}.st.running{color:var(--accent)}.st.cancelled{color:var(--muted)}.st.interrupted{color:var(--warn,#d29922)}
.spin{display:inline-block;width:10px;height:10px;border:1.5px solid var(--accent);border-right-color:transparent;border-radius:50%;animation:sp .8s linear infinite;vertical-align:-1px}
@keyframes sp{to{transform:rotate(360deg)}}
.tag{font-size:10.5px;padding:0 5px;border-radius:3px;border:1px solid var(--line2);color:var(--muted);line-height:16px}
.tag.agent{color:var(--violet);border-color:rgba(163,113,247,.35)}
.tag.chat{color:var(--cyan);border-color:rgba(57,197,207,.35)}
.empty{padding:40px 20px;text-align:center;color:var(--dim)}

/* detail */
.dhead{flex:none;padding:14px 18px 12px;border-bottom:1px solid var(--line)}
.dtitle{font-size:15px;font-weight:600;line-height:1.4;display:-webkit-box;-webkit-line-clamp:2;-webkit-box-orient:vertical;overflow:hidden}
.chips{display:flex;flex-wrap:wrap;gap:6px 14px;margin-top:8px;font-size:12px;color:var(--muted)}
.chips b{color:var(--text);font-weight:500}
.rate{display:inline-flex;gap:4px;align-items:center}
.rate button{background:none;border:1px solid var(--line);border-radius:4px;color:var(--muted);padding:0 7px;line-height:20px;cursor:pointer;font-size:12px}
.rate button:hover{border-color:var(--muted);color:var(--text)}
.rate button.on{border-color:var(--accent);color:var(--text);background:rgba(88,166,255,.12)}
.pill{font-size:11px;font-weight:600;padding:1px 7px;border-radius:10px}
.pill.ok{background:rgba(63,185,80,.14);color:var(--ok)}
.pill.failed{background:rgba(248,81,73,.14);color:var(--err)}
.pill.cancelled{background:rgba(139,148,158,.14);color:var(--muted)}
.pill.interrupted{background:rgba(210,153,34,.14);color:var(--warn,#d29922)}
.delbtn{background:none;border:1px solid var(--line);border-radius:4px;color:var(--muted);padding:0 8px;line-height:20px;cursor:pointer;font-size:12px;margin-left:auto}
.delbtn:hover{border-color:rgba(248,81,73,.5);color:var(--err)}
.stopbtn{background:none;border:1px solid rgba(248,81,73,.5);border-radius:4px;color:var(--err);padding:0 8px;line-height:20px;cursor:pointer;font-size:12px}
.stopbtn:hover{background:rgba(248,81,73,.12)}
.pill.running{background:rgba(91,140,255,.15);color:var(--accent2)}
.stag{font-size:10px;font-weight:600;padding:0 5px;border-radius:8px}
.stag.err{color:var(--err);background:rgba(248,81,73,.14)}
.stag.warn{color:var(--warn);background:rgba(210,153,34,.14)}
.railbtn.bad{color:var(--err);border-color:rgba(248,81,73,.55)}
.route{margin-top:10px;padding:8px 10px;border:1px solid var(--line);border-radius:6px;background:var(--panel);font-size:12.5px;display:flex;gap:8px}
.route .k{color:var(--muted);flex:none}
.route .k.tog{cursor:pointer;user-select:none}
.route .k.tog:hover{color:var(--text)}
.route.fold{padding:5px 10px}
.route.fold .rs{white-space:nowrap;overflow:hidden;text-overflow:ellipsis;color:var(--dim)}
.route.fold details{display:none}
.route details{margin-top:6px}
.route summary{cursor:pointer;color:var(--dim);font-size:11.5px}
.ctable{width:100%;border-collapse:collapse;margin-top:6px;font-size:12px}
.ctable td{padding:3px 6px;border-top:1px solid var(--line)}
.bar{height:4px;background:var(--line);border-radius:2px;overflow:hidden;width:90px}
.bar i{display:block;height:100%;background:var(--accent)}
.dtabs{flex:none;display:flex;gap:2px;padding:0 14px;border-bottom:1px solid var(--line);height:36px;align-items:flex-end}
.dtab{background:none;border:0;padding:7px 10px;color:var(--muted);cursor:pointer;border-bottom:2px solid transparent}
.dtab.on{color:var(--text);border-bottom-color:var(--accent)}
.st.waiting_input,.st.queued,.st.waiting_approval{color:var(--warn,#d29922)}
.st.done{color:var(--ok)}
.pill.waiting_input,.pill.waiting_approval{background:rgba(210,153,34,.16);color:var(--warn,#d29922)}
.pill.queued{background:rgba(139,148,158,.14);color:var(--muted)}
.pill.done{background:rgba(63,185,80,.14);color:var(--ok)}
.needs{margin:8px;border:1px solid rgba(210,153,34,.45);border-radius:8px;background:rgba(210,153,34,.06);overflow:hidden}
.needs .nh{display:flex;align-items:center;gap:8px;padding:7px 10px;border-bottom:1px solid rgba(210,153,34,.25);font-size:11.5px;color:var(--warn,#d29922)}
.needs .nc{padding:8px 10px;border-top:1px solid rgba(210,153,34,.18);cursor:pointer}
.needs .nc:hover{background:rgba(210,153,34,.09)}
.needs .nq{font-size:12.5px;line-height:1.45;margin:3px 0 5px;color:var(--text)}
.needs .nm{font-size:11px;color:var(--dim)}
.gatebox{margin:10px 14px 0;border:1px solid rgba(210,153,34,.45);border-radius:8px;background:rgba(210,153,34,.07);padding:10px 12px}
.gatebox .gh{font-size:11.5px;color:var(--warn,#d29922);margin-bottom:5px}
.gatebox .gq{font-size:13px;line-height:1.5;color:var(--text);margin-bottom:8px}
.gatebox textarea{width:100%;box-sizing:border-box;background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:7px 9px;outline:none;line-height:1.45;resize:vertical;min-height:58px}
.gatebox textarea:focus{border-color:var(--accent)}
.gateopts{display:flex;flex-wrap:wrap;gap:5px;margin-bottom:7px}
.gateopts button{background:var(--panel2);border:1px solid var(--line2);border-radius:12px;color:var(--text);padding:2px 9px;cursor:pointer;font-size:11.5px}
.gateopts button:hover{border-color:var(--accent)}
.gatebox .gbar{display:flex;gap:7px;margin-top:7px;align-items:center}
.gatebox .gpre{margin:0;padding:7px 9px;background:var(--bg);border:1px solid var(--line);border-radius:6px;white-space:pre-wrap;word-break:break-all;font-size:11.5px;line-height:1.5;color:var(--text);max-height:220px;overflow:auto}
.qlist{margin:8px 14px 0;font-size:11.5px;color:var(--dim)}
.qlist .qi{display:flex;gap:7px;align-items:center;padding:3px 0;border-top:1px solid var(--line)}
.qlist .qi .qt{flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;color:var(--muted)}
.qlist .qi button{background:none;border:0;color:var(--dim);cursor:pointer}

/* conversation */
#detail .dbody{flex:1;display:flex;flex-direction:column;min-height:0}
.follow{flex:none;border-top:1px solid var(--line);background:var(--panel);padding:10px 14px;display:none;gap:10px;align-items:flex-end}
.follow.on{display:flex}
.follow textarea{flex:1;min-height:40px;max-height:200px;resize:vertical;background:var(--bg);border:1px solid var(--line2);border-radius:6px;padding:8px 10px;outline:none;line-height:1.45}
.follow textarea:focus{border-color:var(--accent)}
.follow .fh{font-size:11.5px;color:var(--dim);margin-bottom:5px}
.follow .fw{flex:1;display:flex;flex-direction:column;min-width:0}
.turns{display:flex;flex-wrap:wrap;gap:4px;margin-top:9px;align-items:center;font-size:11.5px;color:var(--dim)}
.turns button{background:none;border:1px solid var(--line);border-radius:4px;color:var(--muted);padding:0 7px;line-height:19px;cursor:pointer;font-size:11.5px;font-family:var(--mono)}
.turns button.on{border-color:var(--accent);color:var(--text);background:rgba(88,166,255,.12)}
.turns button.failed{border-color:rgba(248,81,73,.5)}
.turns button.running{border-color:rgba(91,140,255,.6)}
.nturn{font-size:10.5px;color:var(--accent2);border:1px solid rgba(91,140,255,.35);border-radius:3px;padding:0 4px;line-height:16px}
.files .dir{display:flex;gap:8px;align-items:center;padding:10px 20px;border-bottom:1px solid var(--line);font-size:12px;color:var(--muted)}
.files .dir .mono{color:var(--text);overflow:hidden;text-overflow:ellipsis;white-space:nowrap;min-width:0}
.files .f{display:flex;gap:12px;align-items:center;padding:6px 20px;font-size:12.5px;cursor:pointer;border-bottom:1px solid var(--line)}
.files .f:hover,.files .f.on{background:var(--panel2)}
.files .f .p{font-family:var(--mono);flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
.files .f .z{color:var(--muted);font-size:11.5px;flex:none}
.fview{padding:12px 20px}
.fview .h{display:flex;gap:10px;align-items:center;font-size:12px;color:var(--muted);margin-bottom:8px}
.fview pre{background:var(--panel);border:1px solid var(--line);border-radius:6px;padding:10px;font-family:var(--mono);font-size:12px;white-space:pre-wrap;word-break:break-word;line-height:1.5;margin:0}
/* changes + line review */
.diffwrap{padding:0 0 16px}
.diffhead{display:flex;gap:10px;flex-wrap:wrap;align-items:center;padding:10px 20px;border-bottom:1px solid var(--line);font-size:12px;color:var(--muted)}
.diffhead .mono{color:var(--text);overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-width:100%}
.diffbar{display:flex;gap:8px;align-items:center;padding:8px 20px;border-bottom:1px solid var(--line);background:var(--panel);position:sticky;top:0;z-index:2}
.diff{font-family:var(--mono);font-size:12px;line-height:1.55;overflow:auto;border-bottom:1px solid var(--line)}
.diff .fl{padding:7px 20px;background:var(--panel2);border-top:1px solid var(--line);border-bottom:1px solid var(--line);color:var(--text);font-weight:600}
.diff .dl{display:grid;grid-template-columns:44px 44px minmax(0,1fr) 24px;min-height:20px}
.diff .dl.add{background:rgba(63,185,80,.10)}
.diff .dl.del{background:rgba(248,81,73,.10)}
.diff .dl.hunk{background:rgba(56,139,253,.10);color:var(--accent)}
.diff .ln{color:var(--dim);text-align:right;padding:0 6px;user-select:none;font-size:11px}
.diff .tx{white-space:pre-wrap;word-break:break-word;padding:0 8px}
.diff .plusln{opacity:0;border:0;background:none;color:var(--accent);cursor:pointer;font-size:15px;line-height:1;padding:0}
.diff .dl:hover .plusln{opacity:1}
.diff .rc{margin:2px 20px 2px 96px;padding:5px 8px;border-left:2px solid var(--accent);background:var(--panel2);font-size:12px;color:var(--muted)}
.diff .rc b{color:var(--text);font-weight:600}
.diff .rc .resolved{color:var(--dim);text-decoration:line-through}
.diff .rc button{border:0;background:none;color:var(--accent);cursor:pointer;font-size:11px;padding:0 4px}
.diff .pending{border-left-color:var(--warn)}
.diff .trunc{padding:8px 20px;color:var(--warn);font-size:12px}
.diff .untracked{padding:10px 20px;border-top:1px solid var(--line);font-size:12px}
.diff .untracked .mono{color:var(--text)}
.raceans{padding:10px 20px;border-bottom:1px solid var(--line)}
.raceans .h{font-size:12px;color:var(--muted);margin-bottom:6px;display:flex;gap:10px;align-items:center}
.raceans pre{white-space:pre-wrap;word-break:break-word;font-family:var(--mono);font-size:12px;line-height:1.55;max-height:320px;overflow:auto;margin:0}
.racewarn{padding:8px 20px;border-bottom:1px solid var(--line);font-size:12px;color:var(--warn)}
.racemeta{padding:8px 20px;border-bottom:1px solid var(--line);font-size:12px;color:var(--muted);display:flex;gap:14px;flex-wrap:wrap}
.racemeta .mono{color:var(--text)}
.repo{padding:12px 20px;font-size:12px;line-height:1.7}
.repo .row{display:flex;gap:10px;align-items:baseline;flex-wrap:wrap;margin:3px 0}
.repo .k{color:var(--dim);min-width:84px}
.repo pre{white-space:pre-wrap;word-break:break-word;font-family:var(--mono);font-size:11px;line-height:1.5;background:var(--panel2);border:1px solid var(--line);border-radius:5px;padding:8px;margin:6px 0;max-height:320px;overflow:auto}
.repo .warn{color:var(--warn)}
.repo .ok{color:var(--ok)}
.turnblk{border-bottom:1px solid var(--line);padding:14px 20px}
.turnblk .meta{font-size:12px;color:var(--muted);display:flex;gap:10px;align-items:center}
.turnblk .q{background:var(--panel);border:1px solid var(--line);border-left:3px solid var(--accent);border-radius:6px;padding:8px 11px;white-space:pre-wrap;word-break:break-word;margin:8px 0 10px;font-size:13px}
.turnblk .a{white-space:pre-wrap;word-break:break-word;line-height:1.65;font-size:13.5px}
.turnblk .a pre{background:var(--panel);border:1px solid var(--line);border-radius:6px;padding:10px;font-family:var(--mono);font-size:12px;white-space:pre-wrap;line-height:1.5}
.turnblk .a code{font-family:var(--mono);font-size:12px;background:var(--panel2);padding:0 4px;border-radius:3px}

/* timeline */
.tl{padding:10px 18px 30px}
.ev{display:grid;grid-template-columns:62px 18px 1fr;gap:0 8px;padding:4px 0;align-items:start}
.ev .ts{font-family:var(--mono);font-size:11px;color:var(--dim);text-align:right;line-height:20px}
.ev .ic{font-family:var(--mono);font-size:12px;line-height:20px;text-align:center;color:var(--muted)}
.ev .bd{min-width:0;line-height:20px}
.ev.route .ic{color:var(--accent)}
.ev.att .ic{color:var(--accent2)}
.ev.ok .ic{color:var(--ok)}
.ev.bad .ic,.ev.bad .bd>.hl{color:var(--err)}
.ev.ho .ic,.ev.ho .bd{color:var(--warn)}
.ev.think .bd{color:var(--muted);font-style:italic}
.lbl{font-size:10.5px;text-transform:uppercase;letter-spacing:.5px;color:var(--dim);margin-right:6px;font-style:normal}
.clamp{display:-webkit-box;-webkit-line-clamp:3;-webkit-box-orient:vertical;overflow:hidden;white-space:pre-wrap;word-break:break-word}
.clamp.open{display:block}
.more{color:var(--accent);cursor:pointer;font-size:11.5px;font-style:normal}
.tool{border:1px solid var(--line);border-radius:6px;background:var(--panel);overflow:hidden}
.tool .h{display:flex;gap:8px;align-items:center;padding:4px 9px;cursor:pointer}
.tool .n{font-family:var(--mono);font-size:12px;color:var(--cyan);flex:none}
.tool .in{font-family:var(--mono);font-size:12px;color:var(--text);white-space:nowrap;overflow:hidden;text-overflow:ellipsis;flex:1}
.tool .s{flex:none;font-family:var(--mono);font-size:11.5px}
.tool .out{display:none;border-top:1px solid var(--line);background:var(--bg);margin:0;padding:7px 10px;font-family:var(--mono);font-size:11.5px;color:var(--muted);white-space:pre-wrap;word-break:break-word;max-height:260px;overflow:auto}
.tool.open .out{display:block}
.err-raw{font-family:var(--mono);font-size:11px;color:var(--dim);word-break:break-all}
.ansbar{position:sticky;top:0;z-index:2;display:flex;justify-content:flex-end;gap:8px;padding:8px 14px;background:var(--bg);border-bottom:1px solid var(--line)}
.answer{padding:16px 20px 40px;white-space:pre-wrap;word-break:break-word;line-height:1.65;font-size:13.5px}
.answer pre{background:var(--panel);border:1px solid var(--line);border-radius:6px;padding:10px;font-family:var(--mono);font-size:12px;white-space:pre-wrap;line-height:1.5}
.answer code{font-family:var(--mono);font-size:12px;background:var(--panel2);padding:0 4px;border-radius:3px}

/* right rail */
.alert{margin:10px 12px 0;border:1px solid var(--line);border-left:3px solid var(--warn);border-radius:6px;background:var(--panel);padding:9px 11px}
.alert.error{border-left-color:var(--err)}
.alert .at{display:flex;gap:6px;align-items:baseline}
.alert .at b{font-weight:600}
.alert .tg{font-family:var(--mono);font-size:11px;color:var(--muted);margin-left:auto}
.alert .dt{color:var(--muted);font-size:12px;margin-top:3px}
.fix{margin-top:7px;display:flex;align-items:stretch;border:1px solid var(--line2);border-radius:5px;overflow:hidden}
.fix code{flex:1;font-family:var(--mono);font-size:11.5px;padding:5px 8px;background:var(--bg);white-space:pre-wrap;word-break:break-all}
.fix button{flex:none;background:var(--panel2);border:0;border-left:1px solid var(--line2);color:var(--muted);cursor:pointer;padding:0 9px;font-size:11.5px}
.fix button:hover{color:var(--text)}
.allok{margin:12px;padding:12px;border:1px dashed var(--line2);border-radius:6px;color:var(--muted);font-size:12px}
.res{width:100%;border-collapse:collapse;font-size:12px}
.res td{padding:5px 8px;border-bottom:1px solid var(--line);white-space:nowrap}
.res td.n{max-width:130px;overflow:hidden;text-overflow:ellipsis}
.res tr.sec td{color:var(--dim);font-size:10.5px;text-transform:uppercase;letter-spacing:.6px;padding-top:12px;border-bottom:0}
.num{font-family:var(--mono);text-align:right;color:var(--muted)}

/* diagnostics */
.diag{flex:1;overflow-y:auto;padding:16px;display:none}
.diag.on{display:block}
.grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(380px,1fr));gap:12px;margin-bottom:12px}
.card{background:var(--panel);border:1px solid var(--line);border-radius:8px;padding:12px}
.card h3{margin:0 0 8px;font-size:11.5px;text-transform:uppercase;letter-spacing:.6px;color:var(--muted);display:flex;align-items:center}
.card h3 span{margin-left:auto;text-transform:none;letter-spacing:0;font-weight:400}
.dt-table{width:100%;border-collapse:collapse;font-size:12px}
.dt-table th,.dt-table td{text-align:left;padding:5px 6px;border-bottom:1px solid var(--line);vertical-align:top}
.dt-table th{color:var(--dim);font-weight:500}
#log{height:260px;overflow-y:auto;font-family:var(--mono);font-size:11.5px;line-height:1.6}
.handoff{color:var(--warn)}
.sbtn{background:var(--panel2);border:1px solid var(--line2);border-radius:5px;padding:3px 9px;cursor:pointer;font-size:12px}
.sbtn:hover{border-color:var(--accent)}
.diag input{background:var(--bg);border:1px solid var(--line2);border-radius:5px;padding:5px 8px}

@keyframes node-pop { from { transform: scale(0); opacity: 0; } to { transform: scale(1); opacity: 1; } }
@keyframes node-pulse { 0% { r: 12; } 50% { r: 19; } 100% { r: 12; } }
@keyframes node-fail { 0%,100% { transform: translateX(0); } 25% { transform: translateX(-3px); } 75% { transform: translateX(3px); } }
@keyframes edge-grow { from { stroke-dashoffset: 300; } to { stroke-dashoffset: 0; } }
.gnode { transform-box: fill-box; transform-origin: center; animation: node-pop .35s ease-out both; }
.gnode.soma circle { fill: url(#soma-fill); }
.gnode.soma.cand circle { fill: url(#soma-cand); }
.gnode.soma.glow circle { filter: url(#soma-glow); }
.gnode.soma.ok circle { fill: url(#soma-ok); }
.gnode.soma.fail circle { fill: url(#soma-fail); }
.gnode.failed { animation: node-fail .3s ease-in-out 2; }
.gedge { stroke-dasharray: 300; animation: edge-grow .5s ease-out both; }
.gedge.fallback { stroke-dasharray: 6 5; stroke: var(--warn); }
.gedge.handoff { stroke-dasharray: none; stroke-width: 2.5; }
#graph-box { background:var(--bg); border:1px solid var(--line); border-radius:6px; overflow-x:auto; min-height:200px; }
#graph-box svg { min-width: 760px; }
.toast{position:fixed;bottom:16px;left:50%;transform:translateX(-50%);background:var(--line);border:1px solid var(--line2);padding:6px 12px;border-radius:6px;font-size:12px;opacity:0;transition:opacity .2s;pointer-events:none}
.toast.on{opacity:1}
.phone-only{display:none}
.phone-hint{display:none}

/* phone: one conversation, composer at the bottom, history as a full-screen sheet */
@media (max-width:760px){
  html,body{height:100dvh}
  .top{height:calc(48px + env(safe-area-inset-top));padding:env(safe-area-inset-top) 10px 0;gap:6px;overflow:hidden}
  .desk-stat{display:none}
  .phone-only{display:inline-flex;align-items:center}
  .health{gap:4px}
  #h-ws{font-size:0}
  #h-ws .dot{font-size:12px}
  .tab,.railbtn{white-space:nowrap;flex:none;padding:6px 6px}
  .brand{font-size:14px}
  #view-work{min-height:0}
  #view-work .cmd{position:fixed;left:0;right:0;bottom:var(--kb,0px);z-index:30;order:2;display:flex;flex-direction:row;flex-wrap:wrap;align-items:flex-end;gap:6px;width:100%;margin:0;padding:0 8px 0;border:0;border-radius:0;background:transparent}
  #view-work .cmd:focus-within{border-top-color:var(--accent)}
  #view-work:has(#followbar.on) .cmd{display:none}
  #view-work .cmd textarea{order:2;flex:1;width:auto;min-width:0;height:34px;min-height:34px;max-height:34px;margin:0;padding:6px 12px;border:1px solid var(--line2);border-radius:17px;background:var(--bg);resize:none;overflow-x:hidden;overflow-y:auto;line-height:22px}
  .cmd textarea,.follow textarea,select,.diag input,#workdir,#repo{font-size:16px}
  .run kbd,.follow kbd{display:none}
  .opts{display:contents}
  #cmd-more{order:1}
  #cmd-sum{order:3;max-width:72px}
  #run{order:4}
  #category,#goal,#picker > *,.opts .seg,#workdir,#repo{display:none}
  .cmd.more #category,.cmd.more #goal,.cmd.more #picker > *,.cmd.more #workdir,.cmd.more #repo{display:block;order:0;flex:1 0 100%;width:100%;min-width:0;min-height:40px}
  .cmd.more #workdir,.cmd.more #repo{max-width:none}
  .cmd.more .seg{display:flex;order:0;flex:1 0 100%}
  .cmd.more .seg button{flex:1;padding:8px 0}
  .cmd.more #picker > .msel > button{width:100%;text-align:left}
  .plus{width:34px;height:34px;border-radius:50%;border:1px solid var(--line2);background:transparent;color:var(--text);font-size:22px;line-height:1;padding:0;justify-content:center}
  .plus.on{background:var(--line);color:var(--accent);border-color:var(--accent)}
  .sum{background:none;border:0;color:var(--muted);text-align:left;padding:0 2px;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-size:13px}
  #view-work .run{width:34px;height:34px;min-height:0;padding:0;border-radius:50%;font-size:0;line-height:34px;justify-content:center}
  #view-work .run::before{content:"↑";font-size:16px;font-weight:700}
  .cmd .pop{top:auto;bottom:calc(100% + 6px);left:0;width:100%;min-width:0}
  .work{display:block;position:relative}
  .work > #detail{position:absolute;inset:0;border-right:0}
  .work > .col.list,.work > .col.rail{position:fixed;z-index:40;left:0;right:0;top:calc(48px + env(safe-area-inset-top));bottom:0;background:var(--bg);border-right:0}
  .work.list-off > .col.list,.work.rail-off > .col.rail{display:none}
  .lresize{display:none}
  .task{padding:14px}
  .task .xdel{display:block;padding:8px 10px}
  .dhead,.turnblk,.answer{padding-left:14px;padding-right:14px}
  .follow{position:fixed;left:0;right:0;bottom:var(--kb,0px);z-index:30;align-items:flex-end;gap:6px;border:0;background:transparent;padding:0 8px 0;border-radius:0}
  .follow .fh{display:none}
  .follow .fw{flex:1;flex-direction:row;align-items:center;padding:0;border:0;background:transparent}
  .follow textarea{width:100%;height:34px;min-height:34px;max-height:34px;padding:6px 12px;border:1px solid var(--line2);border-radius:17px;background:var(--bg);resize:none;overflow-y:auto;line-height:22px}
  .follow .run{position:static}
  #detail .scroll{padding-bottom:42px}
  #pdf-btn{min-height:36px;padding:6px 14px;font-size:14px}
  .tab[data-view="diag"]{display:none}
  .routecard,.ev.route{display:none}
  .res td.n{max-width:none}
  .diag{padding:12px}
  .grid{grid-template-columns:1fr}
  .toast{bottom:44px}
  .pop{max-width:calc(100vw - 24px)}
  .desk-hint{display:none}
  .phone-hint{display:block}
}
</style>
</head>
<body>
<header class="top">
  <div class="brand"><i></i>Oasis</div>
  <nav class="tabs">
    <button class="tab on" data-view="work">工作台</button>
    <button class="tab" data-view="diag">诊断</button>
  </nav>
  <div class="health">
    <span class="desk-stat" id="h-acc"><span class="dot"></span>账户 <b>–</b></span>
    <span class="desk-stat" id="h-agt"><span class="dot"></span>Agent <b>–</b></span>
    <span class="desk-stat" id="h-today">API 今日 <b>–</b> 次</span>
    <span class="desk-stat" id="h-alerts"></span>
    <span class="desk-stat" id="h-needs" style="display:none;cursor:pointer"></span>
    <span id="h-ws"><span class="dot"></span>连接中</span>
    <button class="railbtn" id="setup-open" title="账户与 agent 配置 / Accounts and agents">设置</button>
    <button class="railbtn" id="new-task" type="button" title="开始另一个任务。正在跑的任务不会停">新任务</button>
    <button class="railbtn" id="list-toggle" title="显示 / 隐藏任务栏（快捷键 [）">任务栏</button>
    <button class="railbtn" id="rail-toggle" title="显示 / 隐藏右栏（快捷键 \）">侧栏</button>
  </div>
</header>

<section id="view-work" style="flex:1;display:flex;flex-direction:column;min-height:0">
  <div class="cmd" id="cmd">
    <textarea id="prompt" rows="1" placeholder="描述任务，⌘↵ 运行。Agent 模式会在本机调用 Claude Code / Cursor / Gemini 等执行。"></textarea>
    <div class="opts">
      <div class="seg" id="mode">
        <button data-v="" class="on" title="按类别自动决定">自动</button>
        <button data-v="chat" title="走 API 账户直接回答">问答</button>
        <button data-v="agent" title="交给本机 agent 执行（可读写文件、跑命令）">Agent</button>
      </div>
      <select id="category" title="任务类别（自动识别会按问题内容判断，例如天气、新闻走联网检索）">
        <option value="" selected>自动识别</option>
        <option value="general">通用</option>
        <option value="coding">编程</option>
        <option value="research">联网检索</option>
        <option value="writing">写作</option>
        <option value="analysis">分析</option>
        <option value="pick" hidden>自选</option>
        <option value="committee" hidden>委员会</option>
      </select>
      <span id="picker" style="display:contents"></span>
      <select id="goal" title="路由目标">
        <option value="balanced">均衡</option>
        <option value="fastest">最快</option>
        <option value="best">质量优先</option>
        <option value="cheapest">最省钱</option>
      </select>
      <input id="workdir" type="text" placeholder="Agent 工作目录（可选）" title="绝对路径，例如 /Users/vajra/proj 或 ~/proj。留空则每个任务用自己的目录。问答和委员会不会用到它。" spellcheck="false" autocomplete="off">
      <input id="repo" type="text" placeholder="Git 源仓库（可选）" title="绝对路径。绑定后本对话在独立 worktree 和 oasis/&lt;thread&gt; 分支里执行；留空则用普通工作目录。需要 config 的 workspace.mode 为 auto 或 worktree。" spellcheck="false" autocomplete="off">
      <button class="plus phone-only" id="cmd-more" type="button" aria-label="选项" aria-expanded="false">+</button>
      <button class="sum phone-only" id="cmd-sum" type="button">自动</button>
      <button class="run" id="run" aria-label="运行">运行<kbd style="color:#dbe4ff;border-color:rgba(255,255,255,.3)">⌘↵</kbd></button>
    </div>
  </div>
  <div class="work" id="work">
    <div class="col list">
      <div class="colhead">任务
        <div class="r filters" id="filters">
          <button data-f="all" class="on">全部</button>
          <button data-f="needs">需要你</button>
          <button data-f="running">进行中</button>
          <button data-f="failed">失败</button>
          <button class="railbtn" id="list-hide" title="收起任务栏（[）" style="margin-left:6px">‹</button>
        </div>
      </div>
      <div style="padding:7px 10px 0"><input id="search" type="search" placeholder="搜索本机会话正文…" title="搜索 Claude / Cursor / Codex / DeepSeek / Grok 等本机会话的完整正文；回车立即搜索" style="width:100%;box-sizing:border-box;background:var(--bg);color:var(--text);border:1px solid var(--line2);border-radius:6px;padding:5px 8px;font-size:12px;outline:none" spellcheck="false" autocomplete="off"></div>
      <div class="lresize" id="lresize" title="拖动调整宽度，双击恢复默认"></div>
      <div class="scroll" id="tasks"><div class="empty">还没有任务</div></div>
    </div>
    <div class="col" id="detail">
      <div class="dbody" id="dbody"><div class="empty" style="margin:auto"><div class="desk-hint">选择左侧任务查看路由说明和执行过程<br><span class="dim" style="font-size:12px">快捷键：<kbd>/</kbd> 输入 · <kbd>j</kbd><kbd>k</kbd> 切换任务 · <kbd>[</kbd> 任务栏 · <kbd>\</kbd> 侧栏 · <kbd>g</kbd> 路由说明 · <kbd>4</kbd> 产出</span></div><div class="phone-hint">在下方输入，开始一个任务<br><span class="dim">点「任务栏」看以前的对话</span></div></div></div>
      <div class="follow" id="followbar">
        <div class="fw"><div class="fh" id="follow-hint"></div>
          <textarea id="follow-in" rows="2" placeholder="继续这个对话：追问、补充要求，或让它接着把任务做完（⌘↵ 发送）"></textarea></div>
        <button class="run" id="follow-go">继续<kbd style="color:#dbe4ff;border-color:rgba(255,255,255,.3)">⌘↵</kbd></button>
      </div>
    </div>
    <div class="col rail">
      <div class="colhead">需要你处理 <span class="r" id="alerts-count"></span><button class="railbtn" id="rail-hide" title="隐藏右栏（\）" style="margin-left:8px">收起 ›</button></div>
      <div id="alerts" style="flex:none;max-height:55%;overflow-y:auto;padding-bottom:10px"></div>
      <div class="colhead" style="border-top:1px solid var(--line)">资源 <span class="r dim">延迟 · 次数</span></div>
      <div class="scroll"><table class="res" id="resources"></table></div>
    </div>
  </div>
</section>

<section class="diag" id="view-diag">
  <div class="card" style="margin-bottom:12px"><h3>应用里看到的用量</h3><div id="app-usage-box" style="font-size:12px;line-height:1.8"></div></div>
  <div class="card" style="margin-bottom:12px"><h3>「需要你」通知 <span><button class="sbtn" onclick="testNotify()">发一条测试通知</button><button class="sbtn" onclick="refreshNotify()">刷新</button></span></h3><div id="notify-box" style="font-size:12px;line-height:1.8"></div></div>
  <div class="grid">
    <div class="card"><h3>账户明细</h3><div style="overflow-x:auto"><table class="dt-table" id="acc-table"></table></div></div>
    <div class="card"><h3>原始路由决策 <span class="dim">最近 20 条 + 实时</span></h3><div id="log"></div></div>
  </div>
  <div class="card" style="margin-bottom:12px"><h3>过程图 <span id="graph-summary" class="muted"></span></h3><div id="graph-box"></div></div>
  <div class="grid">
    <div class="card"><h3>本机 Agent 盘点 <span><button class="sbtn" onclick="refreshAgentsDiag()">刷新</button></span></h3><div id="agents-box" style="font-size:12px;line-height:1.9"></div></div>
    <div class="card"><h3>Agent 会话活动 <span><button class="sbtn" onclick="refreshActivity()">刷新</button></span></h3><div id="activity-box" style="font-size:12px;line-height:1.7;max-height:280px;overflow-y:auto"></div></div>
    <div class="card"><h3>消息总线 <span><button class="sbtn" onclick="refreshInbox()">刷新</button></span></h3>
      <div id="inbox-box" style="font-size:12px;line-height:1.9"></div>
      <div style="display:flex;gap:6px;margin-top:8px">
        <input id="reply-to" placeholder="agent，如 claude_code" style="flex:1" />
        <input id="reply-text" placeholder="回复内容" style="flex:2" />
        <button class="sbtn" onclick="sendReply()">回复</button>
      </div>
    </div>
  </div>
</section>
<div class="toast" id="toast"></div>

<script>
const oasisToken = (() => {
  const u = new URL(location.href);
  const t = u.searchParams.get('token');
  if (t) {
    localStorage.setItem('oasis_token', t);
    u.searchParams.delete('token');
    history.replaceState(null, '', u.pathname + u.search + u.hash);
  }
  return localStorage.getItem('oasis_token') || '';
})();
const rawFetch = window.fetch.bind(window);
let tokenPrompted = false;
window.fetch = async (url, opts = {}) => {
  const headers = new Headers(opts.headers || {});
  if (oasisToken) headers.set('Authorization', 'Bearer ' + oasisToken);
  const res = await rawFetch(url, { ...opts, headers });
  if (res.status === 401 && !tokenPrompted) {
    tokenPrompted = true;
    const t = prompt('Oasis 需要访问令牌（server.auth_token_env）');
    if (t) { localStorage.setItem('oasis_token', t.trim()); location.reload(); }
  }
  return res;
};
const $ = id => document.getElementById(id);
const esc = s => String(s == null ? '' : s).replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
const CAT = { general: '通用', coding: '编程', research: '联网检索', writing: '写作', analysis: '分析', reasoning: '推理' };
const EXT = {
  claude: { name: 'Claude', agent: 'claude_code' },
  cursor: { name: 'Cursor', agent: 'cursor_agent' },
  codex: { name: 'Codex', agent: 'codex_cli' },
  deepseek: { name: 'DeepSeek', agent: 'deepseek_harness' },
  zcode: { name: 'ZCode', agent: 'zcode' },
  workbuddy: { name: 'WorkBuddy', agent: 'workbuddy' },
  grok: { name: 'Grok', agent: 'grok_cli' },
};
const SRC = { api: 'API', mcp: 'MCP', dashboard: '控制台' };
function fmtDur(ms) {
  if (ms == null) return '';
  if (ms < 1000) return ms + 'ms';
  if (ms < 60000) return (ms / 1000).toFixed(ms < 10000 ? 1 : 0) + 's';
  return Math.floor(ms / 60000) + 'm' + String(Math.floor(ms / 1000) % 60).padStart(2, '0') + 's';
}
function ago(ms) {
  const s = Math.max(0, Math.floor((Date.now() - ms) / 1000));
  if (s < 60) return s + 's 前';
  if (s < 3600) return Math.floor(s / 60) + 'm 前';
  if (s < 86400) return Math.floor(s / 3600) + 'h 前';
  return new Date(ms).toLocaleDateString();
}
function toast(msg) { const t = $('toast'); t.textContent = msg; t.classList.add('on'); clearTimeout(t._h); t._h = setTimeout(() => t.classList.remove('on'), 1400); }
function copy(text) { navigator.clipboard.writeText(text).then(() => toast('已复制'), () => toast('复制失败')); }

/* ---------- views ---------- */
document.querySelectorAll('.tab').forEach(b => b.onclick = () => {
  document.querySelectorAll('.tab').forEach(x => x.classList.toggle('on', x === b));
  if (b.dataset.view === 'diag' && matchMedia('(max-width: 760px)').matches) return;
  const diag = b.dataset.view === 'diag';
  $('view-work').style.display = diag ? 'none' : 'flex';
  $('view-diag').classList.toggle('on', diag);
  if (diag) refreshDiag();
});

/* ---------- state ---------- */
const S = { routeFold: localStorage.getItem('oasis_route_fold') === '1', tasks: [], sel: null, detail: null, filter: 'all', dirtyList: true, dirtyDetail: false,
            localAnswers: {}, refs: {}, pendingRef: null, detailTab: 'trace', openTools: new Set(), openText: new Set(),
            threads: [], selKey: null, selThread: null, thread: null, external: [], ext: null,
            git: null, diff: null, reviews: [], pendingReviews: [], needs: [],
            races: [], raceSel: null, raceSeat: null, raceDiff: {},
            searchQuery: '', searchHits: null, searchSeq: 0, extOffset: 0 };

/* ---------- command bar ---------- */
let mode = '';
document.querySelectorAll('#mode button').forEach(b => b.onclick = () => {
  mode = b.dataset.v;
  document.querySelectorAll('#mode button').forEach(x => x.classList.toggle('on', x === b));
  syncCategory();
});
let committee = JSON.parse(localStorage.getItem('oasis_committee') || '[]');
function syncCategory() {
  const sel = $('category');
  [...sel.options].forEach(o => {
    if (o.value === 'pick') o.hidden = mode !== 'agent';
    if (o.value === 'committee') o.hidden = mode !== 'chat';
  });
  if (sel.selectedOptions[0] && sel.selectedOptions[0].hidden) sel.value = '';
  renderPicker();
}
function healthWord(h) { return h === 'err' ? '不可用' : h === 'warn' ? '不稳定' : ''; }
function syncSum() {
  const el = $('cmd-sum');
  if (!el) return;
  const cat = $('category');
  const opt = cat.selectedOptions[0];
  const bits = [mode === 'chat' ? '问答' : mode === 'agent' ? 'Agent' : '自动'];
  if (cat.value === 'pick') {
    const p = $('agent-pick');
    bits.push(p && p.selectedOptions[0] ? p.selectedOptions[0].textContent : '选择 agent');
  } else if (cat.value === 'committee') bits.push('委员会 ' + committee.length);
  else if (cat.value && opt) bits.push(opt.textContent);
  const g = $('goal');
  if (g.value !== 'balanced' && g.selectedOptions[0]) bits.push(g.selectedOptions[0].textContent);
  const wd = ($('workdir').value || '').trim().replace(/\/+$/, '');
  if (wd) bits.push(wd.split('/').pop() || wd);
  const repo = ($('repo').value || '').trim().replace(/\/+$/, '');
  if (repo) bits.push('git:' + (repo.split('/').pop() || repo));
  el.textContent = bits.join(' · ');
}
function setMore(on) {
  const btn = $('cmd-more');
  if (!$('cmd') || !btn) return;
  $('cmd').classList.toggle('more', on);
  btn.classList.toggle('on', on);
  btn.setAttribute('aria-expanded', on ? 'true' : 'false');
  btn.textContent = on ? '×' : '+';
}
function renderPicker() {
  const v = $('category').value, box = $('picker');
  if (v === 'pick') {
    const ags = agtCache.filter(a => a.enabled);
    const cur = localStorage.getItem('oasis_pick') || '';
    box.innerHTML = ags.length
      ? '<select id="agent-pick" title="指定由哪个 agent 执行">' + ags.map(a => '<option value="' + esc(a.name) + '"' + (a.name === cur ? ' selected' : '') + '>' + esc(a.name) + (a.quota_parked ? '（额度暂停至 ' + fmtClock(a.parked_until_ms) + '）' : agtHealth(a) === 'ok' ? '' : '（异常）') + '</option>').join('') + '</select>'
      : '<span class="dim">加载 agent…</span>';
    if ($('agent-pick')) $('agent-pick').onchange = e => { localStorage.setItem('oasis_pick', e.target.value); syncSum(); };
  } else if (v === 'committee') {
    const accs = accCache.filter(a => a.enabled);
    const ags = agtCache.filter(a => a.enabled);
    if (accs.length || ags.length) {
      const allow = new Set([...accs.map(a => 'account:' + a.name), ...ags.map(a => 'agent:' + a.name)]);
      committee = committee.map(n => {
        if (n.startsWith('account:') || n.startsWith('agent:')) return n;
        if (accs.some(a => a.name === n)) return 'account:' + n;
        if (ags.some(a => a.name === n)) return 'agent:' + n;
        return n;
      }).filter(n => {
        if (!allow.has(n)) return false;
        if (n.startsWith('account:')) {
          const a = accs.find(x => 'account:' + x.name === n);
          if (a && accHealth(a) === 'err') return false;
        }
        return true;
      });
      localStorage.setItem('oasis_committee', JSON.stringify(committee));
    }
    const row = (id, health, name, sub) => {
      const word = healthWord(health);
      return '<label class="' + (health === 'ok' ? '' : 'off') + '"><input type="checkbox" value="' + esc(id) + '" data-health="' + health + '"' + (health === 'err' ? ' disabled' : '') + (committee.includes(id) ? ' checked' : '') + '><span class="mono">' + esc(name) + '</span><span class="dim">' + esc([word, sub].filter(Boolean).join(' · ')) + '</span></label>';
    };
    const accRows = accs.map(a => row('account:' + a.name, accHealth(a), a.name, (a.models || [])[0] || '')).join('');
    const agRows = ags.map(a => row('agent:' + a.name, agtHealth(a), a.name, 'agent')).join('');
    const groups = (accs.length || ags.length)
      ? (accRows ? '<div class="dim" style="padding:6px 10px 2px">API 账户</div>' + accRows : '') + (agRows ? '<div class="dim" style="padding:6px 10px 2px">Agent</div>' + agRows : '')
      : '<div class="dim" style="padding:6px 10px">加载账户和 agent…</div>';
    box.innerHTML = '<div class="msel"><button id="cm-btn" type="button" title="选 2–3 个账户或 agent，汇总模型由路由器自动挑">成员 ' + committee.length + '/3 ▾</button><div class="pop" id="cm-pop">' +
      groups +
      '<label style="display:flex;gap:8px;align-items:center;padding:8px 10px;border-top:1px solid var(--line)"><input type="checkbox" id="race-cb"' + (localStorage.getItem('oasis_race') === '1' ? ' checked' : '') + '><span class="mono">race</span><span class="dim">每个 agent 独立 worktree，结束后比较 diff（只支持 agent）</span></label>' +
      '<div class="dim" style="padding:6px 10px;border-top:1px solid var(--line);margin-top:4px">选 2–3 个账户或 agent；各家并行作答，再由路由器选一个模型汇总</div></div></div>';
    $('cm-btn').onclick = e => { e.stopPropagation(); $('cm-pop').classList.toggle('on'); };
    $('cm-pop').onclick = e => e.stopPropagation();
    $('cm-pop').querySelectorAll('input').forEach(cb => {
      if (cb.id === 'race-cb') {
        cb.onchange = () => { localStorage.setItem('oasis_race', cb.checked ? '1' : '0'); syncSum(); };
        return;
      }
      cb.onchange = () => {
        if (cb.dataset.health === 'err') { cb.checked = false; toast('这个账户目前不可用'); return; }
        if (cb.checked && committee.length >= 3) { cb.checked = false; toast('最多选 3 个'); return; }
        committee = cb.checked ? committee.concat(cb.value) : committee.filter(n => n !== cb.value);
        localStorage.setItem('oasis_committee', JSON.stringify(committee));
        $('cm-btn').textContent = '成员 ' + committee.length + '/3 ▾';
        syncSum();
      };
    });
  } else box.innerHTML = '';
  syncSum();
  if (isPhone() && (v === 'pick' || v === 'committee')) setMore(true);
}
$('category').onchange = renderPicker;
$('goal').onchange = syncSum;
const wdEl = $('workdir');
wdEl.value = localStorage.getItem('oasis_workdir') || '';
wdEl.addEventListener('change', () => { localStorage.setItem('oasis_workdir', wdEl.value.trim()); syncSum(); });
wdEl.addEventListener('input', syncSum);
const repoEl = $('repo');
repoEl.value = localStorage.getItem('oasis_repo') || '';
repoEl.addEventListener('change', () => { localStorage.setItem('oasis_repo', repoEl.value.trim()); syncSum(); });
repoEl.addEventListener('input', syncSum);
syncSum();
$('cmd-more').onclick = e => { e.stopPropagation(); setMore(!$('cmd').classList.contains('more')); };
$('cmd-sum').onclick = () => setMore(true);
document.addEventListener('click', e => {
  const p = $('cm-pop');
  if (p && !e.target.closest('.msel')) p.classList.remove('on');
  if (isPhone() && !e.target.closest('#cmd')) setMore(false);
});
const promptEl = $('prompt');
promptEl.addEventListener('input', () => {
  if (isPhone()) { promptEl.style.height = ''; return; }
  promptEl.style.height = 'auto';
  promptEl.style.height = Math.min(180, promptEl.scrollHeight + 2) + 'px';
});
promptEl.addEventListener('keydown', e => { if (e.key === 'Enter' && (e.metaKey || e.ctrlKey)) { e.preventDefault(); run(); } });
$('run').onclick = run;

async function run() {
  const text = promptEl.value.trim();
  if (!text) { promptEl.focus(); return; }
  const cat = $('category').value;
  const pick = cat === 'pick' ? ($('agent-pick') && $('agent-pick').value) : '';
  if (cat === 'pick' && !pick) { toast('没有可选的 agent'); return; }
  if (cat === 'committee' && committee.length < 2) { toast('委员会至少选 2 个成员'); $('cm-pop') && $('cm-pop').classList.add('on'); return; }
  const stream = true;
  const headers = {};
  if (mode) headers['X-Oasis-Mode'] = mode;
  if (cat === 'pick') { headers['X-Oasis-Mode'] = 'agent'; headers['X-Oasis-Agent'] = pick; }
  else if (cat === 'committee') {
    const race = localStorage.getItem('oasis_race') === '1';
    if (race && !$('repo').value.trim()) { toast('race 需要填写 Git 源仓库'); return; }
    if (race && committee.some(n => n.startsWith('account:'))) { toast('race 只支持 agent 成员'); return; }
    headers['X-Oasis-Committee'] = committee.join(',');
    if (race) headers['X-Oasis-Race'] = '1';
  }
  else if (cat) headers['X-Oasis-Category'] = cat;
  $('run').disabled = true;
  setTimeout(() => { $('run').disabled = false; }, 600);
  promptEl.value = ''; promptEl.style.height = 'auto';
  await send(text, headers, stream);
}
function threadRow(id) { return rowsAll().find(r => r.thread === id); }
async function followUp() {
  const box = $('follow-in');
  const text = box.value.trim();
  if (S.ext) {
    const s = S.ext;
    const meta = EXT[s.agent] || {};
    if (!text) { box.focus(); return; }
    if (!meta.agent) { toast('这个 agent 还没有接到 Oasis'); return; }
    const dir = (s.project || '').startsWith('/') ? s.project : '';
    if (!dir) { toast('没有项目目录，没法续接'); return; }
    if (s.running) { toast('它还在自己那边跑，先看进度'); return; }
    if (s.resumable === false) { toast('这条会话是桌面端开的，请在它自己的窗口里回复'); return; }
    box.value = '';
    await send(text, {
      'X-Oasis-Mode': 'agent',
      'X-Oasis-Agent': meta.agent,
      'X-Oasis-Workdir': dir,
      'X-Oasis-Resume': s.session_id,
    }, true);
    return;
  }
  const id = S.selThread;
  if (!text || !id) { box.focus(); return; }
  box.value = '';
  await send(text, { 'X-Oasis-Thread': id }, true);
}
$('follow-go').onclick = followUp;
$('follow-in').addEventListener('keydown', e => { if (e.key === 'Enter' && (e.metaKey || e.ctrlKey)) { e.preventDefault(); followUp(); } });
async function send(text, extra, stream) {
  const ref = 'c' + Date.now().toString(36) + Math.random().toString(36).slice(2, 7);
  S.pendingRef = ref;
  S.localAnswers[ref] = '';
  const headers = Object.assign({
    'Content-Type': 'application/json',
    'X-Oasis-Goal': $('goal').value,
    'X-Oasis-Source': 'dashboard',
    'X-Oasis-Client-Ref': ref
  }, extra);
  const wd = ($('workdir').value || '').trim();
  if (wd && !headers['X-Oasis-Workdir']) { headers['X-Oasis-Workdir'] = wd; localStorage.setItem('oasis_workdir', wd); }
  const repo = ($('repo').value || '').trim();
  if (repo && !headers['X-Oasis-Source-Repo']) { headers['X-Oasis-Source-Repo'] = repo; localStorage.setItem('oasis_repo', repo); }
  try {
    const res = await fetch('/v1/chat/completions', { method: 'POST', headers, body: JSON.stringify({ model: null, messages: [{ role: 'user', content: text }], stream }) });
    if (res.status === 202) {
      let j = {};
      try { j = await res.json(); } catch (e) {}
      toast(j.message || '当前轮还在跑，消息已排队');
      S.pendingRef = null;
      S.dirtyList = true;
      if (j.thread && j.thread === S.selThread) setTimeout(loadThread, 250);
      return;
    }
    if (!res.ok || !res.body) {
      let msg = 'HTTP ' + res.status;
      try { const j = await res.json(); msg += ' ' + (j.error || JSON.stringify(j)); } catch (e) {}
      S.localAnswers[ref] = msg;
      toast('请求失败：' + msg);
      return;
    }
    if (!stream) { await res.text(); S.dirtyList = true; if (S.sel && S.refs[S.sel] === ref) S.dirtyDetail = true; return; }
    const reader = res.body.getReader();
    const dec = new TextDecoder();
    let buf = '';
    while (true) {
      const { done, value } = await reader.read();
      if (done) break;
      buf += dec.decode(value, { stream: true });
      const lines = buf.split('\n');
      buf = lines.pop();
      for (const line of lines) {
        if (!line.startsWith('data: ')) continue;
        const payload = line.slice(6);
        if (payload === '[DONE]') continue;
        try {
          const c = JSON.parse(payload).choices?.[0]?.delta?.content || '';
          if (c) { S.localAnswers[ref] += c; if (S.sel && S.refs[S.sel] === ref) S.dirtyDetail = true; }
        } catch (e) {}
      }
    }
  } catch (e) {
    if (S.sel && S.refs[S.sel] === ref) toast('页面连接断了，任务还在后台继续');
    else toast('连接中断：' + e.message);
  }
  S.dirtyList = true;
  if (S.sel && S.refs[S.sel] === ref) S.dirtyDetail = true;
}

/* ---------- task list ---------- */
document.querySelectorAll('#filters button').forEach(b => b.onclick = () => {
  S.filter = b.dataset.f;
  document.querySelectorAll('#filters button').forEach(x => x.classList.toggle('on', x === b));
  if ($('search')) { $('search').value = ''; S.searchQuery = ''; S.searchHits = null; }
  renderList();
});
if ($('search')) {
  $('search').addEventListener('input', scheduleSearch);
  $('search').addEventListener('keydown', e => {
    if (e.key === 'Enter') { e.preventDefault(); clearTimeout(searchTimer); runSearch(); }
    if (e.key === 'Escape') { e.target.value = ''; S.searchQuery = ''; S.searchHits = null; renderList(); }
  });
}
async function loadList() {
  try {
    const [j, th, act, nd] = await Promise.all([
      fetch('/api/feed?limit=150').then(r => r.json()),
      fetch('/api/threads?limit=80').then(r => r.json()),
      fetch('/api/activity?limit=40').then(r => r.json()),
      fetch('/api/needs').then(r => r.ok ? r.json() : { items: [] }).catch(() => ({ items: [] })),
    ]);
    S.tasks = j.tasks || [];
    S.threads = th.threads || [];
    S.needs = nd.items || [];
    S.external = (act.sessions || []).filter(s => s.agent && s.agent !== 'oasis' && s.session_id);
    if (S.ext) {
      const fresh = S.external.find(s => s.agent === S.ext.agent && s.session_id === S.ext.session_id);
      if (fresh) S.ext = fresh;
    }
    renderList();
    if (S.ext) renderDetail(false);
  } catch (e) {}
}
/* one row per conversation: live turns from the feed, older conversations from the thread store */
function rowsAll() {
  const by = new Map();
  S.tasks.forEach(t => { const k = t.thread || t.id; if (!by.has(k)) by.set(k, []); by.get(k).push(t); });
  const store = new Map(S.threads.map(t => [t.id, t]));
  const rows = [];
  by.forEach((ts, k) => {
    ts.sort((a, b) => (a.turn || 0) - (b.turn || 0) || a.started_ms - b.started_ms);
    const last = ts[ts.length - 1], th = store.get(k);
    rows.push({ key: k, thread: last.thread || '', last, tasks: ts, title: (th && th.title) || ts[0].title, n: Math.max(ts.length, last.turn || 0, th ? th.turns : 0),
      status: (th && th.state) || last.status, mode: last.mode, executor: last.executor, at: last.started_ms, dur: last.duration_ms, source: last.source,
      needs: (th && th.needs) || 0, queued: (th && th.queued) || 0, gate: th ? th.gate : null });
  });
  S.threads.forEach(th => { if (!by.has(th.id)) rows.push({ key: th.id, thread: th.id, last: null, tasks: [], title: th.title, n: th.turns,
    status: th.state || th.status, mode: th.mode, executor: th.executor, at: th.updated_ms, dur: null, source: '', hist: true,
    needs: th.needs || 0, queued: th.queued || 0, gate: th.gate || null }); });
  (S.external || []).forEach(s => {
    const meta = EXT[s.agent] || { name: s.agent };
    const base = (s.project || '').split('/').filter(Boolean).pop() || s.project || '';
    rows.push({ key: 'ext:' + s.agent + ':' + s.session_id, external: s, thread: '', last: null, tasks: [],
      title: (s.last_excerpt || '').trim() || base || '外部会话', n: s.turns || 0,
      status: s.running ? 'running' : 'external', mode: 'external', executor: meta.name,
      at: Math.round((s.last_ts || 0) * 1000), dur: null, source: '外部' });
  });
  rows.sort((a, b) => b.at - a.at);
  return rows;
}
function statusGlyph(st) {
  if (st === 'running') return '<span class="spin"></span>';
  if (st === 'external') return '◦';
  if (st === 'waiting_input') return '?';
  if (st === 'queued') return '⏳';
  if (st === 'waiting_approval') return '!';
  if (st === 'done') return '✓';
  return st === 'ok' ? '✓' : st === 'cancelled' ? '■' : st === 'interrupted' ? '⏸' : st === 'idle' ? '·' : '✗';
}
function visibleTasks() {
  if (S.filter === 'needs') return rowsAll().filter(r => r.status === 'waiting_input' || r.status === 'waiting_approval' || r.needs > 0);
  return rowsAll().filter(r => S.filter === 'all' || r.status === S.filter || (S.filter === 'running' && r.status === 'queued'));
}
function needsHtml() {
  if (!S.needs.length) return '';
  const cards = S.needs.map(n => {
    const g = n.gate || {};
    const a = n.approval || {};
    const approval = !!n.approval;
    const text = approval ? ('请求批准：' + (a.tool || '') + (a.summary ? ' · ' + a.summary : '')) : (g.question || '');
    return '<div class="nc" data-need="' + esc(n.thread) + '"><div class="nm">' + esc(n.title || '') + (n.queued ? ' · 排队 ' + n.queued : '') + '</div>' +
      '<div class="nq">' + esc(text) + '</div><span class="more">' + (approval ? '打开并批准 →' : '打开并回答 →') + '</span></div>';
  }).join('');
  return '<div class="needs"><div class="nh"><b>' + S.needs.length + ' 个需要你</b><span class="dim">agent 在等你回答或批准；处理后会接着原来的会话跑</span></div>' + cards + '</div>';
}
function renderSearchList() {
  const box = $('tasks');
  const hits = S.searchHits;
  if (!hits) { box.innerHTML = '<div class="empty">搜索中…</div>'; return; }
  if (!hits.length) { box.innerHTML = '<div class="empty">没有匹配 “' + esc(S.searchQuery) + '” 的会话正文<br><span style="font-size:12px">只搜索本机最近 60 段 agent 会话</span></div>'; return; }
  box.innerHTML = '<div class="needs" style="margin:0 0 6px"><div class="nh"><b>' + hits.length + ' 条命中</b><span class="dim">在最近的本机会话正文里搜索 “' + esc(S.searchQuery) + '”</span></div></div>' +
    hits.map((h, i) => {
      const name = (EXT[h.agent] || {}).name || h.agent;
      const base = (h.project || '').split('/').filter(Boolean).pop() || h.project || '';
      return '<div class="task searchhit" data-hit="' + i + '">' +
        '<div class="st external">◦</div><div class="t"><span class="tt">' + esc(name) + ' · ' + esc(base) + '</span>' +
        '<span class="pill">' + h.match_count + ' 处</span></div>' +
        '<div class="m"><span class="mono dim">' + esc(h.session_id) + '</span><span style="margin-left:auto">' + ago(h.last_ts * 1000) + '</span></div>' +
        '<div class="muted" style="padding:0 8px 7px 30px;font-size:12px;white-space:pre-wrap">' + esc(h.snippet) + '</div></div>';
    }).join('');
  box.querySelectorAll('.searchhit').forEach(el => el.onclick = () => openSearchHit(S.searchHits[+el.dataset.hit]));
}
function openSearchHit(h) {
  if (!h) return;
  S.ext = { agent: h.agent, session_id: h.session_id, project: h.project, last_ts: h.last_ts,
    running: h.running, resumable: h.resumable, last_excerpt: h.snippet,
    resume_command: h.resume_command || '' };
  S.extOffset = Math.max(0, (h.offset || 0) - 400);
  S.selKey = 'ext:' + h.agent + ':' + h.session_id;
  S.selThread = null; S.sel = null; S.extView = null; S.thread = null; S.detail = null;
  renderList();
  loadExternal(true);
  if (isPhone()) {
    $('work').classList.add('list-off');
    $('list-toggle').classList.remove('on');
  }
}
let searchTimer = null;
function scheduleSearch() {
  const el = $('search');
  if (!el) return;
  S.searchQuery = el.value.trim();
  clearTimeout(searchTimer);
  if (!S.searchQuery) { S.searchHits = null; renderList(); return; }
  S.searchHits = null;
  renderList();
  searchTimer = setTimeout(runSearch, 250);
}
async function runSearch() {
  const q = S.searchQuery;
  if (!q) return;
  const seq = ++S.searchSeq;
  try {
    const res = await fetch('/api/activity/search?q=' + encodeURIComponent(q) + '&limit=30');
    if (!res.ok) throw new Error('HTTP ' + res.status);
    const j = await res.json();
    if (seq !== S.searchSeq || S.searchQuery !== q) return;
    S.searchHits = j.matches || [];
    renderList();
  } catch (e) {
    if (seq === S.searchSeq) { S.searchHits = []; renderList(); toast('搜索失败：' + e.message); }
  }
}
function renderList() {
  const box = $('tasks');
  const hn = $('h-needs');
  if (hn) {
    hn.style.display = S.needs.length ? '' : 'none';
    hn.innerHTML = S.needs.length ? '<span class="dot warn"></span><b>' + S.needs.length + '</b> 个需要你' : '';
  }
  if (S.searchQuery) { renderSearchList(); return; }
  const list = visibleTasks();
  if (!list.length) { box.innerHTML = needsHtml() + '<div class="empty">' + (S.tasks.length || S.threads.length || (S.external || []).length ? '没有符合条件的任务' : '还没有任务<br><span style="font-size:12px">从上方输入，或通过 API / MCP 调用网关</span>') + '</div>'; return; }
  box.innerHTML = needsHtml() + list.map(r => {
    const m = r.mode === 'external' ? '<span class="tag agent">' + esc(r.executor) + '</span>' : r.mode === 'agent' ? '<span class="tag agent">Agent</span>' : r.mode === 'committee' ? '<span class="tag chat">委员会</span>' : (r.mode ? '<span class="tag chat">问答</span>' : '');
    const where = r.external ? ((r.external.project || '').split('/').filter(Boolean).pop() || '') : (r.executor || (r.status === 'running' ? '路由中' : '无执行者'));
    return '<div class="task' + (r.key === S.selKey ? ' sel' : '') + '" data-k="' + esc(r.key) + '">' +
      '<div class="st ' + r.status + '">' + statusGlyph(r.status) + '</div>' +
      '<div class="t"><span class="tt">' + (esc(r.title) || '<span class="dim">（无标题）</span>') + '</span>' +
      (r.status === 'waiting_approval' ? '<span class="pill waiting_approval">待批准</span>' : r.needs ? '<span class="pill waiting_input">需要你</span>' : '') +
      (r.queued ? '<span class="nturn">排队 ' + r.queued + '</span>' : '') +
      (r.external ? '' : '<button type="button" class="xdel" data-k="' + esc(r.key) + '" title="删除这条任务，保留产出文件">×</button>') + '</div>' +
      '<div class="m">' + m + (r.n > 1 ? '<span class="nturn">' + r.n + ' 轮</span>' : '') + '<span>' + esc(where) + '</span><span>' + fmtDur(r.dur) + '</span>' +
      '<span>' + (r.hist ? '历史' : esc(SRC[r.source] || r.source)) + '</span><span style="margin-left:auto">' + ago(r.at) + '</span></div></div>';
  }).join('');
  box.querySelectorAll('.task').forEach(el => el.onclick = () => select(el.dataset.k));
  box.querySelectorAll('.xdel').forEach(btn => btn.onclick = (ev) => { ev.stopPropagation(); deleteRow(btn.dataset.k, true); });
  box.querySelectorAll('[data-need]').forEach(el => el.onclick = () => { select(el.dataset.need); S.detailTab = 'conv'; renderDetail(false); });
  syncFollow();
}
function select(key) {
  const r = rowsAll().find(x => x.key === key);
  if (!r) return;
  if (r.external) {
    if (S.selKey !== key) { S.openTools.clear(); S.openText.clear(); S.thread = null; S.detail = null; S.extView = null; }
    S.selKey = key;
    S.selThread = null;
    S.sel = null;
    S.ext = r.external;
    S.extOffset = 0;
    renderList();
    loadExternal(true);
    if (isPhone()) {
      $('work').classList.add('list-off');
      $('list-toggle').classList.remove('on');
    }
    return;
  }
  S.ext = null;
  if (S.selKey !== key) { S.openTools.clear(); S.openText.clear(); S.thread = null; S.git = null; S.diff = null; S.reviews = []; S.pendingReviews = []; S.races = []; S.raceSel = null; S.raceSeat = null; S.raceDiff = {}; }
  S.selKey = key;
  S.selThread = r.thread || null;
  S.sel = r.last ? r.last.id : null;
  S.detail = null;
  if (!r.last) S.detailTab = 'conv';
  else if (S.detailTab === 'conv' && r.n < 2) S.detailTab = 'trace';
  renderList();
  loadThread();
  if (S.sel) loadDetail(true); else renderDetail(true);
  if (isPhone()) {
    $('work').classList.add('list-off');
    $('list-toggle').classList.remove('on');
  }
}
function selectTurn(id) {
  if (S.sel === id) return;
  S.openTools.clear(); S.openText.clear();
  S.sel = id;
  if (S.detailTab === 'conv') S.detailTab = 'trace';
  loadDetail(true);
}
function wsId() { return (S.detail && S.detail.workspace) || (S.thread && S.thread.workspace) || ''; }
async function loadWorkspace(id) {
  S.ws = { id, loading: true };
  try {
    const r = await fetch('/api/workspace?id=' + encodeURIComponent(id));
    S.ws = r.ok ? Object.assign({ id }, await r.json()) : { id, files: [], missing: true };
  } catch (e) { S.ws = { id, files: [], missing: true }; }
  if (S.wsFile && S.wsFile.id !== id) S.wsFile = null;
  renderDetail(false);
}
async function openFile(path) {
  const id = S.ws && S.ws.id;
  if (!id) return;
  if (S.wsFile && S.wsFile.path === path) { S.wsFile = null; renderDetail(false); return; }
  S.wsFile = { id, path, loading: true };
  renderDetail(false);
  try {
    const r = await fetch('/api/workspace/file?id=' + encodeURIComponent(id) + '&path=' + encodeURIComponent(path));
    const j = await r.json();
    if (S.wsFile && S.wsFile.path === path) S.wsFile = Object.assign({ id, path }, r.ok ? j : { error: j.error || '读取失败' });
  } catch (e) { S.wsFile = { id, path, error: '读取失败' }; }
  renderDetail(false);
}
function fmtSize(n) { return n < 1024 ? n + ' B' : n < 1048576 ? (n / 1024).toFixed(1) + ' KB' : (n / 1048576).toFixed(1) + ' MB'; }
function pdfBar() {
  return S.pdfText ? '<div class="ansbar"><button class="sbtn" id="pdf-btn" type="button">生成 PDF</button></div>' : '';
}
function renderFiles() {
  const pdf = isPhone() ? pdfBar() : '';
  const w = S.ws;
  if (!w || w.loading) return pdf + (w ? '<div class="empty">加载产出…</div>' : '');
  if (w.missing) return pdf + '<div class="empty">这个任务还没有工作目录</div>';
  const head = '<div class="dir"><span>工作目录</span><span class="mono" title="' + esc(w.dir) + '">' + esc(w.dir) + '</span>' +
    '<span class="more" id="ws-copy" style="margin-left:auto">复制路径</span><span class="more" id="ws-reload">刷新</span></div>';
  if (!w.files.length) return pdf + '<div class="files">' + head + '<div class="empty">agent 还没在这个目录里写文件</div></div>';
  const f = S.wsFile;
  const list = w.files.map(x => '<div class="f' + (f && f.path === x.path ? ' on' : '') + '" data-p="' + esc(x.path) + '"><span class="p">' + esc(x.path) + '</span><span class="z">' + fmtSize(x.size) + '</span><span class="z">' + ago(x.modified_ms) + '</span></div>').join('');
  let view = '';
  if (f) {
    const body = f.loading ? '<span class="dim">读取中…</span>' : f.error ? '<span class="dim">' + esc(f.error) + '</span>' :
      f.binary ? '<span class="dim">二进制文件（' + fmtSize(f.size) + '），不在这里预览</span>' :
      '<pre>' + esc(f.content) + '</pre>' + (f.truncated ? '<div class="dim" style="margin-top:6px">只显示前 512 KB（共 ' + fmtSize(f.size) + '）</div>' : '');
    view = '<div class="fview"><div class="h"><b class="mono" style="color:var(--text)">' + esc(f.path) + '</b><span class="more" id="ws-close" style="margin-left:auto">关闭</span></div>' + body + '</div>';
  }
  return pdf + '<div class="files">' + head + list + (w.truncated ? '<div class="dim" style="padding:8px 20px">只列出前 500 个文件</div>' : '') + '</div>' + view;
}
async function loadThread() {
  if (!S.selThread) { S.thread = null; return; }
  try {
    const sig = th => th ? (th.gates || []).map(g => g.id + ':' + g.status).join('|') + '|' + (th.approvals || []).map(a => a.id + ':' + a.status).join('|') + '|' + (th.queue || []).length : '';
    const before = sig(S.thread);
    const r = await fetch('/api/thread?id=' + encodeURIComponent(S.selThread));
    S.thread = r.ok ? await r.json() : null;
    S.races = (S.thread && S.thread.races) || [];
    if (S.raceSel && !S.races.some(x => x.id === S.raceSel)) S.raceSel = null;
    if (!S.raceSel && S.races.length) S.raceSel = S.races[S.races.length - 1].id;
    if (S.raceSeat && !(S.races.find(x => x.id === S.raceSel) || { seats: [] }).seats.some(s => s.seat === S.raceSeat)) S.raceSeat = null;
    const needs = !!(S.thread && ((S.thread.gates || []).some(g => g.status === 'open') || (S.thread.approvals || []).some(a => a.status === 'open') || (S.thread.queue || []).length));
    if (S.detailTab === 'conv' || S.detailTab === 'diff' || S.detailTab === 'repo' || S.detailTab === 'race' || needs || !S.detail || sig(S.thread) !== before) renderDetail(false); else syncFollow();
  } catch (e) {}
}
async function loadGit() {
  const id = S.selThread;
  if (!id) return;
  S.git = null; S.diff = null;
  try {
    const gr = await fetch('/api/workspace/git?thread=' + encodeURIComponent(id));
    S.git = gr.ok ? await gr.json() : { is_git: false, error: '读取 git 信息失败' };
    if (S.git && S.git.is_git) {
      const dr = await fetch('/api/workspace/diff?thread=' + encodeURIComponent(id));
      S.diff = dr.ok ? await dr.json() : { error: '读取 diff 失败' };
      const rr = await fetch('/api/thread/review?thread=' + encodeURIComponent(id));
      S.reviews = rr.ok ? ((await rr.json()).reviews || []) : [];
    } else { S.diff = null; S.reviews = []; }
  } catch (e) { S.git = { is_git: false, error: '读取 git 信息失败' }; }
  renderDetail(false);
}
function reviewKey(path, line, side) { return path + ':' + line + ':' + side; }
const SETUP = { none: '无', pending: '未运行', running: '运行中', ok: '完成', failed: '失败' };
async function runSetup() {
  if (!S.selThread) return;
  try {
    const r = await fetch('/api/workspace/setup', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || 'setup 失败'); return; }
    toast(j.ok ? 'setup 完成' : 'setup 失败：' + (j.failed_command || ''));
    await loadThread();
    renderDetail(false);
  } catch (e) { toast('setup 失败'); }
}
function renderRepo() {
  const th = S.thread;
  if (!th) return '<div class="empty">加载仓库规则…</div>';
  const r = th.repo_rules || {};
  const setup = th.setup_status || 'none';
  const canRun = (r.setup || []).length && setup !== 'running' && th.state !== 'running';
  const list = (title, items) => (items && items.length)
    ? '<div class="row"><span class="k">' + title + '</span><div>' + items.map(x => '<div class="mono">' + esc(x) + '</div>').join('') + '</div></div>'
    : '';
  const envKeys = Object.keys(r.env || {});
  return '<div class="repo">' +
    '<div class="row"><span class="k">仓库</span><span class="mono">' + esc(th.source_repo || '') + '</span></div>' +
    '<div class="row"><span class="k">规则来源</span><span class="mono">' + esc((th.repo_commit || '').slice(0, 12)) + ' · oasis.yaml</span><span class="dim">从基线 commit 读取；agent 改 worktree 里的 oasis.yaml 不影响本轮规则</span></div>' +
    '<div class="row"><span class="k">worktree</span><span class="mono">' + esc(th.worktree_path || '') + '</span></div>' +
    '<div class="row"><span class="k">分支</span><span class="mono">' + esc(th.branch || '') + '</span></div>' +
    '<div class="row"><span class="k">默认 agent</span><span class="mono">' + esc(r.agent || '（按路由）') + '</span></div>' +
    '<div class="row"><span class="k">workspace</span><span class="mono">' + esc(r.workspace_mode || '（继承全局）') + '</span></div>' +
    '<div class="row"><span class="k">setup</span><span class="' + (setup === 'failed' ? 'warn' : setup === 'ok' ? 'ok' : '') + '">' + esc(SETUP[setup] || setup) + '</span>' +
      (canRun ? '<button class="sbtn" id="setup-run" type="button">运行 setup</button>' : '') + '</div>' +
    list('setup 命令', r.setup) +
    (th.setup_output ? '<details><summary>setup 输出</summary><pre>' + esc(th.setup_output) + '</pre></details>' : '') +
    list('archive 命令', r.archive) +
    (envKeys.length ? '<div class="row"><span class="k">env</span><span class="mono">' + envKeys.map(esc).join(', ') + '</span><span class="dim">值不显示</span></div>' : '') +
    list('env_passthrough', r.env_passthrough) +
    list('review.ignore', r.review_ignore) +
    (r.review_instructions ? '<div class="row"><span class="k">评审约定</span><div>' + esc(r.review_instructions) + '</div></div>' : '') +
    '</div>';
}
function renderDiff() {
  const g = S.git;
  if (!g) return '<div class="empty">加载变更…</div>';
  if (g.error) return '<div class="empty">' + esc(g.error) + '</div>';
  if (!g.is_git) return '<div class="empty">这个对话没有绑定 git 仓库</div>';
  const d = S.diff;
  if (!d) return '<div class="empty">读取 diff…</div>';
  if (d.error) return '<div class="empty">' + esc(d.error) + '</div>';
  const byKey = {};
  (S.reviews || []).forEach(r => {
    const k = reviewKey(r.path, r.line, r.side);
    if (!byKey[k]) byKey[k] = [];
    byKey[k].push(r);
  });
  const pendingByKey = {};
  (S.pendingReviews || []).forEach((r, i) => {
    const k = reviewKey(r.path, r.line, r.side);
    if (!pendingByKey[k]) pendingByKey[k] = [];
    pendingByKey[k].push({ r, i });
  });
  const head = '<div class="diffhead"><span>仓库</span><span class="mono" title="' + esc(g.source_repo) + '">' + esc(g.source_repo) + '</span>' +
    '<span>分支</span><span class="mono">' + esc(g.branch) + '</span>' +
    '<span>基线</span><span class="mono">' + esc((g.base_ref || '').slice(0, 12)) + '</span>' +
    '<span>worktree</span><span class="mono" title="' + esc(g.worktree) + '">' + esc(g.worktree) + '</span>' +
    (S.thread && S.thread.repo_commit ? '<span>setup</span><span class="' + (S.thread.setup_status === 'failed' ? 'warn' : '') + '">' + esc(SETUP[S.thread.setup_status] || S.thread.setup_status || '无') + '</span>' : '') + '</div>';
  const bar = '<div class="diffbar"><button class="sbtn" id="rv-submit" type="button"' + (S.pendingReviews.length ? '' : ' disabled') + '>提交评审' + (S.pendingReviews.length ? '（' + S.pendingReviews.length + '）' : '') + '</button>' +
    '<span class="dim">点新增/上下文行右侧的 + 写评论；提交后作为下一轮交给同一个 agent，仍在同一个 worktree。</span></div>';
  const lines = String(d.diff || '').split('\n');
  let oldNo = 0, newNo = 0, cur = '', html = '', sawFile = false;
  const commentsHtml = (path, line, side) => {
    const k = reviewKey(path, line, side);
    let out = '';
    (byKey[k] || []).forEach(r => {
      out += '<div class="rc' + (r.resolved ? ' resolved' : '') + '"><b>' + esc(r.path) + ':' + r.line + '</b> ' + esc(r.body) +
        (r.resolved ? '' : ' <button type="button" data-rv="' + esc(r.id) + '">标为已处理</button>') + '</div>';
    });
    (pendingByKey[k] || []).forEach(x => {
      out += '<div class="rc pending"><b>待提交</b> ' + esc(x.r.body) + ' <button type="button" data-pending="' + x.i + '">移除</button></div>';
    });
    return out;
  };
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    if (line.startsWith('+++ ')) {
      let p = line.slice(4).trim();
      if (p.startsWith('b/')) p = p.slice(2);
      if (p === '/dev/null') continue;
      cur = p; sawFile = true;
      html += '<div class="fl">' + esc(cur) + '</div>';
      continue;
    }
    if (line.startsWith('--- ') || line.startsWith('diff --git ') || line.startsWith('index ') || line.startsWith('new file mode ') || line.startsWith('deleted file mode ') || line.startsWith('similarity index ') || line.startsWith('rename ')) continue;
    if (line.startsWith('@@')) {
      const m = line.match(/^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/);
      if (m) { oldNo = parseInt(m[1], 10); newNo = parseInt(m[2], 10); }
      html += '<div class="dl hunk"><span class="ln"></span><span class="ln"></span><span class="tx">' + esc(line) + '</span><span></span></div>';
      continue;
    }
    if (line === '\\ No newline at end of file') continue;
    if (!cur || !line.length) continue;
    if (line.startsWith('+')) {
      newNo++;
      html += '<div class="dl add"><span class="ln"></span><span class="ln">' + newNo + '</span><span class="tx">' + esc(line.slice(1)) + '</span>' +
        '<button type="button" class="plusln" data-path="' + esc(cur) + '" data-line="' + newNo + '" data-side="new" title="在这行写评论">+</button></div>' +
        commentsHtml(cur, newNo, 'new');
    } else if (line.startsWith('-')) {
      oldNo++;
      html += '<div class="dl del"><span class="ln">' + oldNo + '</span><span class="ln"></span><span class="tx">' + esc(line.slice(1)) + '</span><span></span></div>' +
        commentsHtml(cur, oldNo, 'old');
    } else if (line.startsWith(' ')) {
      oldNo++; newNo++;
      html += '<div class="dl"><span class="ln">' + oldNo + '</span><span class="ln">' + newNo + '</span><span class="tx">' + esc(line.slice(1)) + '</span>' +
        '<button type="button" class="plusln" data-path="' + esc(cur) + '" data-line="' + newNo + '" data-side="new" title="在这行写评论">+</button></div>' +
        commentsHtml(cur, newNo, 'new');
    }
  }
  if (!sawFile) html = '<div class="empty">没有未提交的变更</div>';
  const untracked = (d.untracked && d.untracked.length)
    ? '<div class="untracked"><div><b>未跟踪文件</b></div>' + d.untracked.map(p => '<div class="mono">' + esc(p) + '</div>').join('') + '</div>'
    : '';
  const status = d.status ? '<details class="untracked"><summary>git status --porcelain</summary><pre style="white-space:pre-wrap;margin:6px 0 0;font-size:11px;color:var(--muted)">' + esc(d.status) + '</pre></details>' : '';
  return '<div class="diffwrap">' + head + bar + (d.truncated ? '<div class="trunc">diff 太大，已截断；请直接看 worktree。</div>' : '') +
    '<div class="diff">' + html + '</div>' + untracked + status + '</div>';
}
function raceDiffHtml(text) {
  const lines = String(text || '').split('\n');
  let html = '', oldNo = 0, newNo = 0, sawFile = false;
  lines.forEach(line => {
    if (line.startsWith('diff --git ') || line.startsWith('index ') || line.startsWith('--- ') ||
        line.startsWith('similarity index ') || line.startsWith('rename ')) return;
    if (line.startsWith('+++ ')) { sawFile = true; html += '<div class="fl">' + esc(line.slice(4)) + '</div>'; return; }
    if (line.startsWith('@@')) {
      const m = line.match(/@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/);
      if (m) { oldNo = parseInt(m[1], 10); newNo = parseInt(m[2], 10); }
      html += '<div class="dl hunk"><span class="ln"></span><span class="ln"></span><span class="tx">' + esc(line) + '</span></div>';
      return;
    }
    if (line.startsWith('+')) { newNo++; html += '<div class="dl add"><span class="ln"></span><span class="ln">' + newNo + '</span><span class="tx">' + esc(line.slice(1)) + '</span></div>'; return; }
    if (line.startsWith('-')) { oldNo++; html += '<div class="dl del"><span class="ln">' + oldNo + '</span><span class="ln"></span><span class="tx">' + esc(line.slice(1)) + '</span></div>'; return; }
    if (line.startsWith(' ')) { oldNo++; newNo++; html += '<div class="dl"><span class="ln">' + oldNo + '</span><span class="ln">' + newNo + '</span><span class="tx">' + esc(line.slice(1)) + '</span></div>'; }
  });
  if (!sawFile) html = '<div class="empty">没有未提交的变更</div>';
  return html;
}
function ensureRaceDiff(rid, seat) {
  const key = rid + '|' + seat;
  if (!S.raceDiff[key]) {
    S.raceDiff[key] = { loading: true };
    fetch('/api/thread/race/diff?thread=' + encodeURIComponent(S.selThread) + '&race=' + encodeURIComponent(rid) + '&seat=' + encodeURIComponent(seat))
      .then(r => r.ok ? r.json() : { error: '读取 diff 失败' })
      .then(j => { S.raceDiff[key] = j; if (S.detailTab === 'race') renderDetail(false); })
      .catch(() => { S.raceDiff[key] = { error: '读取 diff 失败' }; renderDetail(false); });
  }
  return S.raceDiff[key];
}
function renderRace() {
  const races = S.races || [];
  if (!races.length) return '<div class="empty">这个对话还没有 race。选「委员会」模式，勾选 2–3 个 agent，再勾选「race」发起。</div>';
  const race = races.find(r => r.id === S.raceSel) || races[races.length - 1];
  if (!race || !race.seats || !race.seats.length) return '<div class="empty">这次 race 没有席位记录</div>';
  const seat = race.seats.find(s => s.seat === S.raceSeat) || race.seats[0];
  const raceTabs = races.length > 1
    ? '<div class="dtabs">' + races.map(r => '<button class="dtab' + (r.id === race.id ? ' on' : '') + '" data-race="' + esc(r.id) + '">' + esc((r.prompt || 'race').slice(0, 18)) + '</button>').join('') + '</div>'
    : '';
  const seatTabs = '<div class="dtabs">' + race.seats.map(s => '<button class="dtab' + (s.seat === seat.seat ? ' on' : '') + '" data-seat="' + esc(s.seat) + '">' + esc(s.seat.replace('（agent）', '')) + ' · ' + esc(s.status) + '</button>').join('') + '</div>';
  const meta = '<div class="racemeta"><span>仓库 <span class="mono">' + esc(race.source_repo || '') + '</span></span>' +
    '<span>基线 <span class="mono">' + esc((race.base_ref || '').slice(0, 12)) + '</span></span>' +
    '<span>席位 <b>' + race.seats.length + '</b></span></div>';
  const warn = '<div class="racewarn">每个席位在自己的 worktree/分支里改；没有自动合并。选一个分支自己 merge，或把 diff 发给 agent 继续。</div>';
  const seatMeta = '<div class="racemeta"><span>分支 <span class="mono">' + esc(seat.branch) + '</span></span>' +
    '<span>worktree <span class="mono">' + esc(seat.worktree) + '</span></span>' +
    '<span>状态 <b>' + esc(seat.status) + '</b></span>' +
    (seat.error ? '<span style="color:var(--err)">' + esc(seat.error) + '</span>' : '') + '</div>';
  const answer = seat.answer ? '<div class="raceans"><div class="h">回答</div><pre>' + esc(seat.answer) + '</pre></div>' : '';
  const dd = ensureRaceDiff(race.id, seat.seat);
  let body;
  if (dd.loading) body = '<div class="empty">读取 diff…</div>';
  else if (dd.error) body = '<div class="empty">' + esc(dd.error) + '</div>';
  else {
    const untracked = (dd.untracked && dd.untracked.length)
      ? '<div class="untracked"><div><b>未跟踪文件</b></div>' + dd.untracked.map(p => '<div class="mono">' + esc(p) + '</div>').join('') + '</div>' : '';
    const status = dd.status_text ? '<details class="untracked"><summary>git status --porcelain</summary><pre style="white-space:pre-wrap;margin:6px 0 0;font-size:11px;color:var(--muted)">' + esc(dd.status_text) + '</pre></details>' : '';
    body = '<div class="diff">' + raceDiffHtml(dd.diff) + '</div>' + (dd.truncated ? '<div class="trunc">diff 太大，已截断；请直接看 worktree。</div>' : '') + untracked + status;
  }
  return '<div class="diffwrap">' + raceTabs + meta + warn + seatTabs + seatMeta + answer + body + '</div>';
}
async function submitReviews() {
  if (!S.selThread || !S.pendingReviews.length) return;
  try {
    const r = await fetch('/api/thread/review', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, comments: S.pendingReviews }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '提交评审失败'); return; }
    S.pendingReviews = [];
    toast('已交给 ' + j.agent + '：同一 worktree、同一会话继续');
    S.dirtyList = true; S.dirtyDetail = true;
    loadGit();
  } catch (e) { toast('提交评审失败'); }
}
async function resolveReview(id) {
  if (!S.selThread || !id) return;
  try {
    const r = await fetch('/api/thread/review/resolve', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, ids: [id] }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '标记失败'); return; }
    S.reviews = j.reviews || [];
    renderDetail(false);
  } catch (e) { toast('标记失败'); }
}
function addReview(path, line, side) {
  const body = window.prompt('评论 ' + path + ':' + line, '');
  if (!body || !body.trim()) return;
  S.pendingReviews.push({ path, line: parseInt(line, 10), side, body: body.trim() });
  renderDetail(false);
}

/* ---------- detail ---------- */
function homeEmpty() {
  return '<div class="empty" style="margin:auto"><div class="desk-hint">选择左侧任务查看路由说明和执行过程<br><span class="dim" style="font-size:12px">快捷键：/ 输入 · j k 切换任务 · [ 任务栏 · \\ 侧栏</span></div><div class="phone-hint">在下方输入，开始一个任务<br><span class="dim">点「任务栏」看以前的对话</span></div></div>';
}
function clearSel(msg) {
  S.sel = null; S.selKey = null; S.selThread = null; S.detail = null; S.thread = null; S.ws = null; S.wsFile = null; S.ext = null; S.extView = null; S.git = null; S.diff = null; S.reviews = []; S.pendingReviews = [];
  $('dbody').innerHTML = msg ? '<div class="empty" style="margin:auto">' + esc(msg) + '</div>' : homeEmpty();
  syncFollow();
}
async function deleteRow(key, quick) {
  const row = rowsAll().find(r => r.key === key);
  if (!row) return;
  const what = row.thread ? '这个对话（' + row.n + ' 轮）' : '这个任务';
  const running = row.status === 'running' ? '正在执行的这一轮会先停掉。\n' : '';
  if (quick) {
    if (!confirm('删除' + what + '？\n' + running + '任务记录不能恢复。产出文件保留。')) return;
  } else if (!confirm('删除' + what + '？\n' + running + '任务记录和对话历史删除后不能恢复。')) return;
  let files = false;
  if (!quick && key === S.selKey && wsId()) {
    const n = S.ws && S.ws.files ? S.ws.files.length : 0;
    files = confirm((n ? '同时删除产出目录里的 ' + n + ' 个文件？' : '同时删除它的工作目录？') + '\n确定＝删除文件，取消＝保留文件');
  }
  try {
    const r = await fetch('/api/thread/delete', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(row.thread ? { id: row.thread, files } : { task: row.key, files }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '删除失败'); return; }
    S.tasks = S.tasks.filter(t => (t.thread || t.id) !== row.key);
    S.threads = S.threads.filter(t => t.id !== row.key);
    const kept = quick || (j.workspaces_kept && j.workspaces_kept.length);
    const branch = j.branches_kept && j.branches_kept.length ? '，未合并分支保留：' + j.branches_kept.join(', ') : '';
    const note = '已删除' + (j.stopped ? '（先停掉了正在执行的一轮）' : '') + (kept ? '，产出文件保留' : '') + branch;
    if (S.selKey === row.key) clearSel(note); else toast(note);
    renderList();
    S.dirtyList = true;
  } catch (e) { toast('删除失败'); }
}
async function deleteSel() { return deleteRow(S.selKey, false); }
async function stopTask(id) {
  try {
    const r = await fetch('/api/feed/cancel', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ id }) });
    const j = await r.json();
    toast(r.ok ? '已发出停止' : (j.error || '停止失败'));
    loadDetail(false);
  } catch (e) { toast('停止失败'); }
}
async function rate(id, rating) {
  try {
    const r = await fetch('/api/feed/rate', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ id, rating }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '评价失败'); return; }
    toast(rating ? '已记录：' + j.executor + ' 在这类任务上共 ' + j.rated + ' 次评价，均分 ' + j.mean : '已撤销评价');
    loadDetail(false);
  } catch (e) { toast('评价失败'); }
}
async function loadDetail(scrollEnd) {
  if (!S.sel) { renderDetail(scrollEnd); return; }
  try {
    const r = await fetch('/api/feed/task?id=' + encodeURIComponent(S.sel));
    if (!r.ok) return;
    S.detail = await r.json();
    renderDetail(scrollEnd);
  } catch (e) {}
}
function partsText(p) {
  if (!p) return '';
  const lat = p.samples ? '均 ' + fmtDur(p.latency_ema_ms) + ' / ' + p.samples + ' 次' : '无耗时记录';
  const fit = p.rated ? p.fit + '（配置 ' + p.fit_static + '，' + p.rated + ' 次评价均 ' + p.rating + '）' : p.fit;
  return '适配 ' + fit + ' · 速度 ' + p.speed + ' · 成本 ' + p.cost + ' · 负载 ' + p.load + ' · ' + lat;
}
function scoreTable(route) {
  const cands = (route && route.candidates) || [];
  const rej = (route && route.rejected) || [];
  if (!cands.length && !rej.length) return '';
  const max = Math.max(1, ...cands.map(c => c.score || 0));
  const rows = cands.map(c => '<tr><td class="mono">' + esc(c.name) + (c.name === route.chosen ? ' <span class="pill ok">选中</span>' : '') +
    '</td><td><div class="bar"><i style="width:' + Math.round(100 * (c.score || 0) / max) + '%"></i></div></td><td class="num">' + c.score + '</td><td class="dim">' + partsText(c.parts) + '</td></tr>').join('') +
    rej.map(r => '<tr><td class="mono dim">' + esc(r.name) + '</td><td colspan="3" class="dim">' + esc(REASON[r.reason] || r.reason) + '</td></tr>').join('');
  return '<details><summary>候选与评分（' + cands.length + ' 个候选，' + rej.length + ' 个排除）</summary><table class="ctable">' + rows + '</table></details>';
}
const REASON = { unknown_account: '未在配置中', disabled: '已停用', model_not_served: '不提供所需模型', context_too_small: '上下文不够', budget_exhausted: '预算用完', daily_limit_reached: '今日次数用完', quota_parked: '额度暂停中', circuit_open: '熔断中', rpm_exhausted: '每分钟限额满', concurrency_limit: '并发已满' };

const ST = { running: '进行中', ok: '完成', done: '完成', failed: '失败', cancelled: '已停止', interrupted: '已中断', waiting_input: '需要你', waiting_approval: '待批准', queued: '排队中', idle: '空闲' };
function syncFollow() {
  if (S.ext) {
    const s = S.ext;
    const meta = EXT[s.agent] || { name: s.agent, agent: '' };
    const dir = (s.project || '').startsWith('/');
    const desktop = s.resumable === false;
    $('followbar').classList.add('on');
    $('follow-go').disabled = !!s.running || desktop || !meta.agent || !dir;
    $('follow-hint').textContent = s.running
      ? meta.name + ' 还在自己那边跑。这里看进度；它停下来之后，可以在 Oasis 里接着做'
      : desktop
      ? '这条会话是 ' + meta.name + ' 桌面端开的，回复要在它自己的窗口里输入'
      : '接着交给 ' + meta.name + '：在原来的目录里续接它的会话';
    return;
  }
  const id = S.selThread;
  $('followbar').classList.toggle('on', !!id);
  if (!id) return;
  const row = threadRow(id);
  const th = S.thread;
  const gate = th && th.gates ? th.gates.find(g => g.status === 'open') : null;
  const approval = th && th.approvals ? th.approvals.find(a => a.status === 'open') : null;
  const running = !!(row && (row.status === 'running' || row.status === 'queued'));
  $('follow-go').disabled = false;
  const who = row && row.executor ? row.executor : '';
  $('follow-hint').textContent = approval ? 'agent 在等你批准上面的操作；批准或拒绝后这一轮继续' :
    gate ? 'agent 在等你回答上面的问题；也可以先发一条消息，它会排队等这轮结束' :
    running ? '当前轮还在跑：发送会排队，等它结束后自动执行' :
    row && row.mode === 'agent' ? '继续交给 agent ' + who + '：续接它自己的会话，它记得之前做过什么' :
    row && row.mode === 'committee' ? '继续由同一组委员会成员作答，带上前面的对话' :
    '继续对话：带上前面 ' + (row ? row.n : '') + ' 轮内容' + (who ? '，优先由 ' + who + ' 回答' : '');
}
function mdHtml(text) {
  const parts = String(text).split(/```[^\n]*\n?/);
  return parts.map((p, i) => i % 2 ? '<pre>' + esc(p) + '</pre>' : esc(p).replace(/`([^`\n]+)`/g, '<code>$1</code>').replace(/\*\*([^*\n]+)\*\*/g, '<b>$1</b>')).join('');
}
function renderConversation(d) {
  const turns = S.thread ? S.thread.turns.map(x => Object.assign({}, x)) : [];
  const row = S.selThread ? threadRow(S.selThread) : null;
  (row ? row.tasks : []).forEach(t => {
    const hit = turns.find(x => x.request_id === t.id);
    if (hit) hit.inFeed = true;
    else turns.push({ request_id: t.id, prompt: (d && d.id === t.id) ? d.prompt : t.title, answer: '', executor: t.executor, status: t.status, live: true, inFeed: true });
  });
  if (!turns.length) return '<div class="empty">加载对话…</div>';
  return turns.map((x, i) => {
    let answer = x.answer;
    if (x.live) { const ref = S.refs[x.request_id]; answer = (ref && S.localAnswers[ref]) || (d && d.id === x.request_id ? d.answer : ''); }
    return '<div class="turnblk"><div class="meta"><b style="color:var(--text)">第 ' + (i + 1) + ' 轮</b><span class="pill ' + x.status + '">' + (ST[x.status] || x.status) + '</span>' +
      '<span class="mono">' + esc(x.executor || '–') + '</span>' +
      (x.inFeed ? '<span class="more" style="margin-left:auto" onclick="selectTurn(\'' + esc(x.request_id) + '\')">查看执行过程</span>' : '') + '</div>' +
      '<div class="q">' + esc(x.prompt || '') + '</div>' +
      '<div class="a">' + (answer ? mdHtml(answer) : '<span class="dim">' + (x.status === 'running' ? '进行中…' : '没有输出') + '</span>') + '</div></div>';
  }).join('');
}
async function loadExternal(scrollEnd) {
  const s = S.ext;
  if (!s) return;
  try {
    const off = Math.max(0, S.extOffset || 0);
    const r = await fetch('/api/activity/session?agent=' + encodeURIComponent(s.agent) + '&id=' + encodeURIComponent(s.session_id) + '&offset=' + off + '&limit=65536');
    const j = await r.json();
    if (S.ext && S.ext.agent === s.agent && S.ext.session_id === s.session_id) {
      S.extView = r.ok ? j : { error: j.error || '读不到这段会话' };
      renderExternal(scrollEnd);
    }
  } catch (e) {
    if (S.ext && S.ext.session_id === s.session_id) { S.extView = { error: '读不到这段会话' }; renderExternal(scrollEnd); }
  }
}
function renderExternal(scrollEnd) {
  const s = S.ext;
  if (!s) return;
  syncFollow();
  const box = $('dbody');
  const prev = box.querySelector('.scroll');
  const keepTop = prev ? prev.scrollTop : 0;
  const meta = EXT[s.agent] || { name: s.agent };
  const view = S.extView;
  const text = view && view.text ? view.text : (s.last_excerpt || '');
  const resumeCmd = (view && view.resume_command) || s.resume_command || '';
  const pager = view && (view.has_more_before || view.has_more_after)
    ? '<div class="dim" style="margin-top:8px;display:flex;gap:8px;align-items:center;flex-wrap:wrap">' +
      (view.has_more_before ? '<button class="sbtn" id="ext-earlier" type="button">载入更早</button>' : '') +
      (view.has_more_after ? '<button class="sbtn" id="ext-later" type="button">载入更多</button>' : '') +
      '<span>第 ' + ((view.offset || 0) + 1) + '–' + ((view.offset || 0) + (view.text || '').length) + ' / ' + view.total + ' 字节</span></div>'
    : '';
  const body = !view ? '<div class="empty">读取会话…</div>' :
    view.error ? '<div class="empty">' + esc(view.error) + '</div>' :
    text ? '<pre style="white-space:pre-wrap;font-size:13px;line-height:1.65;margin:0">' + esc(text) + '</pre>' +
      (view.source_truncated ? '<div class="dim" style="margin-top:8px">源文件超过 512 KB，只读取末尾一段</div>' : '') + pager :
    '<div class="empty">这段会话还没有可读的正文。项目和状态在上面。</div>';
  box.innerHTML =
    '<div class="dhead"><div class="dtitle">' + (esc((s.last_excerpt || '').trim()) || esc((s.project || '').split('/').filter(Boolean).pop() || '外部会话')) + '</div>' +
    '<div class="chips"><span class="pill ' + (s.running ? 'running' : 'ok') + '">' + (s.running ? '进行中' : '最近') + '</span>' +
    '<span class="tag agent">' + esc(meta.name) + '</span>' +
    '<span class="mono dim" style="cursor:pointer" id="ext-path" title="复制项目目录">' + esc(s.project || '') + '</span>' +
    '<button class="sbtn" id="ext-refresh" type="button">刷新进度</button>' +
    (resumeCmd ? '<button class="sbtn" id="ext-resume-cmd" type="button" title="' + esc(resumeCmd) + '">复制 resume 命令</button>' : '') +
    '</div>' +
    '<div class="route"><span class="k">来源</span><div>这是 ' + esc(meta.name) + ' 自己的会话。Oasis 在这里看进度；下面的输入会用同一个会话接着做，不会停掉它现在的进程。' +
    (resumeCmd ? ' 也可以复制 resume 命令，在终端里直接回到这段会话。' : '') + '</div></div></div>' +
    '<div class="scroll">' + body + '</div>';
  if ($('ext-path')) $('ext-path').onclick = () => copy(s.project || '');
  if ($('ext-refresh')) $('ext-refresh').onclick = () => loadExternal(false);
  if ($('ext-resume-cmd')) $('ext-resume-cmd').onclick = () => copy(resumeCmd);
  if ($('ext-earlier')) $('ext-earlier').onclick = () => { S.extOffset = Math.max(0, (view.offset || 0) - 65536); loadExternal(false); };
  if ($('ext-later')) $('ext-later').onclick = () => { S.extOffset = (view.offset || 0) + (view.text || '').length; loadExternal(false); };
  const sc = box.querySelector('.scroll');
  if (sc) sc.scrollTop = scrollEnd ? sc.scrollHeight : keepTop;
}
function wireReviewControls(box) {
  box.querySelectorAll('.plusln').forEach(b => b.onclick = () => addReview(b.dataset.path, b.dataset.line, b.dataset.side));
  if ($('rv-submit')) $('rv-submit').onclick = submitReviews;
  box.querySelectorAll('[data-rv]').forEach(b => b.onclick = () => resolveReview(b.dataset.rv));
  box.querySelectorAll('[data-pending]').forEach(b => b.onclick = () => { S.pendingReviews.splice(parseInt(b.dataset.pending, 10), 1); renderDetail(false); });
}
function openGateOf(th) {
  return th && th.gates ? th.gates.find(g => g.status === 'open') : null;
}
function gateBanner(th) {
  const g = openGateOf(th);
  if (!g) return '';
  const opts = (g.options || []).map(o =>
    '<button type="button" data-gate-opt="' + esc(o) + '">' + esc(o) + '</button>').join('');
  return '<div class="gatebox" data-gate="' + esc(g.id) + '">' +
    '<div class="gh">需要你回答 · ' + esc(g.asked_by || 'agent') + '</div>' +
    '<div class="gq">' + esc(g.question) + '</div>' +
    (opts ? '<div class="gateopts">' + opts + '</div>' : '') +
    '<textarea id="gate-answer" rows="3" placeholder="写下回答；回答会作为下一轮交给同一个 agent"></textarea>' +
    '<div class="gbar"><button class="sbtn" id="gate-send" data-gate="' + esc(g.id) + '">回答并继续</button>' +
    '<button class="sbtn" id="gate-cancel" data-gate="' + esc(g.id) + '">忽略这个问题</button>' +
    '<span class="dim">首个回答生效；有 CLI 会话就续接，否则带上 transcript</span></div></div>';
}
function openApprovalOf(th) {
  return th && th.approvals ? th.approvals.find(a => a.status === 'open') : null;
}
function approvalBanner(th) {
  const a = openApprovalOf(th);
  if (!a) return '';
  const detail = a.summary || a.input || '';
  return '<div class="gatebox" data-approval="' + esc(a.id) + '">' +
    '<div class="gh">需要你批准 · ' + esc(a.agent || 'agent') + '</div>' +
    '<div class="gq"><b class="mono">' + esc(a.tool || '') + '</b>' +
    (detail ? '<pre class="gpre">' + esc(detail) + '</pre>' : '') + '</div>' +
    '<textarea id="approval-reason" rows="2" placeholder="拒绝原因（可选，会写进审计）"></textarea>' +
    '<div class="gbar"><button class="sbtn" id="approval-allow" data-approval="' + esc(a.id) + '">允许一次</button>' +
    '<button class="sbtn" id="approval-deny" data-approval="' + esc(a.id) + '">拒绝</button>' +
    '<span class="dim">只对这一次工具调用生效；超时会自动拒绝</span></div></div>';
}
async function decideApproval(approvalId, decision) {
  const ta = $('approval-reason');
  const reason = ta ? ta.value.trim() : '';
  try {
    const r = await fetch('/api/approval/decide', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, approval: approvalId, decision, reason }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '提交失败'); return; }
    toast(decision === 'allow' ? '已允许，agent 继续' : '已拒绝，agent 收到原因');
    S.dirtyList = true;
    await loadThread();
    renderDetail(false);
    setTimeout(() => loadDetail(false), 350);
  } catch (e) { toast('提交失败'); }
}
function queueHtml(th) {
  const q = th && th.queue ? th.queue : [];
  if (!q.length) return '';
  return '<div class="qlist"><div><b>排队 ' + q.length + ' 条</b> <span class="dim">当前轮结束后按顺序执行</span></div>' +
    q.map(x => '<div class="qi"><span class="qt" title="' + esc(x.prompt) + '">' + esc(x.prompt) + '</span>' +
      '<button type="button" data-qrm="' + esc(x.id) + '" title="移除这条排队消息">移除</button></div>').join('') + '</div>';
}
async function answerGate(gateId) {
  const ta = $('gate-answer');
  const answer = ta ? ta.value.trim() : '';
  if (!answer) { toast('先写回答'); if (ta) ta.focus(); return; }
  try {
    const r = await fetch('/api/gate/answer', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, gate: gateId, answer }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '回答失败'); return; }
    toast(j.resumed ? '已回答，agent 继续' : '已回答，送进 agent 的收件箱');
    S.dirtyList = true;
    await loadThread();
    renderDetail(false);
    if (j.resumed) setTimeout(() => loadDetail(false), 350);
  } catch (e) { toast('回答失败'); }
}
async function cancelGate(gateId) {
  try {
    const r = await fetch('/api/gate/cancel', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, gate: gateId }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '取消失败'); return; }
    toast('已忽略这个问题');
    S.dirtyList = true;
    await loadThread();
    renderDetail(false);
  } catch (e) { toast('取消失败'); }
}
async function removeQueued(id) {
  try {
    const r = await fetch('/api/thread/queue/remove', { method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ thread: S.selThread, id }) });
    const j = await r.json();
    if (!r.ok) { toast(j.error || '移除失败'); return; }
    toast('已移除');
    await loadThread();
    renderDetail(false);
  } catch (e) { toast('移除失败'); }
}
function wireGateControls(box) {
  box.querySelectorAll('[data-gate-opt]').forEach(b => b.onclick = () => {
    const ta = $('gate-answer');
    if (ta) { ta.value = b.dataset.gateOpt; ta.focus(); }
  });
  if ($('gate-send')) $('gate-send').onclick = () => answerGate($('gate-send').dataset.gate);
  if ($('gate-cancel')) $('gate-cancel').onclick = () => cancelGate($('gate-cancel').dataset.gate);
  if ($('approval-allow')) $('approval-allow').onclick = () => decideApproval($('approval-allow').dataset.approval, 'allow');
  if ($('approval-deny')) $('approval-deny').onclick = () => decideApproval($('approval-deny').dataset.approval, 'deny');
  box.querySelectorAll('[data-qrm]').forEach(b => b.onclick = () => removeQueued(b.dataset.qrm));
}
function renderDetail(scrollEnd) {
  if (S.ext) { renderExternal(scrollEnd); return; }
  const d = S.detail;
  const box = $('dbody');
  syncFollow();
  if (!d) {
    if (!S.selThread) return;
    const th = S.thread;
    const saved = th && th.turns ? th.turns.map(x => x.answer || '').filter(Boolean).join('\n\n') : '';
    const gitThread = !!(th && (th.worktree_path || th.source_repo));
    const repoThread = !!(th && th.repo_commit);
    const hasRace = !!(S.races && S.races.length);
    S.pdfTitle = (th && th.title) || 'Oasis';
    S.pdfText = saved;
    if (!isPhone() || !saved) S.detailTab = S.detailTab === 'files' ? 'conv' : S.detailTab;
    if (!gitThread && S.detailTab === 'diff') S.detailTab = 'conv';
    if (!repoThread && S.detailTab === 'repo') S.detailTab = 'conv';
    if (!hasRace && S.detailTab === 'race') S.detailTab = 'conv';
    if (S.detailTab === 'diff' && !S.git) setTimeout(loadGit, 0);
    const onFiles = isPhone() && S.detailTab === 'files' && !!saved;
    const onDiff = S.detailTab === 'diff';
    const onRace = S.detailTab === 'race';
    const onRepo = S.detailTab === 'repo';
    const showTabs = (isPhone() && saved) || gitThread || repoThread || hasRace;
    const tabs = showTabs ? '<div class="dtabs">' +
      '<button class="dtab' + (S.detailTab === 'conv' || (!onFiles && !onDiff && !onRace && !onRepo) ? ' on' : '') + '" data-t="conv">对话</button>' +
      (saved ? '<button class="dtab' + (onFiles ? ' on' : '') + '" data-t="files">产出</button>' : '') +
      (gitThread ? '<button class="dtab' + (onDiff ? ' on' : '') + '" data-t="diff">变更</button>' : '') +
      (repoThread ? '<button class="dtab' + (onRepo ? ' on' : '') + '" data-t="repo">配置</button>' : '') +
      (hasRace ? '<button class="dtab' + (onRace ? ' on' : '') + '" data-t="race">对比</button>' : '') + '</div>' : '';
    box.innerHTML = '<div class="dhead"><div class="dtitle">' + esc(th ? th.title : '加载…') + '</div><div class="chips"><span>历史对话（网关重启前的记录，执行过程未保存）</span>' +
      (th ? '<span><b>' + th.turns.length + '</b> 轮</span>' : '') + '<span class="mono dim">' + esc(S.selThread) + '</span>' +
      '<button class="delbtn" id="del-btn" title="删除这个对话；可选是否同时删除产出文件">删除</button></div></div>' + tabs +
      approvalBanner(th) + gateBanner(th) + queueHtml(th) +
      '<div class="scroll">' + (onRace ? renderRace() : onDiff ? renderDiff() : onRepo ? renderRepo() : onFiles ? pdfBar() : (saved && !isPhone() ? pdfBar() : '') + renderConversation(null)) + '</div>';
    $('del-btn').onclick = deleteSel;
    if ($('pdf-btn')) $('pdf-btn').onclick = downloadPdf;
    box.querySelectorAll('.dtab').forEach(b => b.onclick = () => {
      if (b.dataset.race) { S.raceSel = b.dataset.race; S.raceSeat = null; renderDetail(false); return; }
      if (b.dataset.seat) { S.raceSeat = b.dataset.seat; renderDetail(false); return; }
      S.detailTab = b.dataset.t; renderDetail(false);
    });
    wireReviewControls(box);
    wireGateControls(box);
    if ($('setup-run')) $('setup-run').onclick = runSetup;
    const sc0 = box.querySelector('.scroll'); if (sc0 && scrollEnd) sc0.scrollTop = sc0.scrollHeight;
    return;
  }
  const prevScroll = box.querySelector('.scroll');
  const atBottom = prevScroll ? (prevScroll.scrollHeight - prevScroll.scrollTop - prevScroll.clientHeight < 40) : true;
  const keepTop = prevScroll ? prevScroll.scrollTop : 0;
  const stTxt = ST[d.status] || d.status;
  const state = (S.thread && S.thread.state) || d.status;
  const stateTxt = ST[state] || state;
  const tts = S.selThread ? ((threadRow(S.selThread) || { tasks: [] }).tasks) : [];
  const nTurns = Math.max(tts.length, S.thread ? S.thread.turns.length : 0);
  if (S.detailTab === 'conv' && nTurns < 2) S.detailTab = 'trace';
  const gitThread = !!(S.thread && (S.thread.worktree_path || S.thread.source_repo));
  const repoThread = !!(S.thread && S.thread.repo_commit);
  const hasRace = !!(S.races && S.races.length);
  if (!gitThread && S.detailTab === 'diff') S.detailTab = 'trace';
  if (!repoThread && S.detailTab === 'repo') S.detailTab = 'trace';
  if (!hasRace && S.detailTab === 'race') S.detailTab = 'trace';
  if (S.detailTab === 'diff' && !S.git) setTimeout(loadGit, 0);
  const ws = wsId();
  const ref = S.refs[d.id];
  const answer = (ref && S.localAnswers[ref]) || d.answer || '';
  S.pdfTitle = d.title || d.prompt || 'Oasis';
  S.pdfText = answer;
  if (S.detailTab === 'files' && !ws && !(isPhone() && answer)) S.detailTab = 'trace';
  if (ws && (!S.ws || S.ws.id !== ws)) { S.ws = { id: ws, loading: true }; setTimeout(() => loadWorkspace(ws), 0); }
  const turnsHtml = tts.length > 1 ? '<div class="turns">轮次' + tts.map(t => '<button class="' + (t.id === d.id ? 'on ' : '') + t.status + '" title="' + esc(t.title) + '" onclick="selectTurn(\'' + esc(t.id) + '\')">' + (t.turn || '?') + '</button>').join('') + '</div>' : '';
  const nSteps = (d.timeline || []).filter(e => e.kind === 'step' && (e.step === 'tool')).length;
  box.innerHTML =
    '<div class="dhead">' +
      '<div class="dtitle">' + (esc(d.title) || '<span class="dim">（无标题）</span>') + '</div>' +
      '<div class="chips"><span class="pill ' + state + '">' + stateTxt + '</span>' +
        (state !== d.status ? '<span class="dim">这一轮 ' + stTxt + '</span>' : '') +
        (d.turn > 1 ? '<span>第 <b>' + d.turn + '</b> 轮</span>' : '') +
        (S.thread && S.thread.queue && S.thread.queue.length ? '<span>排队 <b>' + S.thread.queue.length + '</b> 条</span>' : '') +
        '<span>执行 <b class="mono">' + esc(d.executor || '–') + '</b></span>' +
        '<span>' + (d.mode === 'agent' ? 'Agent' : d.mode === 'committee' ? '委员会' : '问答') + ' · ' + esc(CAT[d.category] || d.category || '通用') + '</span>' +
        '<span>耗时 <b>' + fmtDur(d.duration_ms) + '</b></span>' +
        (nSteps ? '<span>工具 <b>' + nSteps + '</b> 次</span>' : '') +
        (d.workdir ? '<span class="mono dim" style="cursor:pointer" id="wd-chip" title="复制 agent 的工作目录：' + esc(d.workdir) + '">📁 ' + esc(d.workspace || d.workdir.split('/').pop()) + '</span>' : '') +
        '<span>来源 ' + esc(SRC[d.source] || d.source) + '</span>' +
        '<span class="mono dim" style="cursor:pointer" title="复制 request id" onclick="copy(\'' + esc(d.id) + '\')">' + esc(d.id) + '</span>' +
        (d.review_score ? '<span title="' + esc((d.reviewer || '') + '：' + (d.review_reason || '')) + '">抽检 <b>' + d.review_score + '/5</b></span>' : '') +
        '<button class="delbtn" id="del-btn" title="删除这个对话和它的任务记录；可选是否同时删除产出文件">删除</button>' +
        (d.status === 'running' ? '<button class="stopbtn" title="结束这个任务：杀掉 agent 进程 / 放弃等待上游，不换下一个候选，也不扣执行者的健康分" onclick="stopTask(\'' + esc(d.id) + '\')">■ 停止</button>' : '') +
        (d.status === 'ok' && d.executor ? '<span class="rate" title="你的评价会计入 ' + esc(d.executor) + ' 在这类任务上的质量分，影响以后的路由">' +
          '<button class="' + (d.user_rating > 0 ? 'on' : '') + '" onclick="rate(\'' + esc(d.id) + '\',' + (d.user_rating > 0 ? 0 : 1) + ')">👍</button>' +
          '<button class="' + (d.user_rating < 0 ? 'on' : '') + '" onclick="rate(\'' + esc(d.id) + '\',' + (d.user_rating < 0 ? 0 : -1) + ')">👎</button></span>' : '') +
        '</div>' +
      turnsHtml +
      (d.route_summary ? '<div class="route routecard' + (S.routeFold ? ' fold' : '') + '"><span class="k tog" id="route-tog" title="' + (S.routeFold ? '展开' : '收起') + '路由说明（g）">' + (S.routeFold ? '▸' : '▾') + ' 路由</span><div class="rs" style="min-width:0">' + esc(d.route_summary) + scoreTable(d.route) + '</div></div>' : '') +
      (d.quota_until_ms ? '<div class="route" style="border-color:rgba(210,153,34,.4)"><span class="k" style="color:var(--warn)">额度</span><div>' + (d.quota_known ? 'agent 报告额度用完，预计 ' + esc(fmtClock(d.quota_until_ms)) + ' 在同一会话自动续跑' : 'agent 报告额度用完，但没有给出可识别的重置时间；可在诊断页手动解除') + '</div></div>' : '') +
      (d.status === 'failed' && d.error ? '<div class="route" style="border-color:rgba(248,81,73,.4)"><span class="k" style="color:var(--err)">失败</span><div>' + esc(d.error) + '</div></div>' : '') +
    '</div>' +
    '<div class="dtabs"><button class="dtab' + (S.detailTab === 'trace' ? ' on' : '') + '" data-t="trace">执行过程</button>' +
      '<button class="dtab' + (S.detailTab === 'answer' ? ' on' : '') + '" data-t="answer">输出</button>' +
      (nTurns > 1 ? '<button class="dtab' + (S.detailTab === 'conv' ? ' on' : '') + '" data-t="conv">对话 · ' + nTurns + ' 轮</button>' : '') +
      (ws || (isPhone() && answer) ? '<button class="dtab' + (S.detailTab === 'files' ? ' on' : '') + '" data-t="files">产出' + (S.ws && S.ws.id === ws && S.ws.files ? ' · ' + S.ws.files.length : '') + '</button>' : '') +
      (gitThread ? '<button class="dtab' + (S.detailTab === 'diff' ? ' on' : '') + '" data-t="diff">变更</button>' : '') +
      (repoThread ? '<button class="dtab' + (S.detailTab === 'repo' ? ' on' : '') + '" data-t="repo">配置</button>' : '') +
      (hasRace ? '<button class="dtab' + (S.detailTab === 'race' ? ' on' : '') + '" data-t="race">对比</button>' : '') + '</div>' +
    approvalBanner(S.thread) + gateBanner(S.thread) + queueHtml(S.thread) +
    '<div class="scroll">' + (S.detailTab === 'trace' ? renderTimeline(d) : S.detailTab === 'conv' ? renderConversation(d) : S.detailTab === 'diff' ? renderDiff() : S.detailTab === 'repo' ? renderRepo() : S.detailTab === 'race' ? renderRace() : S.detailTab === 'files' ? renderFiles() : renderAnswer(answer, d)) + '</div>';
  if ($('route-tog')) $('route-tog').onclick = toggleRoute;
  if ($('del-btn')) $('del-btn').onclick = deleteSel;
  if ($('wd-chip')) $('wd-chip').onclick = () => copy(d.workdir);
  if ($('ws-copy')) $('ws-copy').onclick = () => copy(S.ws.dir);
  if ($('ws-reload')) $('ws-reload').onclick = () => loadWorkspace(S.ws.id);
  if ($('ws-close')) $('ws-close').onclick = () => { S.wsFile = null; renderDetail(false); };
  box.querySelectorAll('.files .f').forEach(el => el.onclick = () => openFile(el.dataset.p));
  box.querySelectorAll('.dtab').forEach(b => b.onclick = () => {
    if (b.dataset.race) { S.raceSel = b.dataset.race; S.raceSeat = null; renderDetail(false); return; }
    if (b.dataset.seat) { S.raceSeat = b.dataset.seat; renderDetail(false); return; }
    S.detailTab = b.dataset.t; if (S.detailTab === 'conv') loadThread(); renderDetail(S.detailTab === 'trace' || S.detailTab === 'conv');
  });
  wireReviewControls(box);
  wireGateControls(box);
  if ($('setup-run')) $('setup-run').onclick = runSetup;
  if ($('pdf-btn')) $('pdf-btn').onclick = downloadPdf;
  box.querySelectorAll('.tool .h').forEach(h => h.onclick = () => {
    const el = h.parentElement; el.classList.toggle('open');
    if (el.classList.contains('open')) S.openTools.add(el.dataset.id); else S.openTools.delete(el.dataset.id);
  });
  box.querySelectorAll('.more').forEach(m => m.onclick = () => {
    const c = m.previousElementSibling; c.classList.toggle('open');
    if (c.classList.contains('open')) S.openText.add(m.dataset.k); else S.openText.delete(m.dataset.k);
    m.textContent = c.classList.contains('open') ? '收起' : '展开';
  });
  box.querySelectorAll('.clamp').forEach(c => {
    const m = c.nextElementSibling;
    if (m && m.classList.contains('more') && !c.classList.contains('open') && c.scrollHeight <= c.clientHeight + 2) m.remove();
  });
  const sc = box.querySelector('.scroll');
  if (sc) sc.scrollTop = (scrollEnd || (atBottom && d.status === 'running')) ? sc.scrollHeight : keepTop;
}
function toggleRoute() {
  S.routeFold = !S.routeFold;
  localStorage.setItem('oasis_route_fold', S.routeFold ? '1' : '0');
  renderDetail(false);
}
function renderAnswer(answer, d) {
  if (!answer) {
    return '<div class="empty">' + (d.status === 'running' ? '等待输出…' :
      '没有输出') + '</div>';
  }
  return (isPhone() ? '' : pdfBar()) + '<div class="answer">' + mdHtml(answer) + '</div>';
}
function pdfName(title) {
  const base = String(title || 'oasis').replace(/[\\/:*?"<>|\n\r]+/g, ' ').replace(/\s+/g, ' ').trim().slice(0, 60) || 'oasis';
  return base + '.pdf';
}
function wrapPdfLines(ctx, text, maxW) {
  const lines = [];
  String(text || '').split('\n').forEach(para => {
    let line = '';
    for (const ch of para) {
      const trial = line + ch;
      if (line && ctx.measureText(trial).width > maxW) { lines.push(line); line = ch; }
      else line = trial;
    }
    lines.push(line);
  });
  return lines;
}
async function buildPdf(title, text) {
  const pageW = 595, pageH = 842, margin = 42, scale = 2;
  const font = '14px -apple-system, "PingFang SC", "Songti SC", sans-serif';
  const titleFont = '600 18px -apple-system, "PingFang SC", "Songti SC", sans-serif';
  const pages = [];
  let canvas, ctx, y;
  function newPage() {
    if (canvas) pages.push(canvas);
    canvas = document.createElement('canvas');
    canvas.width = pageW * scale;
    canvas.height = pageH * scale;
    ctx = canvas.getContext('2d');
    ctx.fillStyle = '#ffffff';
    ctx.fillRect(0, 0, canvas.width, canvas.height);
    ctx.fillStyle = '#1a1d24';
    y = margin * scale;
  }
  function drawBlock(value, isTitle) {
    ctx.font = isTitle ? titleFont : font;
    const size = isTitle ? 18 * scale : 14 * scale;
    const lh = isTitle ? 28 * scale : 22 * scale;
    const maxW = (pageW - margin * 2) * scale;
    wrapPdfLines(ctx, value, maxW).forEach(ln => {
      if (y + lh > (pageH - margin) * scale) newPage();
      ctx.font = isTitle ? titleFont : font;
      ctx.fillStyle = '#1a1d24';
      ctx.fillText(ln, margin * scale, y + size);
      y += lh;
    });
    y += isTitle ? 12 * scale : 0;
  }
  newPage();
  if (title) drawBlock(title, true);
  drawBlock(text, false);
  pages.push(canvas);
  const images = [];
  for (const c of pages) {
    const blob = await new Promise(res => c.toBlob(res, 'image/jpeg', 0.92));
    images.push(new Uint8Array(await blob.arrayBuffer()));
  }
  return pdfFromJpegs(images, pageW, pageH);
}
function pdfFromJpegs(images, pageW, pageH) {
  const enc = new TextEncoder();
  const n = images.length;
  const objs = [null];
  const add = body => objs.push(typeof body === 'string' ? enc.encode(body) : body);
  add('<< /Type /Catalog /Pages 2 0 R >>');
  add('<< /Type /Pages /Kids [' + images.map((_, i) => (3 + i * 3) + ' 0 R').join(' ') + '] /Count ' + n + ' >>');
  images.forEach((img, i) => {
    const pageId = 3 + i * 3;
    add('<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ' + pageW + ' ' + pageH + '] /Contents ' + (pageId + 1) + ' 0 R /Resources << /XObject << /Im0 ' + (pageId + 2) + ' 0 R >> >> >>');
    const draw = 'q ' + pageW + ' 0 0 ' + pageH + ' 0 0 cm /Im0 Do Q';
    add('<< /Length ' + draw.length + ' >>\nstream\n' + draw + '\nendstream');
    const head = enc.encode('<< /Type /XObject /Subtype /Image /Width ' + (pageW * 2) + ' /Height ' + (pageH * 2) + ' /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /Length ' + img.length + ' >>\nstream\n');
    const tail = enc.encode('\nendstream');
    const body = new Uint8Array(head.length + img.length + tail.length);
    body.set(head, 0); body.set(img, head.length); body.set(tail, head.length + img.length);
    add(body);
  });
  const chunks = [enc.encode('%PDF-1.4\n')];
  let offset = chunks[0].length;
  const xref = [0];
  for (let i = 1; i < objs.length; i++) {
    xref.push(offset);
    const head = enc.encode(i + ' 0 obj\n');
    const tail = enc.encode('\nendobj\n');
    offset += head.length + objs[i].length + tail.length;
    chunks.push(head, objs[i], tail);
  }
  chunks.push(enc.encode('xref\n0 ' + objs.length + '\n0000000000 65535 f \n' +
    xref.slice(1).map(o => String(o).padStart(10, '0') + ' 00000 n \n').join('') +
    'trailer\n<< /Size ' + objs.length + ' /Root 1 0 R >>\nstartxref\n' + offset + '\n%%EOF'));
  const total = chunks.reduce((s, c) => s + c.length, 0);
  const out = new Uint8Array(total);
  let p = 0;
  for (const c of chunks) { out.set(c, p); p += c.length; }
  return new Blob([out], { type: 'application/pdf' });
}
async function downloadPdf() {
  const btn = $('pdf-btn');
  if (!S.pdfText) { toast('没有可导出的输出'); return; }
  if (btn) { btn.disabled = true; btn.textContent = '生成中…'; }
  try {
    const blob = await buildPdf(S.pdfTitle, S.pdfText);
    const name = pdfName(S.pdfTitle);
    const file = new File([blob], name, { type: 'application/pdf' });
    if (isPhone() && navigator.canShare && navigator.canShare({ files: [file] })) {
      await navigator.share({ files: [file], title: S.pdfTitle || name });
    } else {
      const a = document.createElement('a');
      a.href = URL.createObjectURL(blob);
      a.download = name;
      document.body.appendChild(a);
      a.click();
      a.remove();
      setTimeout(() => URL.revokeObjectURL(a.href), 8000);
    }
    toast('PDF 已生成');
  } catch (e) {
    if (!(e && e.name === 'AbortError')) toast('PDF 生成失败');
  } finally {
    const b = $('pdf-btn');
    if (b) { b.disabled = false; b.textContent = '生成 PDF'; }
  }
}
function clampText(text, key) {
  const open = S.openText.has(key);
  return '<div class="clamp' + (open ? ' open' : '') + '">' + esc(text) + '</div><span class="more" data-k="' + esc(key) + '">' + (open ? '收起' : '展开') + '</span>';
}
function renderTimeline(d) {
  const tl = d.timeline || [];
  if (!tl.length) return '<div class="empty">等待事件…</div>';
  const results = {};
  tl.forEach(e => { if (e.kind === 'step' && e.step === 'tool_result' && e.id) results[e.id] = e; });
  const toolIds = new Set(tl.filter(e => e.kind === 'step' && e.step === 'tool').map(e => e.id));
  const t0 = d.started_ms;
  const rows = [];
  const row = (cls, e, icon, body) => rows.push('<div class="ev ' + cls + '"><div class="ts">+' + fmtDur(Math.max(0, e.at - t0)) + '</div><div class="ic">' + icon + '</div><div class="bd">' + body + '</div></div>');
  tl.forEach((e, i) => {
    switch (e.kind) {
      case 'route': row('route', e, '⇢', '<span class="lbl">路由</span>' + esc(e.text)); break;
      case 'attempt': row('att', e, '▸', '<span class="lbl">开始</span><span class="mono">' + esc(e.account) + '</span> 开始执行'); break;
      case 'attempt_end':
        if (e.ok) row('ok', e, '✓', '<span class="mono">' + esc(e.account) + '</span> 完成 <span class="muted">· ' + fmtDur(e.latency_ms) + '</span>');
        else row('bad', e, '✗', '<span class="hl"><span class="mono">' + esc(e.account) + '</span> 失败：' + esc(e.hint || e.error) + '</span>' +
          (e.error && e.error !== e.hint ? '<div class="err-raw">' + esc(e.error) + '</div>' : '') + ' <span class="muted">· ' + fmtDur(e.latency_ms) + '</span>');
        break;
      case 'handoff': row('ho', e, '⇄', '<span class="lbl" style="color:var(--warn)">切换 ' + esc(e.level) + '</span>' + esc(e.text)); break;
      case 'member':
        row(e.ok ? 'ok' : 'bad', e, '◆', '<span class="lbl">成员</span><span class="mono">' + esc(e.account) + '</span>' +
          (e.ok ? ' 作答 · ' + fmtDur(e.latency_ms) + clampText(e.text || '', d.id + ':m:' + e.account) : ' <span class="hl">未能作答：' + esc(e.hint || e.error || '') + '</span>'));
        break;
      case 'rating': row('ok', e, '★', '<span class="lbl">评价</span>' + esc(e.text)); break;
      case 'done': row(e.ok ? 'ok' : 'bad', e, '■', e.ok ? '任务完成' : d.status === 'cancelled' ? '<span class="hl">' + esc(e.error || '已停止') + '</span>' : '<span class="hl">任务失败' + (e.error ? '：' + esc(e.error) : '') + '</span>'); break;
      case 'step': {
        const ag = e.agent ? ' <span class="dim mono" style="font-size:11px">' + esc(e.agent) + '</span>' : '';
        if (e.step === 'thinking') row('think', e, '…', '<span class="lbl">思考</span>' + ag + clampText(e.text, d.id + ':' + i));
        else if (e.step === 'text') row('', e, '¶', '<span class="lbl">说明</span>' + ag + clampText(e.text, d.id + ':' + i));
        else if (e.step === 'tool') {
          const r = results[e.id];
          const st = !r ? (d.status === 'running' ? '<span class="spin"></span>' : '<span class="dim">?</span>') : (r.ok ? '<span style="color:var(--ok)">✓</span>' : '<span style="color:var(--err)">✗</span>');
          const open = S.openTools.has(e.id) ? ' open' : '';
          row('', e, '⚙', '<div class="tool' + open + '" data-id="' + esc(e.id) + '"><div class="h"><span class="n">' + esc(e.name) + '</span><span class="in" title="' + esc(e.input) + '">' + esc(e.input) + '</span><span class="s">' + st + '</span></div>' +
            '<pre class="out">' + (r ? esc(r.output || '（无输出）') : '执行中…') + '</pre></div>');
        } else if (e.step === 'tool_result') {
          if (!e.id || !toolIds.has(e.id)) row(e.ok ? '' : 'bad', e, '↳', '<span class="lbl">工具结果</span><div class="err-raw">' + esc(e.output) + '</div>');
        } else if (e.step === 'log') row('bad', e, '!', '<span class="lbl">诊断</span>' + ag + '<div class="err-raw">' + esc(e.text || '') + '</div>');
        else if (e.step === 'usage') {
          const bits = [];
          if (e.turns) bits.push(e.turns + ' 轮');
          if (e.tool_calls) bits.push(e.tool_calls + ' 次工具');
          if (e.output_tokens) bits.push(e.output_tokens + ' 输出 tokens');
          if (e.duration_ms) bits.push('agent 自报 ' + fmtDur(e.duration_ms));
          if (bits.length) row('', e, 'Σ', '<span class="lbl">统计</span><span class="muted">' + bits.join(' · ') + '</span>');
        }
        break;
      }
    }
  });
  return '<div class="tl">' + rows.join('') + '</div>';
}

/* ---------- right rail ---------- */
async function loadAlerts() {
  try {
    const j = await (await fetch('/api/alerts')).json();
    const al = j.alerts || [];
    const errs = al.filter(a => a.severity === 'error').length;
    $('alerts-count').innerHTML = al.length ? '<span style="color:' + (errs ? 'var(--err)' : 'var(--warn)') + '">' + al.length + ' 项</span>' : '';
    $('h-alerts').innerHTML = al.length ? '<span class="dot ' + (errs ? 'err' : 'warn') + '"></span><b>' + al.length + '</b> 项待处理' : '';
    $('alerts').innerHTML = al.length ? al.map((a, i) =>
      '<div class="alert ' + a.severity + '"><div class="at"><b>' + esc(a.title) + '</b><span class="tg">' + esc(a.target) + '</span></div>' +
      '<div class="dt">' + esc(a.detail) + '</div>' +
      (a.fix ? '<div class="fix"><code>' + esc(a.fix) + '</code><button data-i="' + i + '">复制</button></div>' : '') + '</div>').join('')
      : '<div class="allok">✓ 所有已启用的账户和 agent 都正常</div>';
    $('alerts').querySelectorAll('.fix button').forEach(b => b.onclick = () => copy(al[+b.dataset.i].fix.split('   #')[0].trim()));
  } catch (e) {}
}
let accCache = [], agtCache = [];
function accHealth(a) {
  if (!a.enabled) return 'off';
  if (a.auth_invalid || a.breaker === 'open') return 'err';
  if (a.parked_until_ms || a.breaker === 'half_open') return 'warn';
  return 'ok';
}
function agtHealth(a) {
  if (!a.enabled) return 'off';
  if (a.breaker === 'open') return 'err';
  if (a.quota_parked || a.parked_until_ms || a.consecutive_failures > 0 || a.breaker === 'half_open') return 'warn';
  return 'ok';
}
function fmtClock(ms) {
  try { return new Date(ms).toLocaleTimeString([], {hour: '2-digit', minute: '2-digit'}); } catch (e) { return ''; }
}
async function loadResources() {
  try {
    const [acc, agt] = await Promise.all([fetch('/api/accounts').then(r => r.json()), fetch('/api/agents').then(r => r.json())]);
    accCache = acc.accounts || []; agtCache = agt.configured || [];
    if (['pick', 'committee'].includes($('category').value) && /加载/.test($('picker').textContent)) renderPicker();
    const ea = accCache.filter(a => a.enabled), eg = agtCache.filter(a => a.enabled);
    const okA = ea.filter(a => accHealth(a) === 'ok').length, okG = eg.filter(a => agtHealth(a) === 'ok').length;
    const downAcc = ea.filter(a => accHealth(a) === 'err');
    $('h-acc').innerHTML = '<span class="dot ' + (downAcc.length ? 'err' : okA === ea.length ? 'ok' : 'warn') + '"></span>账户 <b>' + okA + '/' + ea.length + '</b>' + (downAcc.length ? ' <span class="stag err">' + esc(downAcc.map(a => a.name).join('、')) + ' 不可用</span>' : '');
    $('h-agt').innerHTML = '<span class="dot ' + (okG === eg.length ? 'ok' : 'warn') + '"></span>Agent <b>' + okG + '/' + eg.length + '</b>';
    $('h-today').innerHTML = 'API 今日 <b>' + accCache.reduce((s, a) => s + (a.day_requests || 0), 0) + '</b> 次';
    const lat = a => a.total_requests ? fmtDur(a.latency_ema_ms) : '<span class="dim">–</span>';
    const note = (list, fn) => {
      const err = list.filter(a => fn(a) === 'err').map(a => a.name);
      const warn = list.filter(a => fn(a) === 'warn').map(a => a.name);
      if (err.length) return ' · ' + err.join('、') + ' 不可用';
      if (warn.length) return ' · ' + warn.join('、') + ' 不稳定';
      return '';
    };
    const cell = (h, fallback) => healthWord(h) ? '<td class="num"><span class="stag ' + h + '">' + healthWord(h) + '</span></td>' : '<td class="num">' + fallback + '</td>';
    const rowA = a => { const h = accHealth(a); return '<tr title="' + esc((a.models || []).join(', ') + (a.last_error ? '\n最近错误：' + a.last_error : '')) + '"><td><span class="dot ' + h + '"></span></td><td class="n mono">' + esc(a.name) + '</td>' + cell(h, lat(a)) + '<td class="num">' + (a.day_requests || 0) + '</td></tr>'; };
    const rowG = a => { const h = agtHealth(a); return '<tr title="' + esc((a.strengths || []).join(', ') + (a.last_error ? '\n最近错误：' + a.last_error : '')) + '"><td><span class="dot ' + h + '"></span></td><td class="n mono">' + esc(a.name) + '</td>' + cell(h, lat(a)) + '<td class="num">' + (a.in_flight ? '<span style="color:var(--accent)">运行 ' + a.in_flight + '</span>' : (a.total_requests || 0)) + '</td></tr>'; };
    $('resources').innerHTML = '<tr class="sec"><td colspan="4">Agent' + note(eg, agtHealth) + '</td></tr>' + eg.map(rowG).join('') +
      '<tr class="sec"><td colspan="4">API 账户' + note(ea, accHealth) + '</td></tr>' + ea.map(rowA).join('') +
      (accCache.length + agtCache.length > ea.length + eg.length ? '<tr class="sec"><td colspan="4">已停用 ' + (accCache.length - ea.length + agtCache.length - eg.length) + ' 个 · 见诊断页</td></tr>' : '');
    const down = ea.some(a => accHealth(a) === 'err') || eg.some(a => agtHealth(a) === 'err');
    $('rail-toggle').classList.toggle('bad', down);
    if (down) {
      const names = ea.filter(a => accHealth(a) === 'err').concat(eg.filter(a => agtHealth(a) === 'err')).map(a => a.name);
      $('rail-toggle').title = names.join('、') + ' 不可用';
    }
  } catch (e) {}
}

/* ---------- live events ---------- */
let ws, wsRetry = 0;
function connectWs() {
  ws = new WebSocket((location.protocol === 'https:' ? 'wss://' : 'ws://') + location.host + '/ws' + (oasisToken ? '?token=' + encodeURIComponent(oasisToken) : ''));
  ws.onopen = () => { wsRetry = 0; $('h-ws').innerHTML = '<span class="dot live"></span>实时'; S.dirtyList = true; };
  ws.onclose = () => {
    $('h-ws').innerHTML = '<span class="dot warn"></span>重连中';
    setTimeout(connectWs, Math.min(10000, 1000 * Math.pow(2, wsRetry++)));
  };
  ws.onmessage = m => {
    let j; try { j = JSON.parse(m.data); } catch (e) { return; }
    if (j.type === 'event') {
      if (j.event === 'thread_deleted') {
        const ids = (j.data && j.data.tasks) || [];
        const gone = (S.selThread && S.selThread === j.data.thread) || ids.includes(S.sel);
        S.tasks = S.tasks.filter(t => !ids.includes(t.id));
        S.threads = S.threads.filter(t => t.id !== j.data.thread);
        if (gone) clearSel('这个对话已被删除');
        S.dirtyList = true;
        return;
      }
      if (j.event === 'needs_input' || j.event === 'gate_answered' || j.event === 'gate_cancelled' || j.event === 'approval_requested' || j.event === 'approval_decided' || j.event === 'approval_expired' || j.event === 'thread_queued' || j.event === 'thread_queue_changed') {
        S.dirtyList = true;
        const tid = j.data && j.data.thread;
        if (tid && tid === S.selThread) setTimeout(loadThread, 200);
      }
      if (j.event === 'task_started' && j.data && j.data.client_ref) {
        S.refs[j.request_id] = j.data.client_ref;
        if (j.data.client_ref === S.pendingRef) {
          S.pendingRef = null; S.ext = null; S.extView = null; S.sel = j.request_id; S.detailTab = S.detailTab === 'conv' && j.data.turn > 1 ? 'conv' : 'trace';
          S.selThread = j.data.thread || null; S.selKey = j.data.thread || j.request_id;
          S.openTools.clear(); S.openText.clear(); S.dirtyDetail = true;
        }
      }
      S.dirtyList = true;
      if (j.request_id === S.sel) S.dirtyDetail = true;
      if (j.event === 'task_done') {
        setTimeout(loadResources, 300); setTimeout(loadAlerts, 400);
        const t = S.tasks.find(x => x.id === j.request_id);
        if (t && t.thread && t.thread === S.selThread) setTimeout(loadThread, 250);
        if (S.ws && t && (t.workspace === S.ws.id || t.thread === S.ws.id)) setTimeout(() => loadWorkspace(S.ws.id), 300);
      }
      diagOnEvent(j);
    } else if (j.type === 'decision') {
      diagOnDecision(j.decision);
    }
  };
}
setInterval(() => {
  if (S.dirtyList) { S.dirtyList = false; loadList(); }
  if (S.dirtyDetail) { S.dirtyDetail = false; loadDetail(false); }
}, 300);
setInterval(() => {
  if (S.tasks.some(t => t.status === 'running')) { renderList(); if (S.detail && S.detail.status === 'running') S.dirtyDetail = true; }
}, 1000);
setInterval(() => {
  const work = $('view-work');
  if (work && work.style.display !== 'none' && !document.hidden) S.dirtyList = true;
  if (S.ext && S.ext.running) loadExternal(false);
}, 5000);

/* ---------- right rail ---------- */
function setRail(on) {
  $('work').classList.toggle('rail-off', !on);
  $('rail-toggle').classList.toggle('on', on);
  localStorage.setItem('oasis_rail', on ? '1' : '0');
  if (isPhone() && on) { $('work').classList.add('list-off'); $('list-toggle').classList.remove('on'); }
}
$('rail-toggle').onclick = () => setRail($('work').classList.contains('rail-off'));
$('rail-hide').onclick = () => setRail(false);
$('h-alerts').onclick = () => setRail(true);
$('h-needs').onclick = () => {
  S.filter = 'needs';
  document.querySelectorAll('#filters button').forEach(x => x.classList.toggle('on', x.dataset.f === 'needs'));
  renderList();
};
setRail(localStorage.getItem('oasis_rail') !== '0');

/* ---------- left list: collapse + resize ---------- */
function setList(on) {
  $('work').classList.toggle('list-off', !on);
  $('list-toggle').classList.toggle('on', on);
  localStorage.setItem('oasis_list', on ? '1' : '0');
  if (isPhone() && on) { $('work').classList.add('rail-off'); $('rail-toggle').classList.remove('on'); }
}
$('list-toggle').onclick = () => setList($('work').classList.contains('list-off'));
$('list-hide').onclick = () => setList(false);
setList(localStorage.getItem('oasis_list') !== '0');
function isPhone() { return matchMedia('(max-width: 760px)').matches; }
function syncPlaceholder() {
  promptEl.placeholder = isPhone()
    ? '发消息'
    : '描述任务，⌘↵ 运行。Agent 模式会在本机调用 Claude Code / Cursor / Gemini 等执行。';
  $('follow-in').placeholder = isPhone()
    ? '继续这个对话'
    : '继续这个对话：追问、补充要求，或让它接着把任务做完（⌘↵ 发送）';
}
function pinBottom() {
  const vv = window.visualViewport;
  if (!isPhone() || !vv) { document.documentElement.style.removeProperty('--kb'); return; }
  const gap = Math.max(0, Math.round(window.innerHeight - vv.height - vv.offsetTop));
  document.documentElement.style.setProperty('--kb', (gap > 150 ? gap : 0) + 'px');
}
function phoneHome() {
  if (!isPhone()) return;
  if ($('view-diag').classList.contains('on')) document.querySelector('.tab[data-view="work"]').click();
  $('work').classList.add('list-off', 'rail-off');
  $('list-toggle').classList.remove('on');
  $('rail-toggle').classList.remove('on');
  setMore(false);
  pinBottom();
}
phoneHome();
syncPlaceholder();
if (window.visualViewport) {
  visualViewport.addEventListener('resize', pinBottom);
  visualViewport.addEventListener('scroll', pinBottom);
}
matchMedia('(max-width: 760px)').addEventListener('change', e => {
  syncPlaceholder();
  if (e.matches) phoneHome();
  else { promptEl.style.height = ''; setMore(false); setList(localStorage.getItem('oasis_list') !== '0'); setRail(localStorage.getItem('oasis_rail') !== '0'); }
});
$('new-task').onclick = () => { clearSel(); phoneHome(); promptEl.focus(); };
const savedLw = parseInt(localStorage.getItem('oasis_lw') || '0', 10);
if (savedLw) $('work').style.setProperty('--lw', savedLw + 'px');
$('lresize').onmousedown = e => {
  e.preventDefault();
  const r = $('lresize'), x0 = e.clientX, w0 = r.parentElement.getBoundingClientRect().width;
  let w = w0;
  r.classList.add('drag'); document.body.classList.add('resizing');
  const move = ev => { w = Math.max(220, Math.min(720, w0 + ev.clientX - x0)); $('work').style.setProperty('--lw', w + 'px'); };
  const up = () => {
    r.classList.remove('drag'); document.body.classList.remove('resizing');
    document.removeEventListener('mousemove', move); document.removeEventListener('mouseup', up);
    localStorage.setItem('oasis_lw', String(Math.round(w)));
  };
  document.addEventListener('mousemove', move); document.addEventListener('mouseup', up);
};
$('lresize').ondblclick = () => { $('work').style.removeProperty('--lw'); localStorage.removeItem('oasis_lw'); };

/* ---------- keyboard ---------- */
document.addEventListener('keydown', e => {
  const typing = ['TEXTAREA', 'INPUT', 'SELECT'].includes(document.activeElement.tagName);
  if (e.key === 'Escape' && typing) { document.activeElement.blur(); return; }
  if (typing || e.metaKey || e.ctrlKey || e.altKey) return;
  if (e.key === '/') { e.preventDefault(); promptEl.focus(); }
  else if (e.key === '\\') { setRail($('work').classList.contains('rail-off')); }
  else if (e.key === '[') { setList($('work').classList.contains('list-off')); }
  else if (e.key === 'j' || e.key === 'k') {
    const list = visibleTasks(); if (!list.length) return;
    const i = list.findIndex(r => r.key === S.selKey);
    const n = e.key === 'j' ? Math.min(list.length - 1, i + 1) : Math.max(0, i < 0 ? 0 : i - 1);
    select(list[n].key);
    const el = document.querySelector('.task.sel'); if (el) el.scrollIntoView({ block: 'nearest' });
  } else if (e.key === '1') { S.detailTab = 'trace'; renderDetail(true); }
  else if (e.key === '2') { S.detailTab = 'answer'; renderDetail(false); }
  else if (e.key === '3' && S.selThread) { S.detailTab = 'conv'; loadThread(); renderDetail(true); }
  else if (e.key === 'g') { toggleRoute(); }
  else if (e.key === '4' && wsId()) { S.detailTab = 'files'; renderDetail(false); }
  else if (e.key === 'r' && S.selThread) { e.preventDefault(); $('follow-in').focus(); }
});

/* ---------- diagnostics (raw views) ---------- */
const log = $('log');
function addLine(msg, cls) {
  const div = document.createElement('div');
  div.textContent = '[' + new Date().toLocaleTimeString() + '] ' + msg;
  if (cls) div.className = cls;
  log.prepend(div);
  while (log.children.length > 100) log.removeChild(log.lastChild);
}
function handoffLabel(h) { return h.level + ' · ' + h.matched_bytes + '/' + h.sent_bytes + 'B' + (h.diverged ? ' · 分叉' : ''); }
function handoffSummary(d) {
  const hs = d.handoffs || [];
  if (hs.length) return ' [handoff ' + hs.map(h => h.from + '→' + h.to + ' ' + handoffLabel(h)).join(', ') + ']';
  return (d.attempts || []).length > 1 ? ' [回退]' : '';
}
function decisionLine(d) {
  const attempts = (d.attempts || []).map(a => a.account + '(' + (a.status != null ? a.status : (a.error || '?')) + ':' + a.latency_ms + 'ms)').join(' → ');
  const rejected = (d.rejected || []).map(r => r.account + '✗' + r.reason).join(' ');
  const scores = (d.scores || []).map(s => s.account + ':' + s.score).join(' ');
  return d.task_category + ' → ' + (d.chosen || '无') + handoffSummary(d) + ' | attempts: ' + attempts + (rejected ? ' | 拒绝: ' + rejected : '') + (scores ? ' | scores: ' + scores : '');
}
function diagOnDecision(d) { addLine(decisionLine(d), handoffSummary(d) ? 'handoff' : null); }
async function refreshDecisions() {
  const data = await (await fetch('/api/decisions?limit=20')).json();
  log.innerHTML = '';
  for (const d of (data.decisions || []).slice(0, 20).reverse()) diagOnDecision(d);
}
function renderAccTable() {
  $('acc-table').innerHTML = '<tr><th></th><th>账户</th><th>服务商</th><th>熔断</th><th>延迟 EMA</th><th>在途</th><th>今日</th><th>本月</th><th>模型</th><th>最近错误</th></tr>' +
    accCache.map(a => '<tr><td><span class="dot ' + accHealth(a) + '"></span></td><td class="mono">' + esc(a.name) + '</td><td>' + esc(a.provider) + '</td><td>' + esc(a.breaker) +
      '</td><td class="num">' + a.latency_ema_ms + 'ms</td><td class="num">' + a.in_flight + '</td><td class="num">' + a.day_requests + '/' + (a.daily_limit || '∞') +
      '</td><td class="num">' + esc(a.month_spent_usd) + ' / ' + esc(a.month_budget_usd) + '</td><td class="muted">' + esc((a.models || []).join(', ')) + '</td><td class="err-raw">' + esc(a.last_error || '') + '</td></tr>').join('');
}
async function refreshAgentsDiag() {
  const data = await (await fetch('/api/agents')).json();
  const capBadges = a => {
    const c = (a.adapter && a.adapter.capabilities) || {};
    return [c.structured_events ? '事件流' : '', c.resume ? '可续接' : '', c.usage ? '用量' : '', c.quota_reset ? '额度重置' : '']
      .filter(Boolean).map(x => '<span class="pill">' + esc(x) + '</span>').join(' ');
  };
  const parked = (data.configured || []).filter(a => a.quota_parked).map(a =>
    '<div><span class="mono">' + esc(a.name) + '</span> <span class="pill running">额度暂停至 ' + esc(fmtClock(a.parked_until_ms)) + '</span>' +
    ' <span class="muted">到点会自动续跑原来的会话</span></div>').join('');
  $('agents-box').innerHTML = (data.agents || []).map(a =>
    '<div><span class="mono">' + esc(a.name) + '</span> ' + (a.installed ? '<span class="pill ok">已装</span>' : '<span class="pill failed">未装</span>') + ' ' +
    (a.logged_in ? '<span class="pill ok">已登录</span>' : '<span class="pill running">未登录</span>') + ' ' + (a.active ? '<span class="pill ok">活跃</span>' : '') +
    ' ' + capBadges(a) +
    ' <span class="muted">' + esc((a.projects || []).slice(0, 2).join(', ')) + '</span></div>').join('') + parked;
}
async function refreshActivity() {
  const data = await (await fetch('/api/activity')).json();
  const nameOf = { claude: 'Claude', cursor: 'Cursor', codex: 'Codex', deepseek: 'DeepSeek', zcode: 'ZCode', workbuddy: 'WorkBuddy', grok: 'Grok', oasis: 'Oasis' };
  const rows = (data.sessions || []).map(s => {
    const name = nameOf[s.agent] || s.agent || '';
    return '<div style="border-bottom:1px solid var(--line);padding:4px 0"><div>' +
      (name ? '<span class="tag">' + esc(name) + '</span> ' : '') +
      (s.running ? '<span class="pill running">进行中</span> ' : '') +
      esc(s.project) +
      ' <span class="tag">' + s.turns + ' 轮</span>' + (s.tools ? ' <span class="tag">' + s.tools + ' 工具</span>' : '') +
      '</div><div class="muted">' + esc(s.last_excerpt || '') + '</div></div>';
  });
  $('activity-box').innerHTML = rows.length ? rows.join('') : '<span class="dim">暂无活动记录</span>';
}
async function refreshInbox() {
  const data = await (await fetch('/api/inbox')).json();
  $('inbox-box').innerHTML = (data.inboxes || []).map(i => '<div><span class="mono">' + esc(i.agent) + '</span>: ' + (i.unread > 0 ? '<span class="pill ok">' + i.unread + ' 未读</span>' : '<span class="dim">0</span>') + '</div>').join('') || '<span class="dim">无</span>';
}
async function sendReply() {
  const to = $('reply-to').value.trim(), text = $('reply-text').value.trim();
  if (!to || !text) { toast('填写回复对象和内容'); return; }
  await fetch('/api/inbox/reply', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ to_agent: to, text }) });
  $('reply-text').value = '';
  refreshInbox();
  toast('已回复 ' + to);
}
async function refreshAppUsage() {
  const box = $('app-usage-box');
  if (!box) return;
  let data;
  try { data = await (await fetch('/api/app-usage')).json(); }
  catch (e) { box.innerHTML = '<span class="dim">读不到</span>'; return; }
  const rows = (data.readings || []).filter(r => r.plan || r.usage || r.tokens || r.reset).map(r => {
    const when = r.seen_unix ? new Date(r.seen_unix * 1000).toLocaleString() : '';
    const bits = [r.plan, r.usage, r.tokens, r.reset].filter(Boolean).map(esc).join(' · ');
    return '<div><span class="mono">' + esc(r.app) + '</span> ' + bits + ' <span class="muted">' + esc(when) + '</span></div>';
  });
  let head = '';
  if (!data.allowed) head = '<div class="dim">没有允许。打开右上角「设置」，勾选「读取应用里的用量」。</div>';
  else if (data.note === 'no_tool') head = '<div class="dim">已允许，但这台机器没有 agent-desktop，所以还看不到。</div>';
  else if (data.note === 'permission') head = '<div class="dim">已允许，但系统还没把辅助功能权限给 Oasis。在「隐私与安全性 → 辅助功能」里打开 Oasis，或打开启动它的终端。</div>';
  else if (data.note && data.note.indexOf('idle:') === 0) head = '<div class="dim">已允许。看到 ' + esc(data.note.slice(5)) + ' 开着，但这一页还没有档位或用量。打开套餐页后，下一次查看（最多约 15 分钟）会记下来。</div>';
  else if (!rows.length) head = '<div class="dim">已允许。这些应用打开后，画面上露出档位或用量时，这里记下最近一次看到的。</div>';
  if (data.unread) head += '<div class="dim">' + esc(data.unread) + ' 也开着，但辅助功能树超时，画面读不到。</div>';
  box.innerHTML = head + rows.join('');
}
async function refreshNotify() {
  const box = $('notify-box');
  if (!box) return;
  let d;
  try { d = await (await fetch('/api/notify')).json(); }
  catch (e) { box.innerHTML = '<span class="dim">读不到</span>'; return; }
  const channels = [d.macos ? 'macOS' : '', d.ntfy_configured ? 'ntfy' : '', d.webhook_configured ? 'webhook' : ''].filter(Boolean);
  const last = (d.last || []).map(r => '<span class="pill ' + (r.ok ? 'ok' : 'failed') + '">' + esc(r.channel) + '</span> <span class="muted">' + esc(r.detail || '') + '</span>').join(' ');
  box.innerHTML =
    (d.enabled ? '<span class="pill ok">已启用</span>' : '<span class="pill">已关闭</span>') +
    ' <span class="muted">' + (channels.length ? channels.join(' · ') : '没有配置通道') + '</span>' +
    (d.last_at_ms ? '<div class="muted">上次 ' + esc(fmtClock(d.last_at_ms)) + '：' + (last || '没有结果') + '</div>' : '<div class="dim">还没有发过通知。agent 打开 gate 时会通知一次。</div>') +
    '<div class="dim">只发对话标题和 agent 名，不发问题正文。macOS 用 osascript；ntfy / webhook 在 oasis.toml 的 [notify] 里配置。</div>';
}
async function testNotify() {
  await fetch('/api/notify/test', { method: 'POST' });
  toast('已发测试通知');
  setTimeout(refreshNotify, 1200);
}
function refreshDiag() { renderAccTable(); refreshDecisions(); refreshAgentsDiag(); refreshActivity(); refreshInbox(); refreshAppUsage(); refreshNotify(); }

const NS = 'http://www.w3.org/2000/svg';
const graphBox = $('graph-box');
const GW = 900, GH = 400;
const HANDOFF_COLORS = { G1: '#3fb950', G2: '#d29922', G3: '#a371f7', G0: '#f85149' };
let graph = { req: null, candidates: [], attempts: [], svg: null };
function svgEl(tag, attrs, parent) {
  const e = document.createElementNS(NS, tag);
  for (const k in attrs) e.setAttribute(k, attrs[k]);
  if (parent) parent.appendChild(e);
  return e;
}
function shortName(s, n) { return s.length > n ? s.slice(0, n - 1) + '…' : s; }
function hashJitter(s) { let h = 0; for (const ch of s) h = h * 31 + ch.charCodeAt(0) | 0; return (h % 13 - 6) * 6; }
function gReset(req) {
  graph = { req, candidates: [], attempts: [], svg: null };
  graphBox.innerHTML = '';
  const svg = svgEl('svg', { width: '100%', height: '100%', viewBox: '0 0 ' + GW + ' ' + GH, style: 'min-height:400px' }, graphBox);
  graph.svg = svg;
  const defs = svgEl('defs', {}, svg);
  const glow = svgEl('filter', { id: 'soma-glow', x: '-50%', y: '-50%', width: '200%', height: '200%' }, defs);
  svgEl('feGaussianBlur', { stdDeviation: '3.2', result: 'b' }, glow);
  const mg = svgEl('feMerge', {}, glow);
  svgEl('feMergeNode', { in: 'b' }, mg);
  svgEl('feMergeNode', { in: 'SourceGraphic' }, mg);
  const mk = (id, c1, c2) => {
    const g = svgEl('radialGradient', { id, cx: '35%', cy: '30%' }, defs);
    svgEl('stop', { offset: '0%', 'stop-color': c1 }, g);
    svgEl('stop', { offset: '100%', 'stop-color': c2 }, g);
  };
  mk('soma-fill', '#7aa2ff', '#2f4fa8');
  mk('soma-ok', '#86efac', '#15803d');
  mk('soma-fail', '#fca5a5', '#b91c1c');
  mk('soma-cand', '#cbd5e1', '#475569');
  for (const lv in HANDOFF_COLORS) {
    const m = svgEl('marker', { id: 'ho-' + lv, viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 7, markerHeight: 7, orient: 'auto-start-reverse' }, defs);
    svgEl('path', { d: 'M 0 0 L 10 5 L 0 10 z', fill: HANDOFF_COLORS[lv] }, m);
  }
  const g = svgEl('g', { class: 'gnode soma glow' }, svg);
  svgEl('circle', { cx: GW / 2, cy: 44, r: 16 }, g);
  svgEl('text', { x: GW / 2, y: 78, 'text-anchor': 'middle', fill: '#d6dbe3', 'font-size': 14 }, g).textContent = '任务 · ' + (req.category || 'general');
  svgEl('text', { x: GW / 2, y: 96, 'text-anchor': 'middle', fill: '#7a8391', 'font-size': 11 }, g).textContent = 'goal=' + (req.goal || '-');
  graph.root = { name: 'task', x: GW / 2, y: 44 };
}
function gEdge(x1, y1, x2, y2, kind) {
  let d;
  if (kind === 'feedback') {
    const n = Math.min(x1, x2) - 110;
    d = 'M ' + x1 + ' ' + y1 + ' C ' + n + ' ' + y1 + ', ' + n + ' ' + y2 + ', ' + x2 + ' ' + y2;
  } else {
    const j = hashJitter(String(x2) + kind);
    const r = Math.max(28, Math.abs(y2 - y1) * 0.5);
    d = 'M ' + x1 + ' ' + y1 + ' C ' + (x1 + j) + ' ' + (y1 + r) + ', ' + (x2 - j) + ' ' + (y2 - r) + ', ' + x2 + ' ' + y2;
  }
  return svgEl('path', { d, fill: 'none', stroke: '#3a4250', 'stroke-width': 2, class: 'gedge' + (kind === 'feedback' ? ' fallback' : '') }, graph.svg);
}
function gNode(x, y, label, opts) {
  opts = opts || {};
  const g = svgEl('g', { class: 'gnode soma' + (opts.cls ? ' ' + opts.cls : '') }, graph.svg);
  svgEl('circle', { cx: x, cy: y, r: 14, stroke: 'rgba(148,163,184,.35)', 'stroke-width': 1.5 }, g);
  svgEl('text', { x, y: y + 31, 'text-anchor': 'middle', fill: '#d6dbe3', 'font-size': 12 }, g).textContent = shortName(label, 14);
  if (opts.sub) svgEl('text', { x, y: y + 46, 'text-anchor': 'middle', fill: opts.subColor || '#7a8391', 'font-size': 10 }, g).textContent = shortName(String(opts.sub), 26);
  if (opts.mark) svgEl('text', { x: x + 16, y: y - 12, 'text-anchor': 'middle', fill: opts.markColor || '#3fb950', 'font-size': 13, 'font-weight': 'bold' }, g).textContent = opts.mark;
  return g;
}
function gEdgeTo(e1, e2, kind) { gEdge(e1.x, e1.y, e2.x, e2.y, kind); }
function gHandoff(h) {
  const from = graph.attempts.filter(t => t.name === h.from && t.finished).pop();
  const to = graph.attempts.filter(t => t.name === h.to && t !== from).pop();
  if (!from || !to) return;
  const color = HANDOFF_COLORS[h.level] || HANDOFF_COLORS.G0;
  const lift = 70 + 12 * Math.abs(graph.attempts.indexOf(to) - graph.attempts.indexOf(from));
  const y1 = from.y - 16, y2 = to.y - 16;
  svgEl('path', { d: 'M ' + from.x + ' ' + y1 + ' C ' + from.x + ' ' + (y1 - lift) + ', ' + to.x + ' ' + (y2 - lift) + ', ' + to.x + ' ' + y2,
    fill: 'none', stroke: color, class: 'gedge handoff', 'marker-end': 'url(#ho-' + (HANDOFF_COLORS[h.level] ? h.level : 'G0') + ')' }, graph.svg);
  svgEl('text', { x: (from.x + to.x) / 2, y: Math.min(y1, y2) - lift * 0.75 - 4, 'text-anchor': 'middle', fill: color, 'font-size': 11, 'font-weight': 600 }, graph.svg)
    .textContent = 'handoff ' + h.level + (h.model_changed ? ' · 换模型' : '');
}
function diagOnEvent(ev) {
  if (!ev || !ev.data) return;
  const sum = $('graph-summary');
  if (ev.event === 'task_started') {
    gReset({ category: ev.data.category, goal: ev.data.goal });
    graph.requestId = ev.request_id;
    sum.textContent = '路由中…';
    return;
  }
  if (!graph.svg || ev.request_id !== graph.requestId) return;
  if (ev.event === 'routed') {
    const cands = (ev.data.candidates || []).slice(0, 6);
    const rejs = (ev.data.rejected || []).slice(0, 3);
    const total = cands.length + rejs.length;
    const y = 165;
    const xOf = i => 60 + (i + 0.5) * ((GW - 120) / Math.max(total, 1));
    cands.forEach((cd, i) => {
      const x = xOf(i);
      const nd = gNode(x, y, cd.name, { cls: cd.name === ev.data.chosen ? 'glow' : 'cand', sub: 'score=' + cd.score });
      gEdgeTo(graph.root, { x, y }, 'cand');
      graph.candidates.push({ name: cd.name, g: nd, x, y });
    });
    rejs.forEach((r, j) => {
      const x = xOf(cands.length + j);
      gNode(x, y, r.name, { cls: 'fail', sub: r.reason, subColor: '#f85149', mark: '✗', markColor: '#f85149' });
      gEdgeTo(graph.root, { x, y }, 'rej');
    });
    if (ev.data.chosen) sum.textContent = '→ 选中 ' + ev.data.chosen;
  } else if (ev.event === 'attempt_started') {
    const i = graph.attempts.length;
    const y = 300, x = 120 + i * 165;
    const nd = gNode(x, y, ev.data.account, { cls: 'glow', sub: '执行中…' });
    const from = graph.candidates.find(t => t.name === ev.data.account) || graph.root;
    if (i === 0) gEdgeTo(from, { x, y }, 'dep');
    else { const prev = graph.attempts[i - 1]; gEdgeTo({ x: prev.x, y: prev.y }, { x, y }, 'feedback'); }
    graph.attempts.push({ name: ev.data.account, g: nd, x, y });
  } else if (ev.event === 'attempt_finished') {
    const t = graph.attempts.filter(t => t.name === ev.data.account && !t.finished).pop();
    if (t) {
      t.finished = true;
      t.g.remove();
      if (ev.data.status === 200) gNode(t.x, t.y, t.name, { cls: 'ok', sub: ev.data.latency_ms + 'ms', subColor: '#3fb950', mark: '✓', markColor: '#3fb950' });
      else gNode(t.x, t.y, t.name, { cls: 'fail', sub: ev.data.error || ('HTTP ' + ev.data.status), subColor: '#f85149', mark: '✗', markColor: '#f85149' });
    }
  } else if (ev.event === 'handoff') {
    gHandoff(ev.data);
    sum.textContent = 'handoff ' + ev.data.from + ' → ' + ev.data.to + '（' + handoffLabel(ev.data) + '）';
  } else if (ev.event === 'task_done') {
    sum.textContent = ev.data.ok ? '✓ 完成 — ' + ev.data.chosen + '（' + ev.data.attempts + ' 次尝试）' : '✗ 未完成 — 已尝试 ' + ev.data.attempts + ' 次';
  }
}

/* ---------- boot ---------- */
connectWs();
loadList();
loadAlerts();
loadResources();
setInterval(loadResources, 5000);
setInterval(loadAlerts, 15000);
setInterval(() => { if ($('view-diag').classList.contains('on')) { renderAccTable(); refreshAppUsage(); } }, 5000);
</script>
|} ^ Oasis_setup_ui.html ^ {|
</body>
</html>|}
