document.addEventListener('click', function(event) {
  var button = event.target.closest('.lab-copy');
  if (!button) return;
  var el = document.getElementById(button.dataset.copyTarget);
  if (!el) return;
  var txt = el.textContent || '';
  function show(ok) {
    var old = button.dataset.originalLabel || button.textContent;
    button.dataset.originalLabel = old;
    button.textContent = ok ? 'Copied' : 'Select and copy manually';
    window.setTimeout(function(){button.textContent=old;},1800);
  }
  function fallback() {
    var t=document.createElement('textarea'); t.value=txt;
    t.style.position='fixed';t.style.opacity='0'; document.body.appendChild(t);t.select();
    var ok=false;try {ok=document.execCommand('copy');}catch(e){}t.remove();show(ok);
  }
  if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(function(){show(true);},fallback);
  else fallback();
});
