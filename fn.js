  var byclass = function(classname, root, type) {
      var elements = [];
      root = root == undefined ? document : root;
      type = type == undefined ? "*" : type;
      var all = root.getElementsByTagName(type)
      for (var i = 0, l = all.length; i < l; i++) {
          if (all[i].className == classname) {
              elements.push(all[i])
          }
      }
      return elements;
  }
  var byid = document.getElementById;
  var ele = document.createElement;
  var append = function(target, element) {
      var parent = target.parentNode;
      if (parent.lastChild == target) {
          parent.appendChild(element);
      } else {
          parent.insertBefore(element, target.nextSibling);
      }
  }
  //简化自制光标操作
  function cursorforward() {
      if (left_c == len_c) {
          if (top_l == tlen_l) {
              return;
          }
          usingline.innerHTML = format.word(format.Space(active.innerText));
          top_l++;
          usingline = usingline.nextSibling;
          active.innerHTML = usingline.innerHTML;
          resettop();
          len_c = usingline.innerText.length;
          left_c = 0;
          resetleft();
          usingline.innerText = "";
      } else {
          len_c = active.innerText.length;
          if (left_c < len_c) {
              left_c++;
              resetleft();
          }
      }
  }


  function cursorbackward() {
      if (left_c == 0) {
          if (top_l == 0) {
              return;
          }
          usingline.innerHTML = format.word(format.Space(active.innerText));
          top_l--;
          usingline = usingline.previousSibling;
          active.innerHTML = usingline.innerHTML;
          resettop();
          left_c = len_c = usingline.innerText.length;
          resetleft()
          usingline.innerText = "";
      } else {
          len_c = active.innerText.length;
          if (left_c > 0) {
              left_c--;
              resetleft();
          }
      }
  }
  //控制左侧行栏
  function resetli() {
      var t = ""
      for (var i = 1; i <= tlen_l + 1; i++) {
          t += i + "\n";
      }
      list.innerText = t;
  }
  //控制光标位置
  function resetleft() {
      cursor.style.left = left_c * 12 + "px";
  }

  function resettop() {
      activeline.style.top = top_l * 26 + "px";
  }
  //写、擦

  function back(num) {
while(num--){
                if (left_c > 0) {
      var t = active.innerText;
      active.innerHTML = format.word(t.slice(0, left_c -1) + t.slice(left_c));
          cursorbackward();
                } else if (left_c == 0) {
                    if (top_l == 0) {
                       return;
                    }
                    prev = usingline.previousSibling;
                    left_c = prev.innerText.length;
                    top_l--;
                    tlen_l--;
                    active.innerHTML = format.word(format.space(prev.innerText + active.innerText));
                    prev.innerText = "";
                    text.removeChild(usingline);
                    resettop();
                    len_c = active.innerText.length;
                    usingline = prev;
                    resetli();
                    resetleft();
                }
}
  }


  function write(str) {
      t = active.innerText;
      active.innerHTML = format.word(t.slice(0, left_c) + str + t.slice(left_c));
      len_c++;
      len = str.length
      while (len--) {
          cursorforward();
      }
  }
  var chr = String.fromCharCode;