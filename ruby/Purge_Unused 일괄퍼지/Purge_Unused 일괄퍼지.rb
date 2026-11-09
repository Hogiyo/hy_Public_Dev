#=====================================================
#  Purge_Unused 일괄퍼지
#  만든이 김호영 (@hogiyo95)

#  현재 모델에서 사용하지 않는
#  스타일, 컴포넌트, 태그, 재질을
#  삭제하여 파일의 용량을 줄여줍니다.

#  제작: 2025.07.28
#=====================================================
require 'sketchup.rb'

def hy_purge_unused_dialog (inja)
  style_chk = ((inja & 1) != 0)
  compo_chk = ((inja & 2) != 0)
  lay_chk = ((inja & 4) != 0)
  mat_chk = ((inja & 8) != 0)
  html = <<-HTML
    <html>
      <body style="font-family:sans-serif; padding: 20px;">
        <h3>퍼지 대상 선별</h3>
        <form>
          <input type="checkbox" id="style"><label for="style">스타일</label><br>
          <input type="checkbox" id="compo"><label for="compo">컴포넌트</label><br>
          <input type="checkbox" id="lay"><label for="lay">태그</label><br>
          <input type="checkbox" id="mat"><label for="mat">재질</label><br>
          <button type="button" onclick="sendData()" style="margin-top: 20px;">확인</button>
        </form>
        <script>
          function sendData() {
            let flag = 0;
            if (document.getElementById('style').checked) flag |= 1;
            if (document.getElementById('compo').checked) flag |= 2;
            if (document.getElementById('lay').checked) flag |= 4;
            if (document.getElementById('mat').checked) flag |= 8;
            sketchup.submit_flags(flag);
          }

          // 체크박스 기본값 설정
          window.onload = function() {
            document.getElementById('style').checked = #{style_chk};
            document.getElementById('compo').checked = #{compo_chk};
            document.getElementById('lay').checked = #{lay_chk};
            document.getElementById('mat').checked = #{mat_chk};
          }
        </script>
        <style>
          article.options {
              display: none;
              padding: 15px;
              border: 1px solid #ccc;
              background-color: #f9f9f9;
              border-radius: 10px;
              font-size: 14px;
              max-width: 100%;
          }
          input[type="checkbox"] { display: none; }
          label {
              display: inline-block;
              padding: 5px 10px;
              margin: 2px;
              border: 1px solid #ccc;
              border-radius: 10px;
              font-size: 14px;
              cursor: pointer;
              transition: all 0.3s ease;
          }
          input[type="checkbox"]:checked + label {
              background-color: #f92a35;
              color: white;
              border-color: #f92a35;
          }
          label:hover { background-color: #f0f0f0; }
        </style>
      </body>
    </html>
  HTML

  dialog = UI::HtmlDialog.new({
    :dialog_title => "hy_purge_unused ",
    :preferences_key => "hy_purge_unused",
    :scrollable => false,
    :resizable => false,
    :width => 300,
    :height => 340,
    :style => UI::HtmlDialog::STYLE_DIALOG
  })

  dialog.set_html(html)

  dialog.add_action_callback("submit_flags") do |_, flag|
    $inja = flag.to_i
    dialog.close
    hy_purge_unused_operate($inja)
  end

  dialog.show
end #def 종료

def hy_purge_unused 
  if $inja
    inja = $inja
  else
    $inja = 15
    inja = $inja
  end
  hy_purge_unused_dialog(inja)
end #def 종료

def hy_purge_unused_operate(inja)
  model = Sketchup.active_model
  str = ""
  if ((inja & 1) != 0)
    styles = model.styles
    nowlen = styles.length
    styles.purge_unused
    newlen = styles.length
    str += "스타일: #{nowlen - newlen}EA\n"
  end
  if ((inja & 2) != 0)
    defs = model.definitions
    compos = defs.reject { |d| d.group? || d.image? || d.name.empty? }
    componowlen = compos.length
    defnowlen = defs.length - componowlen
    defs.purge_unused
    compos = defs.reject { |d| d.group? || d.image? || d.name.empty? }
    componewlen = compos.length
    defnewlen = defs.length - componewlen
    str += "컴포넌트: #{componowlen - componewlen}EA\n"
    str += "기타 정의항목: #{defnowlen - defnewlen}EA\n"
  end
  if ((inja & 4) != 0)
    lays = model.layers
    nowlen = lays.length
    lays.purge_unused
    lays.purge_unused_folders if lays.respond_to?(:purge_unused_folders)
    newlen = lays.length
    str += "태그: #{nowlen - newlen}EA\n"
  end
  if ((inja & 8) != 0)
    mats = model.materials
    nowlen = mats.length
    mats.purge_unused
    newlen = mats.length
    str += "재질: #{nowlen - newlen}EA\n"
  end
  str = "일괄퍼지 완료!\n\n" + str
  UI.messagebox(str)
end #def 종료


#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_Purge_Unused")

  # 서브메뉴에 강제 퍼지 명령 추가
  hogiyo_menu.add_item("Purge Unused 일괄퍼지") { hy_purge_unused }

  dir = Sketchup.find_support_file("Plugins")

  # 강제 퍼지 툴바
  cmd_purge_unused = UI::Command.new("hy_Purge_Unused") { hy_purge_unused }
  cmd_purge_unused.large_icon = cmd_purge_unused.small_icon = dir + "/Purge_Unused/Purge_Unused_icon.png"
  cmd_purge_unused.status_bar_text = "Purge Unused"
  cmd_purge_unused.tooltip = "미사용데이터 일괄퍼지"

  # 툴바에 명령 추가
  tb = UI::Toolbar.new("Purge_Unused")
  tb.add_item cmd_purge_unused
  tb.show if tb.get_last_state == -1

  # 파일 로드 설정
  file_loaded File.basename(__FILE__)
end