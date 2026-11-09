require 'sketchup.rb'
require 'json'
require 'erb'

DICT_NAME = "Scene_Utility_Data"

#===================== HTML 파일 로드 및 UI 표시 =====================
def hy_multi_scene_export
  model = Sketchup.active_model
  pages = model.pages

  return UI.messagebox("장면이 없습니다. 먼저 장면을 추가하세요.") if pages.size == 0

  scenelst = pages.map

  mse_html = <<-HTML
  <html lang="ko">
  <head>
      <meta charset="UTF-8">
      <meta http-equiv="X-UA-Compatible" content="IE=edge">
      <meta name="viewport" content="width=device-width, initial-scale=1">
      <title>다중장면 2D추출</title>
      <script>
          document.addEventListener("DOMContentLoaded", function() {
              console.log("🔵 HTML 로드 완료! 기본값: JPG");
              updateOptionsDisplay("jpg"); // 초기값은 JPG
          });
          function selectAll() {
              document.querySelectorAll('input[name="extscenes"]').forEach(cb => cb.checked = true);
          }
          function deselectAll() {
              document.querySelectorAll('input[name="extscenes"]').forEach(cb => cb.checked = false);
          }
          function exportScenes() {
              let selectedScenes = [];
              document.querySelectorAll('input[name="extscenes"]:checked').forEach(cb => {
                  selectedScenes.push(cb.value);
              });

              let fileFormat = document.querySelector('input[name="extoptions"]:checked').value;
              let prefix = document.getElementById('prefix').value;

              console.log("🔵 선택된 장면:", selectedScenes);
              console.log("📂 파일 형식:", fileFormat);
              console.log("📝 파일 접두사:", prefix);

              window.sketchup.exportScenes(JSON.stringify(selectedScenes), fileFormat, prefix);
          }
          function loadScenes(sceneList) {
              let container = document.getElementById("sceneContainer");
              container.innerHTML = "";
              sceneList.forEach(scene => {
                  let input = document.createElement("input");
                  input.type = "checkbox";
                  input.name = "scene";
                  input.value = scene;
                  input.id = "scene_" + scene;

                  let label = document.createElement("label");
                  label.htmlFor = input.id;
                  label.textContent = scene;

                  container.appendChild(input);
                  container.appendChild(label);
                  container.appendChild(document.createElement("br"));
              });
          }
          function updateOptionsDisplay(selectedFormat) {
              console.log("📂 선택된 출력 형식:", selectedFormat);

              document.getElementById("raster-options").style.display = "none";
              document.getElementById("cad-options").style.display = "none";
              document.getElementById("vector-options").style.display = "none";

              if (["jpg", "png", "tif", "bmp"].includes(selectedFormat)) {
                  document.getElementById("raster-options").style.display = "block";
              } else if (["dwg", "dxf"].includes(selectedFormat)) {
                  document.getElementById("cad-options").style.display = "block";
              } else if (["pdf", "eps"].includes(selectedFormat)) {
                  document.getElementById("vector-options").style.display = "block";
              }
          }
      </script>
      <style>
          main {
              display: flex;
              justify-content: space-between;
              align-items: flex-start;
              padding: 10px;
          }
          #left-panel {
              width: 45%;
              padding: 10px;
              border-right: 1px solid #ccc;
          }
          #right-panel {
              width: 50%;
              padding: 10px;
          }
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

          input[type="radio"] { display: none; }
          input[type="radio"]:checked + label {
              background-color: #f92a35;
              color: white;
              border-color: #f92a35;
          }
      </style>
  </head>
  <body>
    <main>
      <article id="left-panel">
        <h3>2D로 추출할 장면을 선택해주시죠:</h3>
        <button onclick="selectAll()">모두 선택</button>
        <button onclick="deselectAll()">모두 선택 해제</button>
        <br />
        #{pages.map { |p| "<input type='checkbox' id='#{p.name}' name='extscenes' value='#{p.name}'> 
                            <label for='#{p.name}'>#{p.name}</label>" 
                    }.join
         }
        <h3>출력 형식을 선택하세요:</h3>
        <input type="radio" id="jpgext" name="extoptions" value="jpg" checked onchange="updateOptionsDisplay(this.value)" />
        <label for="jpgext">JPG</label>
        <input type="radio" id="pngext" name="extoptions" value="png" onchange="updateOptionsDisplay(this.value)" />
        <label for="pngext">PNG</label>
        <input type="radio" id="bmpext" name="extoptions" value="bmp" onchange="updateOptionsDisplay(this.value)" />
        <label for="bmpext">BMP</label>
        <input type="radio" id="tifext" name="extoptions" value="tif" onchange="updateOptionsDisplay(this.value)" />
        <label for="tifext">TIF</label>
        <br />
        <input type="radio" id="dwgext" name="extoptions" value="dwg" onchange="updateOptionsDisplay(this.value)" />
        <label for="dwgext">DWG</label>
        <input type="radio" id="dxfext" name="extoptions" value="dxf" onchange="updateOptionsDisplay(this.value)" />
        <label for="dxfext">DXF</label>
        <input type="radio" id="pdfext" name="extoptions" value="pdf" onchange="updateOptionsDisplay(this.value)" />
        <label for="pdfext">PDF</label>
        <input type="radio" id="epsext" name="extoptions" value="eps" onchange="updateOptionsDisplay(this.value)" />
        <label for="epsext">EPS</label>
      </article>

      <article id="right-panel">
        <!-- 래스터화 옵션 -->
        <article id="raster-options" class="options">
          <h3>📷 래스터화 옵션</h3>
          <input type="toggle" id="ratiofix" name="ratiofix" value="ratiofix" checked>
          <label for="ratiofix">화면비율 유지</label>
          <br />
          <p>너비: </p>
          <input type="text" id="width" placeholder="5000">
          <p>픽셀</p>
          <br />
          <p>높이: </p>
          <input type="text" id="height" placeholder="">
          <p>픽셀</p>
          <br />
          <p>선두께 표현</p>
          <input type="text" id="weight" placeholder="1.0">
          <p>X</p>
          <br />
          <input type="toggle" id="antialias" name="antialias" value="antialias" checked>
          <label for="antialias">안티알리아스</label>
          <br />
          <input type="toggle" id="transparency" name="transparency" value="transparency">
          <label for="transparency">배경 투명하게</label>
          <br />
        </article>
        
        <!-- 캐드화 옵션 -->
        <article id="cad-options" class="options">
          <h3>📐 캐드화 옵션</h3>
          <input type="radio" id="ver04" name="cadver" value="ver04" />
          <label for="ver04">AutoCAD2004</label>
          <br />
          <input type="radio" id="ver07" name="cadver" value="ver07" />
          <label for="ver07">AutoCAD2007</label>
          <br />
          <input type="radio" id="ver10" name="cadver" value="ver10" checked />
          <label for="ver10">AutoCAD2010</label>
          <br />
          <input type="radio" id="ver13" name="cadver" value="ver13" />
          <label for="ver13">AutoCAD2013</label>
          <br />
          <input type="radio" id="ver18" name="cadver" value="ver18" />
          <label for="ver18">AutoCAD2018</label>
        </article>

        <!-- 벡터화 옵션 -->
        <article id="vector-options" class="options">
          <h3>📄 벡터화 옵션</h3>
          <input type="checkbox" id="ratiofix" name="ratiofix" value="ratiofix" checked>
          <label for="ratiofix">화면비율 유지</label>
          <br />
          <p>너비: </p>
          <input type="text" id="width" placeholder="5000">
          <p>픽셀</p>
          <br />
          <p>높이: </p>
          <input type="text" id="height" placeholder="">
          <p>픽셀</p>
          <br />
          <input type="checkbox" id="autoweight" name="autoweight" value="autoweight" checked>
          <label for="autoweight">자동 선 두께</label>
        </article>

        <!-- 파일 접두사 입력 -->
        <h4>📝 파일 접두사 입력</h4>
        <input type="text" id="prefix" placeholder="파일 접두사 입력">
        
        <br />
        <button onclick="exportScenes()">내보내기</button>
      </article>
    </main>
  </body>
  </html>
  HTML

  # HTML 다이얼로그 열기
  dialog = UI::HtmlDialog.new(
    dialog_title: "다중장면 2D추출",
    width: 800,
    height: 1000,
    resizable: true
  )

  dialog.set_html(mse_html)
  dialog.add_action_callback("requestScenes") { |d, _|
    d.execute_script("loadScenes(#{scenelst.to_json})")
  }
  dialog.show
end

#===================== hy_Scene_Data_Export =====================
def hy_scene_data_export
  model = Sketchup.active_model
  pages = model.pages

  return UI.messagebox("장면이 없습니다. 먼저 장면을 추가하세요.") if pages.empty?

  file_path = UI.savepanel("장면 데이터 내보내기", "", "Scenes.json")
  return unless file_path

  scene_data = pages.map do |page|
    {
      name: page.name,
      camera: {
        eye: page.camera.eye.to_a,
        target: page.camera.target.to_a,
        up: page.camera.up.to_a,
        perspective: page.camera.perspective?,
        fov: page.camera.fov
      },
      shadow: model.shadow_info
    }
  end

  File.open(file_path, "w") { |file| file.write(JSON.pretty_generate(scene_data)) }
  UI.messagebox("#{pages.size}개의 장면 정보가 저장되었습니다!\n파일 위치: #{file_path}")
end

#===================== hy_Scene_Data_Import =====================
def hy_scene_data_import
  model = Sketchup.active_model
  pages = model.pages

  file_path = UI.openpanel("장면 데이터 불러오기", "", "JSON 파일|*.json||")
  return unless file_path && File.exist?(file_path)

  file_data = File.read(file_path)
  scene_data = JSON.parse(file_data, symbolize_names: true)

  scene_data.each do |scene|
    new_page = pages.add(scene[:name])

    camera = Sketchup::Camera.new(
      Geom::Point3d.new(scene[:camera][:eye]),
      Geom::Point3d.new(scene[:camera][:target]),
      Geom::Vector3d.new(scene[:camera][:up])
    )
    new_page.camera = camera
    new_page.camera.perspective = scene[:camera][:perspective]
    new_page.camera.fov = scene[:camera][:fov]

    model.shadow_info.merge!(scene[:shadow])
  end

  UI.messagebox("#{scene_data.size}개의 장면이 성공적으로 불러와졌습니다!")
end

#===================== hy_export_scenes =====================
def hy_export_scenes(selected_scenes, extension, prefix)
  model = Sketchup.active_model
  view = model.active_view
  pages = model.pages.select { |p| selected_scenes.include?(p.name) }
  return if pages.empty?

  folder = UI.select_directory(title: "파일을 저장할 폴더를 선택하세요")
  return unless folder

  UI.messagebox("총 #{pages.size}개의 장면을 내보냅니다.\n폴더: #{folder}\n파일 형식: .#{extension}")

  pages.each do |page|
    model.pages.selected_page = page
    sleep(0.5)

    filename = "#{prefix}_#{page.name}.#{extension}"
    filepath = File.join(folder, filename)

    if %w[pdf eps dwg dxf].include?(extension)
      model.export(filepath)
    elsif %w[bmp jpg png tif].include?(extension)
      view.write_image(filepath, view.vpwidth, view.vpheight, true)
    else
      UI.messagebox("지원되지 않는 형식입니다: .#{extension}")
      next
    end

    puts "✔ 장면 '#{page.name}' 저장 완료 (#{filepath})"
  end

  UI.messagebox("장면 내보내기가 완료되었습니다!")
end

#===================== 메뉴 설정 =====================
unless file_loaded? File.basename(__FILE__)
  hy_menu = UI.menu("Extensions").add_submenu("hy_Scene Utility")

  hy_menu.add_item("Multi Scene Export 다중장면 내보내기") { hy_multi_scene_export }
  hy_menu.add_item("Scene Data Export 장면정보 추출하기") { hy_scene_data_export }
  hy_menu.add_item("Scene Data Import 장면정보 인입하기") { hy_scene_data_import }

  dir = Sketchup.find_support_file("Plugins")

  cmd_hy_multi_scene_export = UI::Command.new("Multi_Scene_Export") { hy_multi_scene_export }
  cmd_hy_scene_data_export = UI::Command.new("Scene_Data_Export") { hy_scene_data_export }
  cmd_hy_scene_data_import = UI::Command.new("Scene_Data_Import") { hy_scene_data_import }

  cmd_hy_multi_scene_export.large_icon = cmd_hy_multi_scene_export.small_icon = dir + "/Scene_Utility/Multi_Scene_Export_icon.png"
  cmd_hy_scene_data_export.large_icon = cmd_hy_scene_data_export.small_icon = dir + "/Scene_Utility/Scene_Data_Export_icon.png"
  cmd_hy_scene_data_import.large_icon = cmd_hy_scene_data_import.small_icon = dir + "/Scene_Utility/Scene_Data_Import_icon.png"

  cmd_hy_multi_scene_export.status_bar_text = "Multi Scene Export"
  cmd_hy_scene_data_export.status_bar_text = "Scene Data Export"
  cmd_hy_scene_data_import.status_bar_text = "Scene Data Import"

  cmd_hy_multi_scene_export.tooltip = "다중장면 2D내보내기"
  cmd_hy_scene_data_export.tooltip = "장면의 데이터를 JSON으로 저장"
  cmd_hy_scene_data_import.tooltip = "JSON을 불러와 장면을 복원"

  tb = UI::Toolbar.new("hy Scene Utility")
  tb.add_item cmd_hy_multi_scene_export
  tb.add_item cmd_hy_scene_data_export
  tb.add_item cmd_hy_scene_data_import
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end