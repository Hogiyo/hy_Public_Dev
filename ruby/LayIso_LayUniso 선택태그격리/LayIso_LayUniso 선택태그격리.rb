#=====================================================
#  LayIso_LayUniso 선택태그격리
#  만든이 김호영 (@hogiyo95)

#  캐드의 LAYISO, LAYUNISO에서 착안하여,
#  선택한 태그만 보이도록 하거나
#  원래 가시성 상태로 되돌리는 
#  두 가지 기능을 제공합니다.
#  Untagged는 가시성이 유지됩니다.

#  제작: 2024.11.13
#=====================================================
require 'sketchup.rb'

#===================== 전역 변수 =====================
@previous_layer_visibility = {}

#===================== 태그 격리 기능 =====================
def hy_layiso
  model = Sketchup.active_model
  selection = model.selection
  layers = model.layers
  active_path = model.active_path
  active_path_layers = []

  if selection.empty?
    UI.messagebox("격리할 태그가 있는 객체를 선택해주세요.")
    return
  end
  if active_path
    # 활성 경로에 속한 모든 태그를 추적
    active_path_layers = active_path.map do |entity|
      entity.layer if entity.respond_to?(:layer)
    end.compact.uniq
  end
  # 선택된 객체의 태그만 보이게 설정
  model.start_operation("hy_LayIso", true)
  if @previous_layer_visibility.nil? || @previous_layer_visibility.empty?
    layers.each do |layer|
      @previous_layer_visibility[layer] = layer.visible?
      next if active_path_layers.include?(layer)
      layer.visible = false unless selection.any? { |yoso| yoso.layer == layer }
    end
  else
    layers.each do |layer|
      next if active_path_layers.include?(layer)
      layer.visible = false unless selection.any? { |yoso| yoso.layer == layer }
    end
  end
  
  selection.each { |yoso| yoso.layer.visible = true if yoso.respond_to?(:layer) }
  model.commit_operation
end

#===================== 태그 가시성 복원 기능 =====================
def hy_layuniso
  model = Sketchup.active_model
  if @previous_layer_visibility.nil? || @previous_layer_visibility.empty?
    UI.messagebox("이전 가시성 상태가 없습니다. 먼저 hy_LayIso를 실행하세요.")
    return
  end

  model.start_operation("hy_LayUniso", true)
  
  @previous_layer_visibility.each do |layer, visibility|
    layer.visible = visibility
  end
  
  model.commit_operation
  @previous_layer_visibility.clear
end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_LayIso_LayUniso")

  hogiyo_menu.add_item("hy_LayIso 선택태그격리") { hy_layiso }
  hogiyo_menu.add_item("hy_LayUniso 태그가시성복원") { hy_layuniso }

  plugin_dir = File.join(__dir__, "LayIso_LayUniso")

  cmd_hy_layiso = UI::Command.new("hy_LayIso") { hy_layiso }
  cmd_hy_layiso.large_icon = cmd_hy_layiso.small_icon = File.join(plugin_dir, "LayIso_icon.png")
  cmd_hy_layiso.status_bar_text = "LayIso"
  cmd_hy_layiso.tooltip = "선택한 태그만 보이도록 격리"

  cmd_hy_layuniso = UI::Command.new("hy_LayUniso") { hy_layuniso }
  cmd_hy_layuniso.large_icon = cmd_hy_layuniso.small_icon = File.join(plugin_dir, "LayUniso_icon.png")
  cmd_hy_layuniso.status_bar_text = "LayUniso"
  cmd_hy_layuniso.tooltip = "이전 태그 가시성 복원"

  tb = UI::Toolbar.new("hy_LayIso_LayUniso")
  tb.add_item cmd_hy_layiso
  tb.add_item cmd_hy_layuniso
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end