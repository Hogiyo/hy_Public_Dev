#=====================================================
#  ReSelect 이전선택복구
#  만든이 김호영 (@hogiyo95)

#  객체 선택/해제시 자동으로 
#  마지막 선택 상태를 저장합니다.
#  선택이 실수로 풀렸을 경우, 
#  마지막으로 선택했던 객체들을 
#  복원할 수 있습니다.
#  2020버전 아래에서는 중첩경로가 
#  바뀌면 작동하지 않습니다.

#  제작: 2025.06.28
#=====================================================
require 'sketchup.rb'

class ReSelectTool
  @@now_selection = []
  @@last_selection = []
  @@last_nilp = true
  
  def self.save_current_selection
    model = Sketchup.active_model
    sel = model.selection
    if !sel.empty?
      @@last_selection = @@now_selection
      @@now_selection = {
        :entities => sel.to_a,
        :path     => model.active_path
      }
      @@last_nilp = false
    else
      @@last_nilp = true
    end
  end
  
  def activate
    model = Sketchup.active_model
    if @@last_nilp
      @@last_selection = @@now_selection
    end
    last_dat = @@last_selection
    return if last_dat.nil?
    last_entities = last_dat[:entities]
    last_path = last_dat[:path]
    now_path = model.active_path
    selection = model.selection
    valid_selection = []

    if (last_path != now_path)
      model.close_active until model.active_path.nil?
      if last_path
        model.active_path = last_path
      end
    end
    last_entities.each do |entity|
      if entity.valid?
        valid_selection << entity
      end
    end
    selection.clear
    selection.add(valid_selection)
    model.select_tool(nil)
  end

end

#===================== 옵저버 정의 =====================
class ReSelectObserver < Sketchup::SelectionObserver
  def onSelectionAdded(selection, entity)
    #puts "선택추가확인"
    ReSelectTool.save_current_selection
  end

  def onSelectionBulkChange(selection)
    #puts "선택벌채확인"
    ReSelectTool.save_current_selection
  end

  def onSelectionRemoved(selection, entity)
    #puts "선택제외확인"
    ReSelectTool.save_current_selection
  end

  def onSelectionCleared(selection)
    #puts "선택해제확인"
    ReSelectTool.save_current_selection
  end
end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  sel = Sketchup.active_model.selection
  sel.add_observer(ReSelectObserver.new)

  add_separator_to_menu("Plugin")
  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_ReSelect")
  
  hogiyo_menu.add_item("hy_ReSelect 이전선택복구") do
    Sketchup.active_model.select_tool(ReSelectTool.new)
  end

  plugin_dir = File.join(__dir__, "ReSelect")

  cmd_hy_reselect = UI::Command.new("hy_ReSelect") do
    Sketchup.active_model.select_tool(ReSelectTool.new)
  end
  cmd_hy_reselect.large_icon = cmd_hy_reselect.small_icon = File.join(plugin_dir, "ReSelect.png")
  cmd_hy_reselect.status_bar_text = "ReSelect"
  cmd_hy_reselect.tooltip = "이전 선택을 복구"

  tb = UI::Toolbar.new("hy_ReSelect")
  tb.add_item cmd_hy_reselect
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end