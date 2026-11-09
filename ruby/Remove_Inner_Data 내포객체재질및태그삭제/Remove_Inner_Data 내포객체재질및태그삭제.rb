#=====================================================
#  Remove_Inner_Data 내포객체재질및태그삭제
#  만든이 김호영 (@hogiyo95)

#  이 스크립트는 선택한 객체 내부의 
#  모든 재질을 삭제하거나
#  모든 태그를 Untagged로 설정하는 
#  두 가지 기능을 제공합니다.
#  객체 내부에 콤포넌트가 있을 경우, 
#  해당 콤포넌트의 데이터도
#  삭제되거나 Untagged로 변경되므로 
#  사용시 유의하시기 바랍니다.

#  제작: 2024.11.12
#=====================================================
require 'sketchup.rb'

#===================== 재질 삭제 기능 =====================
def remove_inner_materials(entity, is_top_level)
  if (entity.is_a?(Sketchup::Group) || entity.is_a?(Sketchup::ComponentInstance))
    entity.definition.entities.each { |yoso| remove_inner_materials(yoso, false) }
    if !is_top_level 
        entity.material = nil if entity.respond_to?(:material=)
    end
    
  elsif (entity.is_a?(Sketchup::Face) && !is_top_level)
    entity.back_material = nil
    entity.material = nil if entity.respond_to?(:material=)
  end
end

def remove_inner_materials_process
  model = Sketchup.active_model
  selection = model.selection
  
  if selection.empty?
    UI.messagebox("내부재질을 삭제할 객체를 선택해주세요.")
  else
    model.start_operation("내포객체재질삭제", true)
    selection.each { |yoso| remove_inner_materials(yoso, true) }
    model.commit_operation
  end
end

#===================== 태그 삭제 기능 =====================
def remove_inner_tags(entity, is_top_level)
  if (entity.is_a?(Sketchup::Group) || entity.is_a?(Sketchup::ComponentInstance))
    entity.definition.entities.each { |yoso| remove_inner_tags(yoso, false) }
    if !is_top_level 
        entity.layer = 'Untagged' if entity.respond_to?(:layer=)
    end
    
  elsif !is_top_level
    entity.layer = 'Untagged' if entity.respond_to?(:layer=)
  end
end

def remove_inner_tags_process
  model = Sketchup.active_model
  selection = model.selection
  
  if selection.empty?
    UI.messagebox("내부 태그를 삭제할 객체를 선택해주세요.")
  else
    model.start_operation("내포객체태그삭제", true)
    selection.each { |yoso| remove_inner_tags(yoso, true) }
    model.commit_operation
  end
end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_Remove Inner Data")

  hogiyo_menu.add_item("Remove Inner Materials 내포객체재질삭제") { remove_inner_materials_process }
  hogiyo_menu.add_item("Remove Inner Tags 내포객체태그삭제") { remove_inner_tags_process }

  plugin_dir = File.join(__dir__, "Remove_Inner_Data")

  cmd_materials = UI::Command.new("Remove_Inner_Materials") { remove_inner_materials_process }
  cmd_materials.large_icon = cmd_materials.small_icon = File.join(plugin_dir, "Remove_Inner_Materials_icon.png")
  cmd_materials.status_bar_text = "Remove Inner Materials"
  cmd_materials.tooltip = "내포된 객체의 재질 삭제"

  cmd_tags = UI::Command.new("Remove_Inner_Tags") { remove_inner_tags_process }
  cmd_tags.large_icon = cmd_tags.small_icon = File.join(plugin_dir, "Remove_Inner_Tags_icon.png")
  cmd_tags.status_bar_text = "Remove Inner Tags"
  cmd_tags.tooltip = "내포된 객체의 태그를 Untagged로 설정"

  tb = UI::Toolbar.new("hy_Remove Inner Data")
  tb.add_item cmd_materials
  tb.add_item cmd_tags
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end