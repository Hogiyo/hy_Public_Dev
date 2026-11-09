#=====================================================
#  SetAlt_ShowAlt 대안보여주기
#  만든이 김호영 (@hogiyo95)

#  현재 모델에서 객체와 태그의 가시성 상태를 
#  저장(SetAlt)하고, 저장된 상태를 불러와(ShowAlt) 
#  전환할 수 있는 기능을 제공합니다.
#  프로그램을 닫아도 저장된 대안을 사용가능합니다.
#  모든 대안을 비교해서 달라진 부분만 바꿔주므로
#  다양한 장면에서 사용 가능합니다.
#  루비가 없는 분들을 위해 장면으로 저장해줍시다.

#  제작: 2024.11.19
#=====================================================
require 'sketchup.rb'
require 'json'

#===================== 속성 딕셔너리 키 =====================
DICT_NAME = "VisibilityAltStates"

#===================== 가시성 상태 저장 =====================
def hy_set_alt
  model = Sketchup.active_model
  entities = model.entities
  layers = model.layers

  # 동적으로 기본값 설정
  alt_states = model.attribute_dictionary(DICT_NAME, true)
  existing_keys = alt_states.keys.map(&:to_i) rescue []
  next_alt = (existing_keys.max || 0) + 1

  # 사용자 입력
  prompts = ["몇 번 대안으로 저장할까요?"]
  defaults = [next_alt]
  input = UI.inputbox(prompts, defaults, "Set Alt")
  return unless input

  alt_number = input[0].to_i

  # 가시성 상태 저장
  visibility_state = {
    entities: entities.each_with_object({}) do |entity, hash|
      hash[entity.persistent_id.to_s] = entity.hidden? # ID를 String으로 변환
    end,
    layers: layers.each_with_object({}) do |layer, hash|
      hash[layer.name.to_s] = layer.visible? # 태그 이름도 String으로 변환
    end
  }

  # 속성 딕셔너리에 저장
  alt_states[alt_number.to_s] = JSON.generate(visibility_state)
  UI.messagebox("가시성 상태가 '대안#{alt_number}'으로 저장되었습니다.")
end
#===================== 가시성 상태 비교 =====================
def hy_calculate_differences(target_state)
  model = Sketchup.active_model
  alt_states = model.attribute_dictionary(DICT_NAME, false)
  return { entities: {}, layers: {} } if alt_states.nil?

  # 모든 대안 데이터 로드
  all_states = alt_states.keys.map do |key|
    JSON.parse(alt_states[key], symbolize_names: true)
  end

  # 변화된 상태 초기화
  changed_entities = {}
  changed_layers = {}

  all_states.each do |state|
    # 엔티티 변화 상태 계산
    state[:entities].each do |id, hidden|
      if target_state[:entities][id] != hidden
        changed_entities[id] = target_state[:entities][id]
      end
    end

    # 태그 변화 상태 계산
    state[:layers].each do |name, visible|
      if target_state[:layers][name] != visible
        changed_layers[name] = target_state[:layers][name]
      end
    end
  end

  { entities: changed_entities, layers: changed_layers }
end
#===================== 엔티티 탐색 =====================
def hy_find_entity_by_symbol_id(entities, target_symbol)
  target_id = target_symbol.to_s.to_i # 심볼 키를 Integer로 변환
  entities.each do |entity|
    return entity if entity.persistent_id == target_id

    if entity.is_a?(Sketchup::Group) || entity.is_a?(Sketchup::ComponentInstance)
      found_entity = hy_find_entity_by_symbol_id(entity.definition.entities, target_symbol)
      return found_entity if found_entity
    end
  end
  nil
end
#===================== 가시성 상태 복원 =====================
def hy_show_alt
  model = Sketchup.active_model

  # 속성 딕셔너리 가져오기
  alt_states = model.attribute_dictionary(DICT_NAME, false)
  return UI.messagebox("저장된 대안이 없습니다.") if alt_states.nil?

  # 저장된 Alt 목록 가져오기
  existing_keys = alt_states.keys.map(&:to_i).sort
  return UI.messagebox("저장된 대안이 없습니다.") if existing_keys.empty?

  default_alt = existing_keys.min

  # 사용자 입력
  alt_list = existing_keys.join(", ")
  message = "대안 #{alt_list} 中 "
  prompts = [message]
  defaults = [default_alt]
  input = UI.inputbox(prompts, defaults, "Show Alt")
  return unless input

  alt_number = input[0].to_i
  state_data = alt_states[alt_number.to_s]
  if state_data.nil?
    UI.messagebox("#{alt_number}번 대안이 없습니다. 먼저 저장(SetAlt)하세요.")
    return
  end

  # JSON 복원
  target_state = JSON.parse(state_data, symbolize_names: true)

  # 변화된 상태 계산
  differences = hy_calculate_differences(target_state)
  puts differences

  # 엔티티 복원
  differences[:entities].each do |entity_symbol, hiddenp|
    #puts "복원전 - 엔티티 ID: #{entity_symbol}, Hidden: #{hiddenp}" # 디버깅 출력
    entity = hy_find_entity_by_symbol_id(model.entities, entity_symbol)
    if entity && entity.valid?
      entity.hidden = hiddenp if !hiddenp.nil?
      #puts "복원 - 엔티티 ID: #{entity_symbol}, Hidden: #{hiddenp}" # 디버깅 출력
    else
      puts "엔티티 ID: #{entity_symbol}는 저장된 데이터에 존재하지 않습니다."
    end
  end

  # 태그 복원
  differences[:layers].each do |layer_name, visiblep|
    #puts "복원전 - 태그 이름: #{layer_name}, Visible: #{visiblep}" # 디버깅 출력
    layer = model.layers[layer_name.to_s] # 심볼을 문자열로 변환 후 접근
    if layer
      layer.visible = visiblep unless visiblep.nil?
      #puts "복원 - 태그 이름: #{layer_name}, Visible: #{visiblep}" # 디버깅 출력
    else
      puts "태그 이름: #{layer_name}는 저장된 데이터에 존재하지 않습니다."
    end
  end

end
#===================== 대안 삭제 =====================
def hy_del_alt
  model = Sketchup.active_model

  # 저장된 대안 가져오기
  alt_states = model.attribute_dictionary(DICT_NAME, false)
  return UI.messagebox("저장된 대안이 없습니다.") if alt_states.nil?

  # 저장된 Alt 목록 가져오기
  existing_keys = alt_states.keys.map(&:to_i).sort
  return UI.messagebox("저장된 대안이 없습니다.") if existing_keys.empty?

  # 사용자 입력
  alt_list = existing_keys.join(", ")
  message = "현재 저장된 대안: #{alt_list}\n\n삭제할 대안 번호를 입력하세요:"
  prompts = [message]
  defaults = [existing_keys.first]
  input = UI.inputbox(prompts, defaults, "Delete Alt")
  return unless input

  alt_number = input[0].to_i
  alt_key = alt_number.to_s

  if alt_states.keys.include?(alt_key)
    alt_states.delete_key(alt_key) # 개별 속성 삭제
    UI.messagebox("#{alt_number}번 대안이 삭제되었습니다.")

    # 딕셔너리가 비었으면 속성 자체를 제거
    if alt_states.keys.empty?
      model.delete_attribute(DICT_NAME)
    end
  else
    UI.messagebox("#{alt_number}번 대안이 존재하지 않습니다.")
  end
end
#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  $hogiyo_menu.add_item("hy_SetAlt 대안저장") { hy_set_alt }
  $hogiyo_menu.add_item("hy_ShowAlt 대안호출") { hy_show_alt }
  $hogiyo_menu.add_item("hy_DelAlt 대안삭제") { hy_del_alt }

  plugin_dir = File.join(__dir__, "SetAlt_ShowAlt")

  # Set Alt 툴바
  cmd_hy_set_alt = UI::Command.new("SetAlt") { hy_set_alt }
  cmd_hy_set_alt.large_icon = cmd_hy_set_alt.small_icon = File.join(plugin_dir, "SetAlt_icon.png")
  cmd_hy_set_alt.status_bar_text = "SetAlt"
  cmd_hy_set_alt.tooltip = "대안을 저장"

  # Show Alt 툴바
  cmd_hy_show_alt = UI::Command.new("ShowAlt") { hy_show_alt }
  cmd_hy_show_alt.large_icon = cmd_hy_show_alt.small_icon = File.join(plugin_dir, "ShowAlt_icon.png")
  cmd_hy_show_alt.status_bar_text = "ShowAlt"
  cmd_hy_show_alt.tooltip = "저장된 대안을 호출"

  # Delete Alt 툴바
  cmd_hy_del_alt = UI::Command.new("DelAlt") { hy_del_alt }
  cmd_hy_del_alt.large_icon = cmd_hy_del_alt.small_icon = File.join(plugin_dir, "DelAlt_icon.png")
  cmd_hy_del_alt.status_bar_text = "DelAlt"
  cmd_hy_del_alt.tooltip = "저장된 대안을 삭제"

  # 툴바 추가
  tb = UI::Toolbar.new("hy_SetAlt_ShowAlt")
  tb.add_item cmd_hy_set_alt
  tb.add_item cmd_hy_show_alt
  tb.add_item cmd_hy_del_alt
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end