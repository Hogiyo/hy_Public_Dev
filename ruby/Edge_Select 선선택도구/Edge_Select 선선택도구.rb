#=====================================================
#  Edge_Select 선선택도구
#  만든이 김호영 (@hogiyo95)

#  Loose_Edge_Select 면을 형성하지않는 선 선택
#    선택객체 중 면을 형성하지않는 선을 제외한
#    나머지 객체의 선택을 해제합니다.
#  Inner_Edge_Select 평면내부선 선택
#    선택객체 중 평면의 외곽라인을 제외한
#    내부의 선만 선택합니다.
#  Inner_Edge_Select_with_Material 재질고려
#    평면내부선을 선택하되, 같은 재질 안의
#    선만 걸러서 선택합니다.
#  불필요한 선을 걸러낼 때
#  유용하게 사용될 수 있습니다.

#  제작: 2024.12.17
#=====================================================
require 'sketchup.rb'

def select_loose_edges
  model = Sketchup.active_model
  selection = model.selection

  # 선택된 객체가 비어있는 경우 경고창 표시
  if selection.empty?
    UI.messagebox("먼저 객체를 선택해주세요!")
    return
  end

  model.start_operation("면을 형성하지않는 선만 선택", true)

  # 면과 연결되지 않은 선만 저장할 배열
  loose_edges = []

  # 선택된 객체를 순회하며 조건 검사
  selection.each do |entity|
    # 객체가 선(Sketchup::Edge)인지 확인
    if entity.is_a?(Sketchup::Edge)
      # 연결된 면이 없는 경우만 저장
      loose_edges << entity if entity.faces.empty?
    end
  end

  # 선택을 갱신: loose_edges만 선택
  selection.clear
  selection.add(loose_edges)

  model.commit_operation

  # 결과 메시지 출력
  puts "면을 형성하지 않는 선 #{loose_edges.size}개를 선택했습니다."
end

def select_inner_edges (materialp)
  model = Sketchup.active_model
  selection = model.selection

  if selection.empty?
    UI.messagebox("먼저 객체를 선택해주세요!")
    return
  end

  model.start_operation("동일 평면 내부선 선택", true)

  inner_edges = []       # 동일 평면 내부선 저장
  processed_faces = []      # 처리한 면 저장

  # 선택된 객체에서 선만 검사
  selection.grep(Sketchup::Edge).each do |edge|
    if !edge.smooth?
      edgefaces = edge.faces
      facelen = edgefaces.length
      if (facelen > 1)
        flag = false
        i = 0
        face = edgefaces[i]
        oldvec = face.normal
        if materialp
          fmat = face.material
          bmat = face.back_material
          if fmat
            oldmat = fmat
          elsif bmat
            oldmat = bmat
          else
            oldmat = nil
          end
        end
        while ((i < (facelen - 1)) && !flag)
          i += 1
          face = edgefaces[i]
          vec = face.normal
          if !vec.parallel?(oldvec)
            flag = true
          end
          if materialp
            fmat = face.material
            bmat = face.back_material
            if fmat
              mat = fmat
            elsif bmat
              mat = bmat
            else
              mat = nil
            end
            if oldmat != mat
              flag = true
            end
          end
        end
        if !flag
          inner_edges << edge
        end
      end
    end
  end
  # 중복 제거 및 선택 갱신
  selection.clear
  selection.add(inner_edges.uniq) # 동일 평면 내부선 선택
  model.commit_operation

  puts "평면내부선 #{inner_edges.uniq.size}개를 선택했습니다."
end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_Edge_Select")

  hogiyo_menu.add_item("Loose Edge Select 면과 연결되지 않은 선 선택") { select_loose_edges }
  hogiyo_menu.add_item("Inner Edge Select 동일평면 내부 선 선택") { select_inner_edges(false) }
  hogiyo_menu.add_item("Inner Edge Select with Material 동일평면, 동일재질 내부 선 선택") { select_inner_edges(true) }

  plugin_dir = File.join(__dir__, "Edge_Select")

  cmd_hy_loose_edge = UI::Command.new("Loose_Edge_Select") { select_loose_edges }
  cmd_hy_inner_edge = UI::Command.new("Inner_Edge_Select") { select_inner_edges(false) }
  cmd_hy_inner_edge_wm = UI::Command.new("Inner_Edge_Select_with_Material") { select_inner_edges(true) }

  cmd_hy_loose_edge.large_icon = cmd_hy_loose_edge.small_icon = File.join(plugin_dir, "Loose_Edge_Select_icon.png")
  cmd_hy_inner_edge.large_icon = cmd_hy_inner_edge.small_icon = File.join(plugin_dir, "Inner_Edge_Select_icon.png")
  cmd_hy_inner_edge_wm.large_icon = cmd_hy_inner_edge_wm.small_icon = File.join(plugin_dir, "Inner_Edge_Select_with_Material_icon.png")

  cmd_hy_loose_edge.status_bar_text = "Loose Edge Select"
  cmd_hy_inner_edge.status_bar_text = "Inner Edge Select"
  cmd_hy_inner_edge_wm.status_bar_text = "Inner Edge Select with Material"

  cmd_hy_loose_edge.tooltip = "면과 연결되지 않은 선만 선택"
  cmd_hy_inner_edge.tooltip = "평면내부선 선택"
  cmd_hy_inner_edge_wm.tooltip = "평면 및 재질내부선 선택"

  tb = UI::Toolbar.new("hy_Edge_Select")
  tb.add_item cmd_hy_loose_edge
  tb.add_item cmd_hy_inner_edge
  tb.add_item cmd_hy_inner_edge_wm
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end