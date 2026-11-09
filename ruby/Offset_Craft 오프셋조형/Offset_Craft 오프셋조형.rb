#=====================================================
#  Offset_Craft 오프셋조형
#  만든이 김호영 (@hogiyo95)

#  제작: 2025.07.05
#=====================================================
require 'sketchup.rb'
require File.join(__dir__, 'Offset_Craft', 'hy_Offset_Craft_Subroutine.rb')

class OffsetCraftMouseTool2D
  def initialize
    @flag = false
    @edges = nil
    @vecp = nil
    @distance = 0
    @plane = nil
    @input_pt = Sketchup::InputPoint.new
    @current_pt = nil
    @planeproj_pt = nil
    @edgeproj_pt = nil
    @ordered_vtxs = nil
    @offset_dist = nil
    @offset_dir = nil
    @selected_edges = nil
    @ents = nil
  end

  def activate
    model = Sketchup.active_model
    @ents = model.active_entities
    selection = model.selection
    if selection.empty?
      model.select_tool(nil)
    else 
      if @edges = selection.grep(Sketchup::Edge)
        if @vecp = OffsetCraftUtil.all_same_plane?(@edges)
          @plane = [@edges[0].start.position, @vecp]
          @ordered_vtxs = OffsetCraftUtil.order_vtxs(@edges)
          puts "edges: #{@edges}, vecp: #{@vecp}, plane: #{@plane}, ordered_vtxs: #{@ordered_vtxs}"
        else
          return
        end
      else
        Sketchup::set_status_text("모서리가 선택되지 아니하였습니다.", SB_PROMPT)
        return
      end
    end
    Sketchup::set_status_text("오프셋 거리를 지정해주세요.", SB_PROMPT)
  end

  def deactivate(view)
    view.invalidate
  end
  
  def onMouseMove(flags, x, y, view)
    @input_pt.pick(view, x, y, nil)
    puts "valid?: #{@input_pt.valid?}"
    @current_pt = @input_pt.position
    @planeproj_pt = @current_pt.project_to_plane(@plane)
    @edgeproj_pt = OffsetCraftUtil.project_to_edges(@edges, @planeproj_pt)
    puts "current_pt: #{@current_pt.inspect}"
    puts "planeproj_pt: #{@planeproj_pt.inspect}"
    puts "edgeproj_pt: #{@edgeproj_pt.inspect}"
    view.invalidate
  end

  def onLButtonDown(flags, x, y, view)
    if @edgeproj_pt.nil?
      @input_pt.pick(view, x, y, nil)
      @current_pt = @input_pt.position
      @planeproj_pt = @current_pt.project_to_plane(@plane)
      @edgeproj_pt = OffsetCraftUtil.project_to_edges(@edges, @planeproj_pt)
    end
    puts "flag: #{@flag}, current: #{@current_pt}, plane: #{@planeproj_pt}, edge: #{@edgeproj_pt}"
    @offset_dist = OffsetCraftUtil.calculate_offset_dist(@ordered_vtxs, @planeproj_pt, @edgeproj_pt, @vecp)
    puts "오프셋 거리: #{@offset_dist}"
    model = Sketchup.active_model
    model.start_operation("hy_Offset_To_Face", true)
    OffsetCraftUtil.do_offset(@edges, @ordered_vtxs, @vecp, @offset_dist, @ents)
    model.commit_operation
    Sketchup::set_status_text("오프셋으로 면을 생성하였습니다.", SB_PROMPT)
    reset_tool
    @flag = true
    Sketchup.active_model.select_tool(nil) # 도구 종료
  end

  def onUserText(text, view)
    @offset_dist = text.to_l
    #rescue ArgumentError
    #  view.tooltip = '적절치 않은 거리값입니다.'
    #end
    if @edgeproj_pt.nil?
      @input_pt.pick(view, x, y, nil)
      @current_pt = @input_pt.position
      @planeproj_pt = @current_pt.project_to_plane(@plane)
      @edgeproj_pt = OffsetCraftUtil.project_to_edges(@edges, @planeproj_pt)
    else
      @offset_dir = OffsetCraftUtil.calculate_offset_dist(@ordered_vtxs, @planeproj_pt, @edgeproj_pt, @vecp)
      if (@offset_dir < 0)
        @offset_dist = @offset_dist * -1
      end
      model = Sketchup.active_model
      model.start_operation("hy_Offset_To_Face", true)
      OffsetCraftUtil.do_offset(@edges, @ordered_vtxs, @vecp, @offset_dist, @ents)
      model.commit_operation
      Sketchup::set_status_text("오프셋으로 면을 생성하였습니다.", SB_PROMPT)
      reset_tool
      @flag = true
      Sketchup.active_model.select_tool(nil) # 도구 종료
    end
  end

  def onCancel(reason, view)
    reset_tool
  end

  def reset_tool
    @input_pt.clear
    @current_pt = nil
    @planeproj_pt = nil
    @edgeproj_pt = nil
    @edges = nil
    @vecp = nil
    @distance = 0
    @plane = nil
    @ordered_vtxs = nil
    @offset_dist = nil
    @offset_dir = nil
    @selected_edges = nil
  end

  def draw(view)
    if !@flag && @current_pt && @planeproj_pt && @edgeproj_pt
      view.drawing_color = 'black'
      view.draw_line(@current_pt, @planeproj_pt)
      view.drawing_color = 'magenta'
      view.draw_line(@planeproj_pt, @edgeproj_pt)
      view.drawing_color = 'red'
      view.draw_points([@planeproj_pt], 10, 1)
      view.draw_points([@edgeproj_pt], 10, 1)
    end
    @input_pt.draw(view) if @input_pt.display?
  end

end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  $hogiyo_menu.add_item("hy_Offset To Face 오프셋으로면만들기") do
    Sketchup.active_model.select_tool(OffsetCraftMouseTool2D.new)
  end

  plugin_dir = File.join(__dir__, "Offset_Craft")

  cmd_hy_offset_to_face = UI::Command.new("hy_Offset_To_Face") do
    Sketchup.active_model.select_tool(OffsetCraftMouseTool2D.new)
  end
  cmd_hy_offset_to_face.large_icon = cmd_hy_offset_to_face.small_icon = File.join(plugin_dir, "Offset_To_Face.png")
  cmd_hy_offset_to_face.status_bar_text = "Offset To Face"
  cmd_hy_offset_to_face.tooltip = "오프셋으로 면만들기"

  tb = UI::Toolbar.new("hy_Offset_To_Face")
  tb.add_item cmd_hy_offset_to_face
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end