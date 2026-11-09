#=====================================================
#  Vector_Scale 벡터스케일
#  만든이 김호영 (@hogiyo95)

#  세 점 선택을 통해 스케일을 조정합니다.
#  두 점으로 방향과 원본 길이를 정의하고,
#  세 번째 점을 통해 변경될 길이를 확정합니다.
#  첫점의 위치는 스케일 조정 후에도 고정됩니다.
#  hy_Vector Scale 한 방향의 축으로만 스케일 조정
#  hy_Vector Scale Uniform 전방향 스케일 조정

#  제작: 2024.12.11
#=====================================================
require 'sketchup.rb'

class VectorScaleTool
  def initialize
    @state = 0
    @input_point1 = Sketchup::InputPoint.new
    @input_point2 = Sketchup::InputPoint.new
    @input_point3 = Sketchup::InputPoint.new
    @lock_axis = nil
    @pnt1 = nil
    @pnt2 = nil
    @pnt3 = nil
    @pnt0 = nil
    @vector1 = nil
    @vector2 = nil
    @vector0 = nil
    @scale_vector = nil
    @veccolor = nil
    @original_x = nil
    @original_y = nil
    @original_z = nil
    @original_length = nil
    @ucschangep = nil
  end

  def activate
    @model = Sketchup.active_model
  end

  def hy_vector_scale_activate
    @uniformp = false
    Sketchup::set_status_text("기준점을 선택하세요.(단축스케일)", SB_PROMPT)
  end

  def hy_uniform_scale_activate
    @uniformp = true
    Sketchup::set_status_text("기준점을 선택하세요.(전방향스케일)", SB_PROMPT)
  end

  def deactivate(view)
    view.invalidate
  end

  def current_ucs
    tr = @model.edit_transform # 로컬(컨텍스트) -> WCS
    inv = tr.inverse
    # 로컬 단위축을 WCS로 변환
    x = Geom::Vector3d.new(1,0,0).transform(tr); x.length = 1.0 if x.valid?
    y = Geom::Vector3d.new(0,1,0).transform(tr); y.length = 1.0 if y.valid?
    z = Geom::Vector3d.new(0,0,1).transform(tr); z.length = 1.0 if z.valid?
    origin = ORIGIN.transform(tr) # 로컬 원점의 WCS 위치
    { origin: origin, x: x, y: y, z: z, tr: tr, inv: inv }
  end

  def onKeyDown(key, repeat, flags, view)
    # 축 고정 (Arrow Keys)
    if @state == 1
      ucs = current_ucs
      case key
      when VK_RIGHT
        @lock_axis = ucs[:x]
        #@lock_axis = Geom::Vector3d.new(1, 0, 0) # X축 고정
        @veccolor = 'red'
      when VK_LEFT
        @lock_axis = ucs[:y]
        #@lock_axis = Geom::Vector3d.new(0, 1, 0) # Y축 고정
        @veccolor = 'lime'
      when VK_UP
        @lock_axis = ucs[:z]
        #@lock_axis = Geom::Vector3d.new(0, 0, 1) # Z축 고정
        @veccolor = 'blue'
      when VK_DOWN
        @lock_axis = nil # 축 고정 해제
        @veccolor = nil
      end
      view.invalidate
    end
  end

  def project_to_vector(point, vector, origin)
    # 점에서 기준점까지의 벡터 계산
    vector_to_point = Geom::Vector3d.new(point.x - origin.x, point.y - origin.y, point.z - origin.z)
    
    # 매개변수 maegae 계산
    return point if vector.dot(vector).zero?
    maegae = vector_to_point.dot(vector) / vector.dot(vector)
    
    # 투영된 점 계산
    projection_x = origin.x + maegae * vector.x
    projection_y = origin.y + maegae * vector.y
    projection_z = origin.z + maegae * vector.z
    
    # 투영점 반환
    Geom::Point3d.new(projection_x, projection_y, projection_z)
  end

  def onMouseMove(flags, x, y, view)
    case @state
    when 0
      @input_point1.pick(view, x, y, nil)
      view.invalidate
    when 1
      @input_point2.pick(view, x, y, nil)
      @pnt0 = @input_point2.position
      if @lock_axis
        @pnt2 = project_to_vector(@pnt0, @lock_axis, @pnt1)
      else
        @pnt2 = @pnt0
      end
      view.invalidate
    when 2
      @input_point3.pick(view, x, y, nil)
      @pnt0 = @input_point3.position
      @pnt3 = project_to_vector(@pnt0, @vector0, @pnt1)
      view.invalidate
    end
  end

  def onLButtonDown(flags, x, y, view)
    case @state
    when 0
      @input_point1.pick(view, x, y, nil)
      @pnt1 = @input_point1.position
      @state = 1
      Sketchup::set_status_text("방향과 원본 길이를 정의하세요.", SB_PROMPT)
    when 1
      @input_point2.pick(view, x, y, nil)
      @pnt0 = @input_point2.position
      if @lock_axis
        @pnt2 = project_to_vector(@pnt0, @lock_axis, @pnt1)
      else
        @pnt2 = @pnt0
      end
      i = 0
      @original_x = @pnt2.x - @pnt1.x
      if @original_x.zero?
        i = 1 + i
      end
      @original_y = @pnt2.y - @pnt1.y
      if @original_y.zero?
        i = 1 + i
      end
      @original_z = @pnt2.z - @pnt1.z
      if @original_z.zero?
        i = 1 + i
      end
      @vector1 = Geom::Vector3d.new(@original_x, @original_y, @original_z)
      @original_length = @vector1.length
      @vector0 = @vector1.normalize
      if i < 2
        @ucschangep = true
      else
        @ucschangep = false
      end
      @state = 2
      Sketchup::set_status_text("변경할 길이를 정의하세요.", SB_PROMPT)
    when 2
      @input_point3.pick(view, x, y, nil)
      @pnt0 = @input_point3.position
      @pnt3 = project_to_vector(@pnt0, @vector0, @pnt1)
      vector_x = @pnt3.x - @pnt1.x
      vector_y = @pnt3.y - @pnt1.y
      vector_z = @pnt3.z - @pnt1.z
      @vector2 = Geom::Vector3d.new(vector_x, vector_y, vector_z)
      new_length = @vector2.length
      dot_product = @vector0.dot(@vector2.normalize)
      scale_factor = (new_length / @original_length) * dot_product
      @model.start_operation("hy_Vector_Scale", true)
      if @uniformp
        rem_entities = []
        @model.selection.each do |entity|
          if entity.respond_to?(:transformation)
            scale_transformation = Geom::Transformation.scaling(@pnt1, scale_factor, scale_factor, scale_factor)
            entity.transform!(scale_transformation)
          else
            rem_entities << entity
          end
        end
        if !(rem_entities.empty?)
          scale_transformation = Geom::Transformation.scaling(@pnt1, scale_factor, scale_factor, scale_factor)
          @model.active_entities.transform_entities(scale_transformation, rem_entities)
        end
      elsif @ucschangep
        x_axis, y_axis, z_axis = @vector0.axes
        ucs_transformation = Geom::Transformation.axes(@pnt1, x_axis, y_axis, z_axis)
        inverse_transformation = ucs_transformation.inverse
        ucs_pnt1 = @pnt1.transform(inverse_transformation)
        rem_entities = []
        @model.selection.each do |entity|
          if entity.respond_to?(:transformation)
            entity.transform!(inverse_transformation)
            scale_transformation = Geom::Transformation.scaling(ucs_pnt1, 1, 1, scale_factor)
            entity.transform!(scale_transformation)
            entity.transform!(ucs_transformation)
          else
            rem_entities << entity
          end
        end
        if !(rem_entities.empty?)
          act_entites = @model.active_entities
          act_entites.transform_entities(inverse_transformation, rem_entities)
          scale_transformation = Geom::Transformation.scaling(ucs_pnt1, 1, 1, scale_factor)
          act_entites.transform_entities(scale_transformation, rem_entities)
          act_entites.transform_entities(ucs_transformation, rem_entities)
        end
      else
        if @original_x == 0
          vector_x = 1
        else
          vector_x = scale_factor
        end
        if @original_y == 0
          vector_y = 1
        else
          vector_y = scale_factor
        end
        if @original_z == 0
          vector_z = 1
        else
          vector_z = scale_factor
        end
        rem_entities = []
        @model.selection.each do |entity|
          if entity.respond_to?(:transformation)
            scale_transformation = Geom::Transformation.scaling(@pnt1, vector_x, vector_y, vector_z)
            entity.transform!(scale_transformation)
          else
            rem_entities << entity
          end
        end
        if !(rem_entities.empty?)
          scale_transformation = Geom::Transformation.scaling(@pnt1, vector_x, vector_y, vector_z)
          @model.active_entities.transform_entities(scale_transformation, rem_entities)
        end
      end
      @model.commit_operation
      Sketchup::set_status_text("축척 조정이 완료되었습니다.", SB_PROMPT)
      reset_tool
      @state = 3
      @model.select_tool(nil) # 도구 종료
    end
  end

  def onCancel(reason, view)
    reset_tool
  end

  def reset_tool
    @input_point1.clear
    @input_point2.clear
    @input_point3.clear
    @lock_axis = nil
    @pnt1 = nil
    @pnt2 = nil
    @pnt3 = nil
    @pnt0 = nil
    @vector1 = nil
    @vector2 = nil
    @vector0 = nil
    @scale_vector = nil
    @veccolor = nil
    @original_x = nil
    @original_y = nil
    @original_z = nil
    @original_length = nil
    @ucschangep = nil
    @model = nil
  end

  def draw(view)
    case @state
    when 1
      if @pnt1 && @pnt2 && @pnt0
        if @veccolor
          view.drawing_color = @veccolor
        end
        view.draw_line(@pnt1, @pnt2)
        view.drawing_color = 'red'
        view.draw_points([@pnt0], 10, 1)
        view.draw_points([@pnt2], 10, 1)
        view.drawing_color = 'black'
      end
    when 2
      if @pnt1 && @pnt3 && @pnt0
        if @veccolor
          view.drawing_color = @veccolor
        else
          view.drawing_color = 'magenta'
        end
        view.draw_line(@pnt1, @pnt3)
        view.drawing_color = 'red'
        view.draw_points([@pnt0], 10, 1)
        view.draw_points([@pnt3], 10, 1)
        view.drawing_color = 'black'
      end
    end
    @input_point1.draw(view) if @input_point1.display?
    @input_point2.draw(view) if @input_point2.display?
    @input_point3.draw(view) if @input_point3.display?
  end
end

#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_Vector_Scale")

  hogiyo_menu.add_item("hy_Vector Scale 벡터스케일(단축)") do
    tool = VectorScaleTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_vector_scale_activate
  end
  hogiyo_menu.add_item("hy_Vector Scale Uniform 벡터스케일(전방향)") do
    tool = VectorScaleTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_uniform_scale_activate
  end

  plugin_dir = File.join(__dir__, "Vector_Scale")

  cmd_hy_vector_scale = UI::Command.new("hy_Vector_Scale") do
    tool = VectorScaleTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_vector_scale_activate
  end
  cmd_hy_vector_scale.large_icon = cmd_hy_vector_scale.small_icon = File.join(plugin_dir, "Vector_Scale_icon.png")
  cmd_hy_vector_scale.status_bar_text = "Vector Scale"
  cmd_hy_vector_scale.tooltip = "3점선택으로 단축스케일 조정"

  cmd_hy_vector_scale_uniform = UI::Command.new("hy_Vector_Scale_Uniform") do
    tool = VectorScaleTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_uniform_scale_activate
  end
  cmd_hy_vector_scale_uniform.large_icon = cmd_hy_vector_scale_uniform.small_icon = File.join(plugin_dir, "Vector_Scale_Uniform_icon.png")
  cmd_hy_vector_scale_uniform.status_bar_text = "Vector Scale Uniform"
  cmd_hy_vector_scale_uniform.tooltip = "3점선택으로 전방향스케일 조정"

  tb = UI::Toolbar.new("hy_Vector_Scale")
  tb.add_item cmd_hy_vector_scale
  tb.add_item cmd_hy_vector_scale_uniform
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end