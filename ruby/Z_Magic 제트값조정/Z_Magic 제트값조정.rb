#=====================================================
#  Z_Magic 제트값조정
#  만든이 김호영 (@hogiyo95)

#  Z_Match 선택된 요소의 Z값을 일치시킵니다.
#    선택된 선분들의 모든 정점을 하나의 
#    Z값에 맞춰 평탄화합니다.
#    찌그러진 면을 평면으로 복원할 때 유용합니다.
#  Lift_Linear 곡선의 한쪽을 들어올려 면 만들기
#    연결된 열린 곡선을 선택하여, 
#    시작점과 도착점을 기준으로 Z값이 선형으로 
#    증가하는 새로운 곡선과 면을 만듭니다.
#    도착점 대신 수치 입력도 가능합니다.
#    경사 램프나 경사진 보도 제작에 적합합니다.
#  Lift_Parallel 곡선을 들어올려 면 만들기
#    연결된 열린 곡선을 선택하여,
#    사용자가 지정한 점이나 높이만큼 Z방향으로 
#    평행 상승시킵니다.

#  제작: 2025.08.07
#=====================================================
require 'sketchup.rb'

class ZMagicTool
  def initialize
    @state = 0
  end #def 종료

  def activate
    @model = Sketchup.active_model
    if @model.selection.empty?
      Sketchup.active_model.select_tool(nil)
    end
  end #def 종료

  def hy_match_zvalue
    @state = 1
    @ents = @model.active_entities
    @selection = @model.selection
    @edgelst = @selection.grep(Sketchup::Edge)
    @last_id = @ents[-1].entityID rescue nil
    @input_pnt = Sketchup::InputPoint.new
    Sketchup::set_status_text("Z값을 어디에 맞춰드릴깝쇼.", SB_PROMPT)
  end #def 종료

  def find_endpnt (edges)
    vtx_count = Hash.new(0)
    edges.each do |edge|
      vtx_count[edge.start] += 1
      vtx_count[edge.end]   += 1
    end #each 종료
    endpoints = vtx_count.select { |vtx, count| count == 1 }.keys
    if endpoints.size == 2
      start_vtx = endpoints[0].position
      end_vtx   = endpoints[1].position
      return [start_vtx, end_vtx]
    else
      return [nil, nil]
    end #if 종료
  end #def 종료

  def get_vtxdat_hll (edges, start_pnt)
    segments = edges.map {|e| [e.start.position, e.end.position, e.curve, e.length]}
    seglen = segments.length
    ordered_vtxs = []
    now_length = 0
    edp = start_pnt
    seglen.times do
      idx = segments.find_index {|seg| [seg[0], seg[1]].include?(edp)}
      if idx
        found = segments[idx]
        segments.delete_at(idx)
        ordered_vtxs << [edp, found[2], now_length]
        now_length += found[3]
        if found[0] == edp
          edp = found[1]
        else
          edp = found[0]
        end #if 종료
      else
        puts "미발견 정점"
        return [nil, nil]
      end #if 종료
    end #times 종료
    ordered_vtxs << [edp, nil, now_length]
    #puts "정렬완 #{ordered_vtxs.inspect}"
    return [ordered_vtxs, now_length]
  end #def 종료

  def on_seonbun_beomwi (pnt, vtx1, vtx2, vtx1ext, vtx2ext)
    x1 = vtx1.x
    x2 = vtx2.x
    xp = pnt.x
    y1 = vtx1.y
    y2 = vtx2.y
    yp = pnt.y
    z1 = vtx1.z
    z2 = vtx2.z
    zp = pnt.z
    flag = false
    if (z1 != z2)
      if (((z1 < zp) && (zp < z2)) || ((z1 > zp) && (zp > z2)))
        flag = true
      elsif vtx1ext
        if (z1 < z2)
          if (zp < z2)
            flag = true
          end
        else
          if (zp > z2)
            flag = true
          end
        end
      elsif vtx2ext
        if (z1 < z2)
          if (z1 < zp)
            flag = true
          end
        else
          if (z1 > zp)
            flag = true
          end
        end
      end
    elsif (y1 != y2)
      if (((y1 < yp) && (yp < y2)) || ((y1 > yp) && (yp > y2)))
        flag = true
      elsif vtx1ext
        if (y1 < y2)
          if (yp < y2)
            flag = true
          end
        else
          if (yp > y2)
            flag = true
          end
        end
      elsif vtx2ext
        if (y1 < y2)
          if (y1 < yp)
            flag = true
          end
        else
          if (y1 > yp)
            flag = true
          end
        end
      end
    else
      if (((x1 < xp) && (xp < x2)) || ((x1 > xp) && (xp > x2)))
        flag = true
      elsif vtx1ext
        if (x1 < x2)
          if (xp < x2)
            flag = true
          end
        else
          if (xp > x2)
            flag = true
          end
        end
      elsif vtx2ext
        if (x1 < x2)
          if (x1 < xp)
            flag = true
          end
        else
          if (x1 > xp)
            flag = true
          end
        end
      end
    end
    flag
  end #def 종료

  def get_near_pnt_of_path (pnt, ordered_vtxs)
    short_dist = nil
    near_pnt = nil
    vtxlen = ordered_vtxs.length
    i = 0
    nowvtx = ordered_vtxs[i]
    dist = pnt.distance(nowvtx)
    short_dist = dist
    near_pnt = nowvtx
    (vtxlen - 1).times do
      i += 1
      nowvtx = ordered_vtxs[i]
      dist = pnt.distance(nowvtx)
      if (dist < short_dist)
        short_dist = dist
        near_pnt = nowvtx
      end
    end
    i = 0
    prvvtx = ordered_vtxs[i]
    i += 1
    nowvtx = ordered_vtxs[i]
    vec = nowvtx - prvvtx
    line = [prvvtx, vec]
    proj_pnt = pnt.project_to_line(line)
    dist = pnt.distance(proj_pnt)
    if on_seonbun_beomwi(proj_pnt, prvvtx, nowvtx, false, false)
      if (dist < short_dist)
        short_dist = dist
        near_pnt = proj_pnt
      end
    end
    (vtxlen - 3).times do
      i += 1
      prvvtx = nowvtx
      nowvtx = ordered_vtxs[i]
      vec = nowvtx - prvvtx
      line = [prvvtx, vec]
      proj_pnt = pnt.project_to_line(line)
      dist = pnt.distance(proj_pnt)
      if on_seonbun_beomwi(proj_pnt, prvvtx, nowvtx, false, false)
        if (dist < short_dist)
          short_dist = dist
          near_pnt = proj_pnt
        end
      end
    end
    i += 1
    prvvtx = nowvtx
    nowvtx = ordered_vtxs[i]
    vec = nowvtx - prvvtx
    line = [prvvtx, vec]
    proj_pnt = pnt.project_to_line(line)
    dist = pnt.distance(proj_pnt)
    if on_seonbun_beomwi(proj_pnt, prvvtx, nowvtx, false, false)
      if (dist < short_dist)
        short_dist = dist
        near_pnt = proj_pnt
      end
    end
    return near_pnt
  end #def 종료

  def hy_lift_linear
    @ents = @model.active_entities
    @selection = @model.selection
    @edges = @selection.grep(Sketchup::Edge)
    @end_pnt1, @end_pnt2 = find_endpnt(@edges)
    if (!@end_pnt1) || (!@end_pnt2)
      UI.messagebox("선분들이 끊어지거나 닫힌듯합니다")
      reset_tool
    else
      @state = 2
      @input_pnt1 = Sketchup::InputPoint.new
      @input_pnt2 = Sketchup::InputPoint.new
      Sketchup::set_status_text("시작점이 어디인가요?", SB_PROMPT)
    end
  end #def 종료

  def hy_lift_parallel
    @ents = @model.active_entities
    @selection = @model.selection
    @edges = @selection.grep(Sketchup::Edge)
    @end_pnt1, @end_pnt2 = find_endpnt(@edges)
    if (!@end_pnt1) || (!@end_pnt2)
      UI.messagebox("선분들이 끊어지거나 닫힌듯합니다")
      reset_tool
    else
      @state = 4
      @start_pnt = @end_pnt1
      @vtxdatlst, now_length = get_vtxdat_hll(@edges, @start_pnt)
      @ordered_vtxs = @vtxdatlst.map {|dat| dat[0]}
      @input_pnt = Sketchup::InputPoint.new
      Sketchup::set_status_text("어디까지 들어올릴까요?.", SB_PROMPT)
    end
  end #def 종료

  def hy_lift_linear_operate (chai, baeyul)
    vertical_linelst = []
    curvelst = []
    i = 0
    vtx2, curve2, now_length = @vtxdatlst[i]
    newvtx2 = vtx2
    if curve2
      curvelst << newvtx2
    end
    (@vtxdatlst.length - 1).times do
      i += 1
      vtx1 = vtx2
      curve1 = curve2
      newvtx1 = newvtx2
      vtx2, curve2, now_length = @vtxdatlst[i]
      newvtx2 = Geom::Point3d.new(vtx2.x, vtx2.y, (vtx2.z + (baeyul * now_length)))
      if curve1 && curve2 && (curve1 == curve2)
        curvelst << newvtx2
        vertical_linelst << [true, vtx2, newvtx2, newvtx1, vtx1]
      elsif !(curvelst.empty?)
        curvelst << newvtx2
        @ents.add_curve(curvelst)
        curvelst = []
          hline = @ents.add_line(newvtx1, newvtx2)
        if curve2
          curvelst << newvtx2
        end
        vertical_linelst << [false, vtx2, newvtx2, newvtx1, vtx1]
      else
        hline = @ents.add_line(newvtx1, newvtx2)
        vertical_linelst << [false, vtx2, newvtx2, newvtx1, vtx1]
        if curve2
          curvelst << newvtx2
        end
      end #if 종료
    end #times 종료
    if !(curvelst.empty?)
      @ents.add_curve(curvelst)
    end #if 종료
    group = @ents.add_group
    gents = group.entities
    i = 0
    vertical_linelst.length.times do
      softp, vtx2, newvtx2, newvtx1, vtx1 = vertical_linelst[i]
      hline = gents.add_line(vtx1, vtx2)
      vline = gents.add_line(vtx2, newvtx2)
      if newvtx1 == vtx1
        newhline = gents.add_line(newvtx2, vtx1)
        points = [vtx2, newvtx2, vtx1]
      else
        newhline = gents.add_line(newvtx2, newvtx1)
        points = [vtx2, newvtx2, newvtx1, vtx1]
      end #if 종료
      gents.add_face(points)
      if softp
        vline.soft = true
        vline.smooth = true
      end #if 종료
      i += 1
    end #times 종료
    group.explode
  end #def 종료

  def hy_lift_parallel_operate (chai)
    vertical_linelst = []
    curvelst = []
    i = 0
    vtx2, curve2, now_length = @vtxdatlst[i]
    newvtx2 = Geom::Point3d.new(vtx2.x, vtx2.y, (vtx2.z + chai))
    if curve2
      curvelst << newvtx2
    end
    vertical_linelst << [false, vtx2, newvtx2, nil, nil]
    (@vtxdatlst.length - 1).times do
      i += 1
      vtx1 = vtx2
      curve1 = curve2
      newvtx1 = newvtx2
      vtx2, curve2, now_length = @vtxdatlst[i]
      newvtx2 = Geom::Point3d.new(vtx2.x, vtx2.y, (vtx2.z + chai))
      if curve1 && curve2 && (curve1 == curve2)
        curvelst << newvtx2
        vertical_linelst << [true, vtx2, newvtx2, newvtx1, vtx1]
      elsif !(curvelst.empty?)
        curvelst << newvtx2
        @ents.add_curve(curvelst)
        curvelst = []
          hline = @ents.add_line(newvtx1, newvtx2)
        if curve2
          curvelst << newvtx2
        end
        vertical_linelst << [false, vtx2, newvtx2, newvtx1, vtx1]
      else
        hline = @ents.add_line(newvtx1, newvtx2)
        vertical_linelst << [false, vtx2, newvtx2, newvtx1, vtx1]
        if curve2
          curvelst << newvtx2
        end
      end #if 종료
    end #times 종료
    if !(curvelst.empty?)
      @ents.add_curve(curvelst)
    end #if 종료
    group = @ents.add_group
    gents = group.entities
    i = 0
    vertical_linelst.length.times do
      softp, vtx2, newvtx2, newvtx1, vtx1 = vertical_linelst[i]
      vline = gents.add_line(vtx2, newvtx2)
      if vtx1
        hline = gents.add_line(vtx1, vtx2)
        newhline = gents.add_line(newvtx2, newvtx1)
        points = [vtx2, newvtx2, newvtx1, vtx1]
        gents.add_face(points)
      end
      if softp
        vline.soft = true
        vline.smooth = true
      end #if 종료
      i += 1
    end #times 종료
    group.explode
  end #def 종료

  def onMouseMove(flags, x, y, view)
    case @state
    when 1
      @input_pnt.pick(view, x, y, nil)
      @newz_pnt = @input_pnt.position
      view.invalidate
    when 2
      @input_pnt1.pick(view, x, y, nil)
      imsi_pnt = @input_pnt1.position
      if imsi_pnt.distance(@end_pnt1) < imsi_pnt.distance(@end_pnt2)
        @start_pnt = @end_pnt1
      else
        @start_pnt = @end_pnt2
      end
      view.invalidate
    when 3
      @input_pnt2.pick(view, x, y, nil)
      @real_pnt = @input_pnt2.position
      @end_pnt = @real_pnt.project_to_line(@line)
      view.invalidate
    when 4
      @input_pnt.pick(view, x, y, nil)
      @real_pnt = @input_pnt.position
      @near_pnt = get_near_pnt_of_path(@real_pnt, @ordered_vtxs)
      @line = [@near_pnt, Geom::Vector3d.new(0,0,1)]
      @proj_pnt = @real_pnt.project_to_line(@line)
      view.invalidate
    when 5
      @input_pnt.pick(view, x, y, nil)
      @real_pnt = @input_pnt.position
      @proj_pnt = @real_pnt.project_to_line(@line)
      view.invalidate
    end #case 종료
  end #def 종료

  def onLButtonDown(flags, x, y, view)
    case @state
    when 1
      @input_pnt.pick(view, x, y, nil)
      @newz_pnt = @input_pnt.position
      @newzv = @newz_pnt.z
      @vtxlst = []
      @edgelst.each do |edge|
        @vtxlst << edge.start
        @vtxlst << edge.end
      end #each 종료
      @model.start_operation("정점 Z값 맞추기", true)
      @vtxlst.each do |vtx|
        nowz_pnt = vtx.position
        if nowz_pnt.z != @newzv
          imsi_pnt = Geom::Point3d.new(nowz_pnt.x, nowz_pnt.y, @newzv)
          delta = imsi_pnt - nowz_pnt
          vtx.parent.entities.transform_entities(Geom::Transformation.new(delta), [vtx])
        end #if 종료
      end #each 종료
      @ents = @model.active_entities
      del_adges = []
      @ents.each do |ent|
        if (ent.is_a?(Sketchup::Edge)) && ((@last_id < ent.entityID) || ent.soft?)
          faces = ent.faces
          if faces.empty?
            del_adges << ent
          elsif (faces.length > 1)
            facelen = faces.length
            flag = false
            i = 0
            face = faces[i]
            oldvec = face.normal
            fmat = face.material
            bmat = face.back_material
            if fmat
              oldmat = fmat
            elsif bmat
              oldmat = bmat
            else
              oldmat = nil
            end #if 종료
            while ((i < (facelen - 1)) && !flag)
              i += 1
              face = faces[i]
              vec = face.normal
              if !vec.parallel?(oldvec)
                flag = true
              end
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
            end #while 종료
            if !flag
              del_adges << ent
            end #if 종료
          end #if 종료
        end #if 종료
      end #each 종료
      del_adges.each(&:erase!)
      @model.commit_operation
      Sketchup::set_status_text("Z값을 맞춰드렸습니다.", SB_PROMPT)
      @state = 0
      reset_tool
    when 2
      @input_pnt1.pick(view, x, y, nil)
      imsi_pnt = @input_pnt1.position
      if imsi_pnt.distance(@end_pnt1) < imsi_pnt.distance(@end_pnt2)
        @start_pnt = @end_pnt1
        @other_pnt = @end_pnt2
      else
        @start_pnt = @end_pnt2
        @other_pnt = @end_pnt1
      end #if 종료
      @line = [@other_pnt, Geom::Vector3d.new(0,0,1)]
      @state = 3
      Sketchup::set_status_text("도착점을 지정하세요.", SB_PROMPT)
    when 3
      @input_pnt2.pick(view, x, y, nil)
      imsi_pnt = @input_pnt2.position
      @end_pnt = imsi_pnt.project_to_line(@line)
      @vtxdatlst, @total_length = get_vtxdat_hll(@edges, @start_pnt)
      chai = @end_pnt.z - @other_pnt.z
      baeyul = chai.to_f / @total_length
      @model.start_operation("곡선 한쪽 들어올리기", true)
      hy_lift_linear_operate(chai, baeyul)
      @model.commit_operation
      Sketchup::set_status_text("곡선 한쪽 들어올리기 명령수행완료.", SB_PROMPT)
      @state = 0
      reset_tool
    when 4
      @input_pnt.pick(view, x, y, nil)
      @real_pnt = @input_pnt.position
      @near_pnt = get_near_pnt_of_path(@real_pnt, @ordered_vtxs)
      @line = [@near_pnt, Geom::Vector3d.new(0,0,1)]
      @proj_pnt = @real_pnt.project_to_line(@line)
      chai = @proj_pnt.z - @near_pnt.z
      if chai == 0
        @state = 5
      else
        @model.start_operation("곡선 위로 들어올리기", true)
        hy_lift_parallel_operate(chai)
        @model.commit_operation
        Sketchup::set_status_text("곡선 위로 들어올리기 명령수행완료.", SB_PROMPT)
        @state = 0
        reset_tool
      end
    when 5
      @input_pnt.pick(view, x, y, nil)
      @real_pnt = @input_pnt.position
      @proj_pnt = @real_pnt.project_to_line(@line)
      chai = @proj_pnt.z - @near_pnt.z
      if chai == 0
        @state = 0
        reset_tool
      else
        @model.start_operation("곡선 위로 들어올리기", true)
        hy_lift_parallel_operate(chai)
        @model.commit_operation
        Sketchup::set_status_text("곡선 위로 들어올리기 명령수행완료.", SB_PROMPT)
        @state = 0
        reset_tool
      end
    end #case 종료
  end #def 종료

  def onUserText(text, view)
    case @state
    when 3
      imsi_pnt = @input_pnt2.position
      @end_pnt = imsi_pnt.project_to_line(@line)
      @vtxdatlst, @total_length = get_vtxdat_hll(@edges, @start_pnt)
      chai = @end_pnt.z - @other_pnt.z
      begin
        oldchai = chai
        chai = text.to_l
        if (oldchai * chai) < 0
          chai = - chai
        end
        baeyul = chai.to_f / @total_length
        @end_pnt = Geom::Point3d.new(@other_pnt.x, @other_pnt.y, @other_pnt.z + chai)
        @model.start_operation("곡선 한쪽 들어올리기", true)
        hy_lift_linear_operate(chai, baeyul)
        @model.commit_operation
        Sketchup::set_status_text("곡선 한쪽 들어올리기 명령수행완료.", SB_PROMPT)
        @state = 0
        reset_tool
      rescue 
        UI.messagebox("숫자만 입력하라!")
      end
    when 4
      @real_pnt = @input_pnt.position
      @near_pnt = get_near_pnt_of_path(@real_pnt, @ordered_vtxs)
      @line = [@near_pnt, Geom::Vector3d.new(0,0,1)]
      @proj_pnt = @real_pnt.project_to_line(@line)
      chai = @proj_pnt.z - @near_pnt.z
      if chai == 0
        @state = 0
        reset_tool
      else
        begin
          oldchai = chai
          chai = text.to_l
          if (oldchai * chai) < 0
            chai = - chai
          end
          @model.start_operation("곡선 위로 들어올리기", true)
          hy_lift_parallel_operate(chai)
          @model.commit_operation
          Sketchup::set_status_text("곡선 위로 들어올리기 명령수행완료.", SB_PROMPT)
          @state = 0
          reset_tool
        rescue
          UI.messagebox("숫자만 입력하라!")
        end
      end
    when 5
      @real_pnt = @input_pnt.position
      @proj_pnt = @real_pnt.project_to_line(@line)
      chai = @proj_pnt.z - @near_pnt.z
      if chai == 0
        @state = 0
        reset_tool
      else
        begin
          oldchai = chai
          chai = text.to_l
          if (oldchai * chai) < 0
            chai = - chai
          end
          @model.start_operation("곡선 위로 들어올리기", true)
          hy_lift_parallel_operate(chai)
          @model.commit_operation
          Sketchup::set_status_text("곡선 위로 들어올리기 명령수행완료.", SB_PROMPT)
          @state = 0
          reset_tool
        rescue
          UI.messagebox("숫자만 입력하라!")
        end
      end
    end
  end #def 종료

  def onCancel(reason, view)
    @state = 0
    reset_tool
  end #def 종료

  def reset_tool
    if @input_pnt 
      @input_pnt.clear
    end
    if @input_pnt1 
      @input_pnt1.clear
    end
    if @input_pnt2 
      @input_pnt2.clear
    end
    @model = nil
    @ents = nil
    @selection = nil
    @edgelst = nil
    @last_id = nil
    @newz_pnt = nil
    @newzv = nil
    @vtxlst = nil
    @end_pnt1 = nil
    @end_pnt2 = nil
    @vtxdatlst = nil
    @total_length = nil
    @start_pnt = nil
    @other_pnt = nil
    @real_pnt = nil
    @end_pnt = nil
    @near_pnt = nil
    @proj_pnt = nil
    @line = nil
    @ordered_vtxs = nil
    Sketchup.active_model.select_tool(nil)
  end #def 종료

  def draw(view)
    case @state
    when 1
      if @newz_pnt
        view.drawing_color = 'red'
        view.draw_points([@newz_pnt], 10, 1)
        view.drawing_color = 'black'
      end #if 종료
      @input_pnt.draw(view) if @input_pnt.display?
    when 2
      if @start_pnt
        view.drawing_color = 'red'
        view.draw_points([@start_pnt], 10, 1)
        view.drawing_color = 'black'
      end
      @input_pnt1.draw(view) if @input_pnt1.display?
    when 3
      if @other_pnt && @end_pnt
        view.drawing_color = 'cyan'
        view.draw_line(@other_pnt, @end_pnt)
        view.drawing_color = 'red'
        view.draw_points([@other_pnt], 10, 1)
        view.draw_points([@end_pnt], 10, 1)
        view.drawing_color = 'black'
        view.draw_line(@real_pnt, @end_pnt)
      end
      @input_pnt2.draw(view) if @input_pnt2.display?
    when 4
      if @near_pnt && @proj_pnt
        view.drawing_color = 'cyan'
        view.draw_line(@near_pnt, @proj_pnt)
        view.drawing_color = 'red'
        view.draw_points([@near_pnt], 10, 1)
        view.draw_points([@proj_pnt], 10, 1)
        view.drawing_color = 'black'
        view.draw_line(@real_pnt, @proj_pnt)
      end
      @input_pnt.draw(view) if @input_pnt.display?
    when 5
      if @near_pnt && @proj_pnt
        view.drawing_color = 'cyan'
        view.draw_line(@near_pnt, @proj_pnt)
        view.drawing_color = 'red'
        view.draw_points([@near_pnt], 10, 1)
        view.draw_points([@proj_pnt], 10, 1)
        view.drawing_color = 'black'
        view.draw_line(@real_pnt, @proj_pnt)
      end
      @input_pnt.draw(view) if @input_pnt.display?
    end #case 종료
  end #def 종료
  
end #class 종료


#===================== 메뉴 및 툴바 설정 =====================
unless file_loaded? File.basename(__FILE__)
  add_separator_to_menu("Plugin")

  if !$hogiyo_menu
    $hogiyo_menu = UI.menu("Extensions").add_submenu("hogiyo 루비모음")
  end

  hogiyo_menu = $hogiyo_menu.add_submenu("hy_Z_Magic")

  hogiyo_menu.add_item("hy_Z_Match 제트값맞추기") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_match_zvalue
  end
  hogiyo_menu.add_item("hy_Lift_Linear 곡선한쪽들어올리기") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_lift_linear
  end
  hogiyo_menu.add_item("hy_Lift_Parallel 곡선위로들어올리기") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_lift_parallel
  end

  plugin_dir = File.join(__dir__, "Z_Magic")

  cmd_hy_z_match = UI::Command.new("hy_Z_Match") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_match_zvalue
  end
  cmd_hy_z_match.large_icon = cmd_hy_z_match.small_icon = File.join(plugin_dir, "Z_Match.png")
  cmd_hy_z_match.status_bar_text = "Z Match"
  cmd_hy_z_match.tooltip = "제트값맞추기"

  cmd_hy_lift_linear = UI::Command.new("hy_Lift_Linear") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_lift_linear
  end
  cmd_hy_lift_linear.large_icon = cmd_hy_lift_linear.small_icon = File.join(plugin_dir, "Lift_Linear.png")
  cmd_hy_lift_linear.status_bar_text = "Lift Linear"
  cmd_hy_lift_linear.tooltip = "곡선 한쪽들어올려 면만들기"

  cmd_hy_lift_parallel = UI::Command.new("hy_Lift_Parallel") do
    tool = ZMagicTool.new
    Sketchup.active_model.select_tool(tool)
    tool.hy_lift_parallel
  end
  cmd_hy_lift_parallel.large_icon = cmd_hy_lift_parallel.small_icon = File.join(plugin_dir, "Lift_Parallel.png")
  cmd_hy_lift_parallel.status_bar_text = "Lift Parallel"
  cmd_hy_lift_parallel.tooltip = "곡선 위로들어올려 면만들기"

  tb = UI::Toolbar.new("hy_Z_Magic")
  tb.add_item cmd_hy_z_match
  tb.add_item cmd_hy_lift_linear
  tb.add_item cmd_hy_lift_parallel
  tb.show if tb.get_last_state == -1

  file_loaded File.basename(__FILE__)
end