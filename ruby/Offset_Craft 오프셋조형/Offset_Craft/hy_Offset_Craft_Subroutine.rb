#=====================================================
#  hy_Offset_Craft_Subroutine.rb
#  만든이 김호영 (@hogiyo95)

#  제작: 2025.06.29
#=====================================================
module OffsetCraftUtil
  # 1. 선택된 엣지들의 정점획득
  def self.get_vtxlst (edges, curve_midp)
    vtxlst = []
    edges.each do |edge|
      vtxlst.push(edge.start.position)
      if (curve_midp && (curve = edge.curve))
        mid = curve.position(curve.length / 2.0)
        vtxlst.push(mid)
      end
      vtxlst.push(edge.end.position)
    end
    vtxlst.uniq { |vtx| vtx.to_a.map {|num| num.round(4)}}
  end
  # 2. 선택된 엣지들이 모두 동일평면상에 있는가?
  def self.all_same_plane? (edges)
    vtxlst = self.get_vtxlst(edges, true)
    vtxlen = vtxlst.length
    vecp = nil
    flag = false
    if (vtxlen < 3)
      pnt1 = vtxlst[0].to_a
      pnt2 = vtxlst[1].to_a
      if (pnt1[2] == pnt2[2])
        vecp = Geom::Vector3d.new(0,0,1)
      elsif (pnt1[1] == pnt2[1])
        vecp = Geom::Vector3d.new(0,1,0)
      elsif (pnt1[0] == pnt2[0])
        vecp = Geom::Vector3d.new(1,0,0)
      else
        vec1 = (vtxlst[1] - vtxlst[0]).normalize
        vec2 = Geom::Vector3d.new(0,0,1)
        vecp = vec1.cross(vec2).normalize
      end
    else
      i = 0
      pnt1 = vtxlst[i]
      i += 1
      pnt2 = vtxlst[i]
      vec1 = (pnt2 - pnt1).normalize
      i += 1
      pnt3 = nil
      while (i < vtxlen)
        pnt3 = vtxlst[i]
        vec2 = (pnt3 - pnt2).normalize
        cross = vec1.cross(vec2)       
        if (!vec1.parallel?(vec2) && !vecp)
          vecp = cross.normalize
        elsif (!vec1.parallel?(vec2))
          if (!vecp.parallel?(cross))
            flag = true
          end
        end
        i += 1
      end
      if flag
        UI.messagebox("선택한 모서리들이 한 평면상에 있지 아니합니다.")
        vecp = nil
        return
      elsif vecp.nil?
        pnt1 = vtxlst[0].to_a
        pnt2 = vtxlst[1].to_a
        if (pnt1[2] == pnt2[2])
          vecp = Geom::Vector3d.new(0,0,1)
        elsif (pnt1[1] == pnt2[1])
          vecp = Geom::Vector3d.new(0,1,0)
        elsif (pnt1[0] == pnt2[0])
          vecp = Geom::Vector3d.new(1,0,0)
        else
          vec1 = (vtxlst[1] - vtxlst[0]).normalize
          vec2 = Geom::Vector3d.new(0,0,1)
          vecp = vec1.cross(vec2).normalize
          return
        end
      end
    end
    vecp
  end
  # 3. 선택된 엣지들의 구성의 개폐여부
  def self.closed? (edges)
    vtxlst = []
    edges.each do |edge|
      vtxlst.push(edge.start.position.to_a)
      vtxlst.push(edge.end.position.to_a)
    end
    pntlst = vtxlst.map {|vtx| vtx.map {|val| val.round(4)}}
    pntstrlst = pntlst.map {|pnt| pnt.join(',')}
    count_hash = Hash.new(0)
    pntstrlst.each {|pt| count_hash[pt] += 1}
    count_hash.values.all? {|v| v.even?}
  end
  # 4. 엣지의 정점들을 순서대로 정렬
  def self.order_vtxs (edges)
    segments = edges.map {|e| [e.start.position, e.end.position, e.curve]}
    seglen = segments.length
    #puts "seglen: #{seglen.inspect}"
    ordered_vtxs = []
    
    if self.closed?(edges)
      ordered_vtxs.push(true)
      seg = segments[0]
      if seg[2]
        segvtxs = seg[2].vertices
        segvtxs.each {|vtx| ordered_vtxs.push(vtx.position)}
        edp = seg[1]
      else
        stp = seg[0]
        edp = seg[1]
        ordered_vtxs.push(stp)
        ordered_vtxs.push(edp)
      end
      segments.delete_at(0)
      (seglen - 1).times do
        idx = segments.find_index {|seg| seg.include?(edp)}
        found = segments[idx]
        segments.delete_at(idx)
        if found[0] == edp
          edp = found[1]
          if found[2]
            segvtxs = found[2].vertices
            segvtxs.shift
            segvtxs.each {|vtx| ordered_vtxs.push(vtx.position)}
          else
            ordered_vtxs.push(edp)
          end
        else
          edp = found[0]
          if found[2]
            segvtxs = found[2].vertices
            segvtxs.reverse!
            segvtxs.shift
            segvtxs.each {|vtx| ordered_vtxs.push(vtx.position)}
          else
            ordered_vtxs.push(edp)
          end
        end
      end
    else
      ordered_vtxs.push(false)
      #vtxlst = segments.flatten
      vtxlst = self.get_vtxlst(edges, false)
      puts "vtxlst: #{vtxlst.inspect}"
      counts = Hash.new(0)
      vtxlst.each {|pt| counts[pt] += 1}
      edp = counts.key(1)
      ordered_vtxs.push(edp)
      (seglen - 3).times do
        idx = segments.find_index {|seg| seg.include?(edp)}
        puts "idx: #{idx.inspect}"
        found = segments[idx]
        puts "found: #{found.inspect}"
        segments.delete_at(idx)
        if found[0] == edp
          edp = found[1]
          if found[2]
            segvtxs = found[2].vertices
            segvtxs.shift
            segvtxs.each {|vtx| ordered_vtxs.push(vtx.position)}
          else
            ordered_vtxs.push(edp)
          end
        else
          edp = found[0]
          if found[2]
            segvtxs = found[2].vertices
            segvtxs.reverse!
            segvtxs.shift
            segvtxs.each {|vtx| ordered_vtxs.push(vtx.position)}
          else
            ordered_vtxs.push(edp)
          end
        end
      end
    end
    #puts "ordered_vtxs: #{ordered_vtxs.inspect}"
    ordered_vtxs
  end
  # 5. 선상의 점이 제대로된 범위 내인지 확인
  def self.on_seonbun_beomwi (pnt, vtx1, vtx2, vtx1ext, vtx2ext)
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
  end
  # 6. 동일평면상에서 선택된 엣지들의 가장 가까운 점 획득
  def self.project_to_edges (edges, pnt)
    ordered_vtxs = self.order_vtxs(edges)
    closedp = ordered_vtxs.shift
    puts "closedp #{closedp.inspect}"
    vtxlen = ordered_vtxs.length
    puts "ordered_vtxs #{ordered_vtxs.inspect}"
    near_pnt = nil
    near_dist = nil
    if closedp #닫힌경로
      i = 0
      vtx2 = ordered_vtxs[i]
      #puts "vtx2 #{vtx2.inspect}"
      (vtxlen - 1).times do
        i += 1
        vtx1 = vtx2
        v2v_dist = pnt.distance(vtx1)
        if near_dist
          if (v2v_dist < near_dist)
            near_pnt = vtx1
            near_dist = v2v_dist
          end
        else
          near_pnt = vtx1
          near_dist = v2v_dist
        end
        vtx2 = ordered_vtxs[i]
        vec = vtx2 - vtx1
        line = [vtx1, vec]
        proj_pnt = pnt.project_to_line(line)
        if self.on_seonbun_beomwi(proj_pnt, vtx1, vtx2, false, false)
          proj_dist = pnt.distance(proj_pnt)
          if (proj_dist < near_dist)
            near_pnt = proj_pnt
            near_dist = proj_dist
          end
        end
      end
      #vtx1 = vtx2
      #v2v_dist = pnt.distance(vtx1)
      #if near_dist
      #  if (v2v_dist < near_dist)
      #    near_pnt = vtx1
      #    near_dist = v2v_dist
      #  end
      #else
      #  near_pnt = vtx1
      #  near_dist = v2v_dist
      #end
      #vtx2 = ordered_vtxs[0]
      #vec = vtx2 - vtx1
      #line = [vtx1, vec]
      #proj_pnt = pnt.project_to_line(line)
      #if self.on_seonbun_beomwi(proj_pnt, vtx1, vtx2, false, false)
      #  proj_dist = pnt.distance(proj_pnt)
      #  if (proj_dist < near_dist)
      #    near_pnt = proj_pnt
      #    near_dist = proj_dist
      #  end
      #end
    else #열린경로
      i = 0
      vtx2 = ordered_vtxs[i]
      i += 1
      vtx1 = vtx2
      v2v_dist = pnt.distance(vtx1)
      near_pnt = vtx1
      near_dist = v2v_dist
      vtx2 = ordered_vtxs[i]
      vec = vtx2 - vtx1
      line = [vtx1, vec]
      proj_pnt = pnt.project_to_line(line)
      if self.on_seonbun_beomwi(proj_pnt, vtx1, vtx2, true, false)
        proj_dist = pnt.distance(proj_pnt)
        if (proj_dist < near_dist)
          near_pnt = proj_pnt
          near_dist = proj_dist
        end
      end
      (vtxlen - 3).times do
        i += 1
        vtx1 = vtx2
        v2v_dist = pnt.distance(vtx1)
        if near_dist
          if (v2v_dist < near_dist)
            near_pnt = vtx1
            near_dist = v2v_dist
          end
        else
          near_pnt = vtx1
          near_dist = v2v_dist
        end
        vtx2 = ordered_vtxs[i]
        vec = vtx2 - vtx1
        line = [vtx1, vec]
        proj_pnt = pnt.project_to_line(line)
        if self.on_seonbun_beomwi(proj_pnt, vtx1, vtx2, false, false)
          proj_dist = pnt.distance(proj_pnt)
          if (proj_dist < near_dist)
            near_pnt = proj_pnt
            near_dist = proj_dist
          end
        end
      end
      i += 1
      vtx1 = vtx2
      v2v_dist = pnt.distance(vtx1)
      near_pnt = vtx1
      near_dist = v2v_dist
      vtx2 = ordered_vtxs[i]
      vec = vtx2 - vtx1
      line = [vtx1, vec]
      proj_pnt = pnt.project_to_line(line)
      if self.on_seonbun_beomwi(proj_pnt, vtx1, vtx2, false, true)
        proj_dist = pnt.distance(proj_pnt)
        if (proj_dist < near_dist)
          near_pnt = proj_pnt
          near_dist = proj_dist
        end
      end
    end
    near_pnt
  end
  # 7. 선택된 점으로 오프셋거리 계산하기
  def self.calculate_offset_dist (ordered_vtxs, pnt, near_pnt, vecp)
    puts "계산 시작은 함"
    offset_dist = nil
    closedp = ordered_vtxs.shift
    vtxlen = ordered_vtxs.length
    idx = ordered_vtxs.find_index {|vtx| vtx.include?(near_pnt)}
    if idx #가까운점이 정점
      vtx1 = ordered_vtxs[idx]
      if (idx == 0) #가까운점이 첫정점
        if closedp
          vtx0 = ordered_vtxs[vtxlen - 1]
          vec0 = vtx1 - vtx0
          line0 = [vtx1, vec0]
          proj_pnt0 = pnt.project_to_line(line0)
          proj_dist0 = pnt.distance(proj_pnt0)
          vtx2 = ordered_vtxs[1]
          vec1 = vtx2 - vtx1
          line1 = [vtx1, vec1]
          proj_pnt1 = pnt.project_to_line(line1)
          proj_dist1 = pnt.distance(proj_pnt1)
          if (proj_dist0 > proj_dist1)
            offset_vec = vec0
            offset_pnt = proj_pnt0
            offset_dist = proj_dist0
          else
            offset_vec = vec1
            offset_pnt = proj_pnt1
            offset_dist = proj_dist1
          end
        else
          vtx2 = ordered_vtxs[1]
          vec1 = vtx2 - vtx1
          line1 = [vtx1, vec1]
          proj_pnt1 = pnt.project_to_line(line1)
          offset_vec = vec1
          offset_pnt = proj_pnt1
          offset_dist = pnt.distance(proj_pnt1)
        end
      elsif (idx == (vtxlen - 1)) #가까운점이 끝정점
        if closedp
          vtx0 = ordered_vtxs[vtxlen - 2]
          vec0 = vtx1 - vtx0
          line0 = [vtx1, vec0]
          proj_pnt0 = pnt.project_to_line(line0)
          proj_dist0 = pnt.distance(proj_pnt0)
          vtx2 = ordered_vtxs[0]
          vec1 = vtx2 - vtx1
          line1 = [vtx1, vec1]
          proj_pnt1 = pnt.project_to_line(line1)
          proj_dist1 = pnt.distance(proj_pnt1)
          if (proj_dist0 > proj_dist1)
            offset_vec = vec0
            offset_pnt = proj_pnt0
            offset_dist = proj_dist0
          else
            offset_vec = vec1
            offset_pnt = proj_pnt1
            offset_dist = proj_dist1
          end
        else
          vtx0 = ordered_vtxs[vtxlen - 2]
          vec0 = vtx1 - vtx0
          line0 = [vtx1, vec0]
          proj_pnt0 = pnt.project_to_line(line0)
          offset_vec = vec0
          offset_pnt = proj_pnt0
          offset_dist = pnt.distance(proj_pnt0)
        end
      else #가까운점이 중간정점
        vtx0 = ordered_vtxs[idx - 1]
        vec0 = vtx1 - vtx0
        line0 = [vtx1, vec0]
        proj_pnt0 = pnt.project_to_line(line0)
        proj_dist0 = pnt.distance(proj_pnt0)
        vtx2 = ordered_vtxs[idx + 1]
        vec1 = vtx2 - vtx1
        line1 = [vtx1, vec1]
        proj_pnt1 = pnt.project_to_line(line1)
        proj_dist1 = pnt.distance(proj_pnt1)
        if (proj_dist0 > proj_dist1)
            offset_vec = vec0
            offset_pnt = proj_pnt0
            offset_dist = proj_dist0
        else
            offset_vec = vec1
            offset_pnt = proj_pnt1
            offset_dist = proj_dist1
        end
      end
    else #가까운점이 수선의발
      offset_dist = pnt.distance(near_pnt)
      i = 0
      if closedp
        vtx2 = ordered_vtxs[i]
        vtxlen.times do
          i += 1
          if (i == vtxlen)
            i = 0
          end
          vtx1 = vtx2
          vtx2 = ordered_vtxs[i]
          vec = vtx2 - vtx1
          line = [vtx1, vec]
          if near_pnt.on_line?(line)
            if self.on_seonbun_beomwi(near_pnt, vtx1, vtx2, false, false)
              offset_vec = vec
              offset_pnt = near_pnt
              break
            end
          end
        end
      else
        offset_vec = nil
        vtx1 = ordered_vtxs[0]
        i += 1
        vtx2 = ordered_vtxs[i]
        vec = vtx2 - vtx1
        line = [vtx1, vec]
        if near_pnt.on_line?(line)
          if self.on_seonbun_beomwi(near_pnt, vtx1, vtx2, true, false)
            offset_vec = vec
            offset_pnt = near_pnt
          end
        end
        while (!offset_vec && (i < (vtxlen - 3)))
          i += 1
          vtx1 = vtx2
          vtx2 = ordered_vtxs[i]
          vec = vtx2 - vtx1
          line = [vtx1, vec]
          if near_pnt.on_line?(line)
            if self.on_seonbun_beomwi(near_pnt, vtx1, vtx2, false, false)
              offset_vec = vec
              offset_pnt = near_pnt
            end
          end
        end
        if !offset_vec
          i += 1
          vtx1 = vtx2
          vtx2 = ordered_vtxs[i]
          vec = vtx2 - vtx1
          line = [vtx1, vec]
          if near_pnt.on_line?(line)
            if self.on_seonbun_beomwi(near_pnt, vtx1, vtx2, false, true)
              offset_vec = vec
              offset_pnt = near_pnt
            end
          end
        end
      end
    end
    #오프셋방향 알아내기
    chk_vec = (pnt - offset_pnt).normalize
    dir_vec = offset_vec.cross(vecp).normalize
    if (chk_vec == (dir_vec * -1))
      offset_dist = offset_dist * -1
      puts "음의 방향"
    elsif (chk_vec == dir_vec)
      puts "양의 방향"
    else
      puts "벡터방향체크에러"
    end
    offset_dist
  end

  # 8. 정점의 오프셋된 위치찾기
  def self.get_offset_pnt (pnt, vecp, offset_dist, from_vec, toward_vec)
    if !from_vec
      dir_vec = toward_vec.cross(vecp).normalize
    elsif !toward_vec
      dir_vec = from_vec.cross(vecp).normalize
    else
      from_vec = from_vec.normalize
      toward_vec = toward_vec.normalize
      hap_vec = from_vec + toward_vec
      dir_vec = hap_vec.cross(vecp).normalize
      theta = (from_vec.angle_between(toward_vec)) * 0.5
      offset_dist = offset_dist / ((Math::sin(theta)).abs)
    end
    dir_vec = dir_vec * offset_dist
    pnt.offset(dir_vec)
  end

  # 9. 선택된 엣지들로 오프셋하기
  def self.do_offset (edges, ordered_vtxs, vecp, offset_dist, ents = nil)
    endpntlst = self.get_vtxlst(edges, false)
    closedp = ordered_vtxs.shift
    vtxlen = ordered_vtxs.length
    curvelst = nil
    if closedp #닫힌경로
      i = 0
      vtx0 = ordered_vtxs[vtxlen - 1]
      vtx1 = ordered_vtxs[i]
      i += 1
      vtx2 = ordered_vtxs[i]
      offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, (vtx1 - vtx0), (vtx2 - vtx1))
      offset_vtx_first = offset_vtx1
      (vtxlen - 2).times do
        i += 1
        vtx0 = vtx1
        vtx1 = vtx2
        vtx2 = ordered_vtxs[i]
        offset_vtx0 = offset_vtx1
        offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, (vtx1 - vtx0), (vtx2 - vtx1))
        if (endpntlst.find {|edp| edp.include?(vtx1)})
          if curvelst
            curvelst.push(offset_vtx1)
            ents.add_curve(curvelst)
            curvelst = nil
          else
            ents.add_line(offset_vtx0, offset_vtx1)
          end
        else
          if curvelst
            curvelst.push(offset_vtx1)
          else
            curvelst.push(offset_vtx0)
            curvelst.push(offset_vtx1)
          end
        end
      end
      vtx0 = vtx1
      vtx1 = vtx2
      vtx2 = ordered_vtxs[0]
      offset_vtx0 = offset_vtx1
      offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, (vtx1 - vtx0), (vtx2 - vtx1))
      if (endpntlst.find {|edp| edp.include?(vtx1)})
        if curvelst
          curvelst.push(offset_vtx1)
          ents.add_curve(curvelst)
          curvelst = nil
          ents.add_line(offset_vtx1, offset_vtx_first)
        else
          ents.add_line(offset_vtx0, offset_vtx1)
          ents.add_line(offset_vtx1, offset_vtx_first)
        end
      else
        if curvelst
          curvelst.push(offset_vtx1)
          curvelst.push(offset_vtx_first)
          ents.add_curve(curvelst)
          curvelst = nil
        else
          curvelst.push(offset_vtx0)
          curvelst.push(offset_vtx1)
          curvelst.push(offset_vtx_first)
          ents.add_curve(curvelst)
          curvelst = nil
        end
      end
    else #열린경로
      i = 0
      vtx1 = ordered_vtxs[i]
      i += 1
      vtx2 = ordered_vtxs[i]
      offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, nil, (vtx2 - vtx1))
      ents.add_line(vtx1, offset_vtx1)
      (vtxlen - 2).times do
        i += 1
        vtx0 = vtx1
        vtx1 = vtx2
        vtx2 = ordered_vtxs[i]
        offset_vtx0 = offset_vtx1
        offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, (vtx1 - vtx0), (vtx2 - vtx1))
        if (endpntlst.find {|edp| edp.include?(vtx1)})
          if curvelst
            curvelst.push(offset_vtx1)
            ents.add_curve(curvelst)
            curvelst = nil
          else
            ents.add_line(offset_vtx0, offset_vtx1)
          end
        else
          if curvelst
            curvelst.push(offset_vtx1)
          else
            curvelst.push(offset_vtx0)
            curvelst.push(offset_vtx1)
          end
        end
      end
      vtx0 = vtx1
      vtx1 = vtx2
      offset_vtx0 = offset_vtx1
      offset_vtx1 = self.get_offset_pnt(vtx1, vecp, offset_dist, (vtx1 - vtx0), nil)
      if curvelst
        curvelst.push(offset_vtx1)
        ents.add_curve(curvelst)
        curvelst = nil
        ents.add_line(offset_vtx1, vtx1)
      else
        ents.add_line(offset_vtx0, offset_vtx1)
        ents.add_line(offset_vtx1, vtx1)
      end
    end
  end
 # # 10. 선택된 엣지들이 호인지 확인
 # def self.arc? (edges, ents = nil)
 # end
 # # 11. 선택된 엣지들의 중심점찾기
 # def self.get_arc_center (edges, ents = nil)
 # end
end