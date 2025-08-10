-- bomb catch & throw-back game
-- by iori branford

-- asset handling
function apply_spr_base(spr,base)
 local typ=type(spr)
 if typ=="number" then
  return spr+base
 end

 if typ=="table" then
  local i=spr.i
  if i then
   spr.i=i+base
  end

  for i=1,#spr do
   spr[i]=apply_spr_base(spr[i],base)
  end
 end
 return spr
end

function apply_sprs_bases(sprs)
 for name,spr in pairs(sprs) do
  local base=type(spr)=="table"
   and spr._base
  if base then
   for name,subspr in pairs(spr) do
    spr[name]=apply_spr_base(subspr,base)
   end
  end
 end
end

-->8
--utility

function nop() end

function xor(a,b)
  return a and not b or b and not a
end

function scopy(a)
 if a then
  local c={}
  for i=1,#a do
   c[i]=a[i]
  end
  return c
 end
end

function swappop(a,i)
 local e=a[i]
 a[i]=a[#a]
 a[#a]=nil
 return e
end

function cleanup(a, cond)
 for i=#a,1,-1 do
  local o=a[i]
  if cond(o) then
   swappop(a,i)
  end
 end
end

function dir_input_x()
 return
  (btn(⬅️) and -1 or 0) +
  (btn(➡️) and 1 or 0)
end

function dir_input_y()
 return
  (btn(⬆️) and -1 or 0) +
  (btn(⬇️) and 1 or 0)
end

function dir_input()
 return dir_input_x(),
  dir_input_y()
end

function aabbs(x,y,w,h,a,b,m,n)
 return x+w>a and x<a+m
  and y+h>b and y<b+n
end

function unitv(a,b,x,y)
 local dx,dy=x-a,y-b
 local dsq=dx*dx+dy*dy
 local dist=sqrt(dsq)
 return dx/dist,dy/dist
end

-->8
--object

local objs={}

function draw_obj_text(o)
 pal()
 fillp(o.fillp or █)
 local text=o.text
 local typ=type(text)
 if typ=="table" then
  local y=o.y
  local lineh=o.lineh or 8
  for i=1,#text do
   txt(text[i],o.x,y,o.clr)
   y=y+8
  end
 elseif typ=="string" then
  txt(text,o.x,o.y,o.clr)
 end
end

function draw_obj_circ(o)
 local circ=o.fill and circfill
  or circ
 circ(o.x,o.y,o.rad,o.clr)
end

function draw_obj_sspr(o)
  local sx,sy=o.sx,o.sy
  local sw,sh=o.sw,o.sh
  local i=o.spri
  if i and not (sx and sy) then
   sx=bit.band(i, 0xF)*8
   sy=bit.rshift(bit.band(i, 0xFFFFFFF0), 1)
  end
  sw=sw or ((o.w or 1)*8)
  sh=sh or ((o.h or 1)*8)
  pal(o.pal)
  palt(o.palt or 0x8000)
  -- fillp((o.fillp or █)|0b.01)
  sspr(sx or 0,sy or 0,
   sw,sh,
   o.x,o.y,
   o.dw or sw,o.dh or sh,
   xor(o.flpx,o.frmflpx),
   xor(o.flpy,o.frmflpy))
end
 
function draw_obj_spr(o)
 if o.dw or o.dh then
  draw_obj_sspr(o)
  return
 end
 pal(o.pal)
 palt(o.palt or 0x8000)
--  fillp((o.fillp or █)|0b.01)
 spr(o.spri,o.x,o.y,o.w,o.h,
  xor(o.flpx,o.frmflpx),
  xor(o.flpy,o.frmflpy))
end

function draw_obj_map(o)
 pal(o.pal)
 palt(o.palt or 0x8000)
--  fillp((o.fillp or █)|0b.01)
 map(o.celx,o.cely,o.x,o.y,o.celw,o.celh,o.layer)
end

function add_obj(o)
 add(objs,o)
 o.age=0
 o.x=o.x or 0
 o.y=o.y or 0
 o.update=o.update or nop
 o.draw=o.draw or nop
end

function add_obj_circ(o)
 add_obj(o)
 o.rad=o.rad or 1
 o.clr=o.clr or 1
 o.draw=draw_obj_circ
end

function add_obj_text(o)
 add_obj(o)
 o.clr=o.clr or 7
 o.lineh=o.lineh or 8
 o.draw=draw_obj_text
end

function set_obj_frm(o,fi)
 fi=fi or 1
 local ani=o.ani
 local spri,ft,
  flpx,flpy,
  palt,pal,
  fillp,snd
 local typ=type(ani)
 if typ=="number" then
  spri=ani
 elseif typ=="table" then
  local f=ani[fi]
  typ=type(f)
  if typ=="table" then
   spri=f.i
   ft=f.t
   flpx=xor(f.flpx,ani.flpx)
   flpy=xor(f.flpy,ani.flpy)
   palt=f.palt
   pal=f.pal
   fillp=f.fillp
   snd=f.sfx
  else
   spri=typ=="number" and f
   flpx=ani.flpx
   flpy=ani.flpy
  end
  spri=spri or ani.i
  ft=ft or ani.t
  palt=palt or ani.palt
  pal=pal or ani.pal
  fillp=fillp or ani.fillp
  snd=snd or ani.sfx
 end
 if snd then
  sfx(snd)
 end
 o.spri=spri or 1
 o.fi=fi
 o.ft=ft or 1
 o.frmflpx=flpx
 o.frmflpy=flpy
 o.palt=palt
 o.pal=pal
 o.fillp=fillp
end

function start_obj_ani(o,ani,fi)
 o.ani=ani
 set_obj_frm(o,fi)
end

function update_obj_ani(o,ani)
 if ani and ani~=o.ani then
  start_obj_ani(o,ani)
  return
 end
 ani=o.ani
 local typ=type(ani)
 local n=typ=="table" and #ani or 1
 local ft=o.ft-1
 if ft==0 then
  local fi=o.fi
  if fi>=n then
   fi=typ=="table" and ani.loop or 1
  else
   fi=fi+1
  end
  set_obj_frm(o,fi)
 else
  o.ft=ft
 end
end

function add_obj_spr(o)
 add_obj(o)
 o.w=o.w or 1
 o.h=o.h or 1
 if (o.draw or nop)==nop then
  o.draw=draw_obj_spr
 end
 if o.ani then
  start_obj_ani(o,o.ani,o.fi)
 end
 o.spri=o.spri or 1
 return o
end

function obj_spr_center(o)
 return o.x+(o.w*4),
  o.y+(o.h*4)
end

function obj_frm_ending(o)
 return (o.ft or 1)<=1
end

function obj_ani_ending(o)
 local ani=o.ani
 local n=type(ani)=="table" and #ani or 1
 return n<=(o.fi or 1) and obj_frm_ending(o)
end

function add_obj_map(o)
 add_obj(o)
 o.draw=draw_obj_map
 o.celx=o.celx or 0
 o.cely=o.cely or 0
 o.celw=o.celw or 1
 o.celh=o.celh or 1
end

function obj_dead(o)
  return o.age<0
end

function kill_obj(o)
 o.age=-0x8000
end

function update_objs()
 for i=1,#objs do
  local o=objs[i]
  o.age=o.age+1
  o:update()
 end
end

function draw_objs()
 for i=1,#objs do
  local o=objs[i]
  o:draw()
 end
end

function cleanup_dead_objs()
 cleanup(objs, obj_dead)
end

function clear_objs()
 for i=#objs,1,-1 do
  objs[i]=nil
 end
end
-->8
-- camera
local cam={
 x=0,y=0
}

local camtopspd=4

-->8
-- game assets
snds = {
  gamemus = love.audio.newSource("audio/music0.ogg", "stream"),
  titlemus = love.audio.newSource("audio/music9.ogg", "stream"),
  deadmus = love.audio.newSource("audio/music15.ogg", "stream"),
  endmus = love.audio.newSource("audio/music16.ogg", "stream"),
  finalmus = love.audio.newSource("audio/music22.ogg", "stream"),

  step = love.audio.newSource("audio/sound32.wav", "static"),
  jump = love.audio.newSource("audio/sound33.wav", "static"),
  nindie = love.audio.newSource("audio/sound34.wav", "static"),
  expl = love.audio.newSource("audio/sound35.wav", "static"),
  expl2 = love.audio.newSource("audio/sound36.wav", "static"),
  catch = love.audio.newSource("audio/sound38.wav", "static"),
  engetup = love.audio.newSource("audio/sound39.wav", "static"),
  throw = love.audio.newSource("audio/sound40.wav", "static"),
  split = love.audio.newSource("audio/sound41.wav", "static"),
  bdrop = love.audio.newSource("audio/sound42.wav", "static"),
  fwall = love.audio.newSource("audio/sound43.wav", "static"),
  change = love.audio.newSource("audio/sound47.wav", "static"),
  godbomb = love.audio.newSource("audio/sound48.wav", "static")
}

local pals={
 burn1={4,9,10,4,9,10,4,9,10,4,9,10,4,9,10},
 burn2={9,10,4,9,10,4,9,10,4,9,10,4,9,10,4},
 burn3={10,4,9,10,4,9,10,4,9,10,4,9,10,4,9},
}

local sprs={
 heart=64,
 expl={
  _base=67,
  tl={t=6,0,1,2,3},
  tr={t=6,flpx=true,0,1,2,3},
  bl={t=6,flpy=true,0,1,2,3},
  br={t=6,flpx=true,flpy=true,0,1,2,3},
  ctr={t=6,{i=4,sfx=snds.expl},5,4,5}
 },
 bomb={
  _base=16,
  normal={
   0,{i=0,pal={[5]=8,[1]=2}},
   t=6
  },
  split={
   0,{i=0,pal={[5]=11,[1]=3}},
   t=6
  },
  fwall={
   0,{i=0,pal={[5]=9,[1]=4}},
   t=6
  }
 },
 puff={t=3,
  28,29,30,31
 },
 splitpuff={t=3,pal={[6]=3},
  {i=28,sfx=snds.split,},29,30,31
 },
 fbomb={t=6,
  34,{i=35,pal={[5]=10,[1]=9}}
 },
 flame={t=3,
  36,37,38,39
 },
 flameexpl={
  _base=80,
  right={0,1,2,3,4,t=3},
  left={0,1,2,3,4,t=3,flpx=true},
 },
 flamepuff={t=3,pal={[6]=9,[5]=8},
  {i=28,sfx=snds.fwall},29,30,31
 },
 godbomb={t=1,
  {i=0,palt=0b1111110011111111,pal={[6]=7,[7]=12}},
  {i=0,palt=0b1111110111111011,pal={[6]=7,[13]=12}},
  {i=0,palt=0b1011110111111111,pal={[6]=7,[1]=12}},
  {i=0,palt=0b1101110111111111,pal={[6]=7,[2]=12}},
  {i=0,palt=0b1111100111111111,pal={[6]=7,[5]=12}},
 },
 enemyskull={
  _base=88,
  run={t=6,0,4},
  warpout={t=6,
   {i=0,fillp=▒},
   {i=4,fillp=▒},
   {i=0,fillp=░},
   {i=4,fillp=░},
  },
  warpin={t=6,
   {i=0,fillp=░},
   {i=4,fillp=░},
   {i=0,fillp=▒},
   {i=4,fillp=▒},
  },
  throw={i=2,t=30,sfx=snds.bdrop},
  jump=2,
  knocked={t=3,
   {i=4,pal=pals.burn1},
   {i=4,pal=pals.burn2},
   {i=4,pal=pals.burn3},
  },
  getup={i=4,t=60,sfx=snds.change},
 },
 ninja={
  _base=128,
  idle={0,1,t=15},
  prejump=2,
  jump={loop=6,
   {i=3,t=9,sfx=snds.jump},
   {i=20,t=3},
   {i=21,t=3},
   {i=20,t=3,flpx=true,flpy=true},
   {i=21,t=3,flpx=true,flpy=true},
   {i=39,t=3},
   {i=40,t=3}
  },
  blownup={t=3,loop=3,
   {i=4,t=6,pal=pals.burn2,sfx=snds.nindie},
   {i=5,t=6,pal=pals.burn3},
   {i=35,pal=pals.burn1},
   {i=36,pal=pals.burn2},
   {i=35,pal=pals.burn3},
   {i=36,pal=pals.burn1},
   {i=35,pal=pals.burn2},
   {i=36,pal=pals.burn3},
  },
  -- die={4,5,6,t=12},
  -- swim={7,8,9,8,t=6},
  run={16,
   {i=17,sfx=snds.step},
   18,
   {i=17,sfx=snds.step},
   t=6
  },
  -- roll={20,21,
  --  {i=20,flpx=true,flpy=true},
  --  {i=21,flpx=true,flpy=true},
  --  t=6
  -- },
  -- crawl={22,23,t=12},
  duck=23,
  -- froze=24,
  hang=33,
  climb={32,
   {i=33,sfx=snds.step},
   {i=32,flpx=true},
   {i=33,flpx=true,sfx=snds.step},
   t=6
  },
  wall=34,
  fall={35,36,t=3},
  fire={37,38,37,t=6},
  zip={39,40,t=3},
  -- swing={48,49,t=6},
  -- attack={t=6,
  --  {i=50,palt=0b1100100001100000,pal={[5]=13}},
  --  {i=50,palt=0b1000110001100000,pal={[1]=13}},
  --  {i=50,palt=0b1000110001000000,pal={[1]=13}},
  --  {i=50,palt=0b1000110000100000,pal={[1]=13}},
  --  {i=50,palt=0b1000010001100000,pal={[1]=13}},
  -- },
  -- poss={51,52,53,t=6},
 },
 enemy={
  _base=192,
  idle={0,2,t=10},
  run={4,6,8,10,t=6},
  jump=12,
  drop=14,
  prethrow=34,
  throw={i=32,t=30,sfx=snds.bdrop},
  knocked={t=3,
   {i=40,pal=pals.burn1},
   {i=40,pal=pals.burn2},
   {i=40,pal=pals.burn3},
  },
  getup={i=46,t=30,sfx=snds.engetup},
 },
 ladder=189,
 plane={
  _base=1,
  fwd=0,
  down=2,
  up=4
 },
 gameover=7
}
apply_sprs_bases(sprs)

local save={
 besttime=0
}
-->8
--game world
local ninja,enemy,enbombs,ninbombs,expls
local hazeclr,hazeptn
local solidflag=0
local ladderflag=1
local breakflag=2

local rooms={ --<y,{celx,cely}>
 [0]={0,0},
 [128]={0,16},
 [256]={16,0},
 [384]={16,16},
 [512]={32,0},
 [640]={32,16},
}
local mapbtm=768
local worldbtm=mapbtm+88

local clocklimit=60*60*9
local clock,clockpaused

function clear_game_objs()
 clear_objs()
 ninja=nil
 enemy=nil
 enbombs={}
 ninbombs={}
 expls={}
 hazeclr=nil
 hazeptn=nil
 clock=0
 clockpaused=true
end

function clock_pause(pause)
 clockpaused=pause
end

function clock_savebest()
 local besttime=dget(save.besttime)
 if clock<besttime then
  dset(save.besttime,clock)
 end
end

function clock_loadbest()
 clock=dget(save.besttime)
 if clock==0 then
  clock=clocklimit
  dset(save.besttime,clocklimit)
 end
end

function room_cell(x,y)
 x,y=flr(x),flr(y)
 local room=rooms[bit.band(y, 0xFFFFFF80)]
 if room then
  return
   room[1]+bit.rshift(bit.band(x, 0x7F), 3),
   room[2]+bit.rshift(bit.band(y, 0x7F), 3)
 end
end

function cell_bound(x,y,axis,dir)
 local c,r=room_cell(x,y)
 if c and fget(mget(c,r),solidflag) then
  local v=axis>0 and y or x
  local bnd=bit.band(flr(v),0xfffffff8)
  if (dir or 1)<0 then
   bnd=bnd+8
  end
  return bnd
 end
end

function obj_ground(o)
 local w,h=o.w*8,o.h*8
 local x,y=o.x,o.y+h
 for x=x,x+w-1,w-1 do
  local bnd=cell_bound(x,y,1,1)
  if bnd then
   return bnd
  end
 end
end

function cell_ladder(x,y,axis)
 local c,r=room_cell(x,y)
 if c and fget(mget(c,r),ladderflag) then
  local v=axis>0 and y or x
  return bit.band(flr(v), 0xFFFFFFF8)
 end
end

function obj_ladder(o)
 local w,h=o.w*8,o.h*8
 local x,y=o.x,o.y
 for x=x,x+w-1,w-1 do
  local ldr=cell_ladder(x,y,0)
  if ldr then
   return ldr
  end
 end
end

function add_rooms()
 for y,room in pairs(rooms) do
  add_obj_map({
   y=y,
   celx=room[1],
   cely=room[2],
   celw=16,
   celh=16
  })
 end
end

function obj_fall_out_y(o)
 if o.y<0
  and o.y+(o.w*8)<cam.y
  or o.y>cam.y+128 then
  kill_obj(o)
 end
end

function update_obj_disintegrate(o)
 update_obj_ani(o)
 o.x=o.x+(o.vx or 0)
 o.y=o.y+(o.vy or 0)
 if o.age>40 then
  kill_obj(o)
 elseif o.age>20 then
  o.fillp=░
 else
  o.fillp=▒
 end
end

-->8
--bombs
local splitbombwholegrav=-1/16
local splitbombhalfgrav=1/16
local fwallgrav=-1/32
local flamegrav=-1/32
local fbombexpldist=16
local godbombspeed=3
local splitbombmaxvely=1.5
local fusecolors={8,14,7}

function draw_bomb(o)
 local secs=ceil((o.fuse or -1)/60)
 local clr=fusecolors[secs]
 if clr then
  txt(secs,o.x+2,o.y-8,clr)
 end
 draw_obj_spr(o)
 if clr then
  pset(o.x+2+rnd(4),
   o.y-1+rnd(4),
   clr)
 end
end

function update_expl(o)
 o.x=o.x+(o.vx or 0)
 o.y=o.y+(o.vy or 0)
 update_obj_ani(o)
 if obj_ani_ending(o) then
  kill_obj(o)
 end
end

function add_puff(o)
 add_obj_spr(o)
 o.update=update_expl
 return o
end

function add_normal_expl(cx,cy)
 add_puff {
  x=cx-8,y=cy-8,
  ani=sprs.expl.tl,
 }
 add_puff {
  x=cx,y=cy-8,
  ani=sprs.expl.tr,
 }
 add_puff {
  x=cx-8,y=cy,
  ani=sprs.expl.bl,
 }
 add_puff {
  x=cx,y=cy,
  ani=sprs.expl.br,
 }
 add(expls, add_obj_spr {
  x=cx-4,y=cy-4,
  ani=sprs.expl.ctr,
  update=update_expl
 })
end

function add_flame_puffs(cx,cy)
 add_puff {
  x=cx-8,y=cy-8,
  ani=sprs.flameexpl.left,
 }
 add_puff {
  x=cx,y=cy-8,
  ani=sprs.flameexpl.right,
 }
end

function add_flame_expl(cx,cy)
 add_flame_puffs(cx,cy)
 add(expls, add_obj_spr {
  x=cx-4,y=cy-4,
  ani=sprs.flamepuff,
  update=update_expl
 })
end

function bomb_explode(o)
 o.addexpl(obj_spr_center(o))
 kill_obj(o)
end

function update_bomb_normal(o)
 o.y=o.y+o.vy
 update_obj_ani(o)
 obj_fall_out_y(o)
end

function update_bomb_split_whole(o)
 local bombs,ay=enbombs,splitbombwholegrav
 if o.target==enemy then
  bombs,ay=ninbombs,-ay
 end
 local vy=o.vy
 vy=ay<0
  and max(0,vy+ay)
  or min(0,vy+ay)
 if vy==0 then
  add(bombs,add_bomb({
   x=o.x,y=o.y,
   vx=-.25,vy=-.25
  }, "splithalf"))
  add(bombs,add_bomb({
   x=o.x,y=o.y,
   vx=.25,vy=-.25
  }, "splithalf"))
  add_puff {
   x=o.x,y=o.y,
   vy=-.5,
   ani=sprs.splitpuff
  }
  kill_obj(o)
 end
 o.vy=vy
 o.x,o.y=o.x+o.vx,o.y+vy
 update_obj_ani(o)
 obj_fall_out_y(o)
end

function update_bomb_split_half(o)
 local vx,vy=o.vx,o.vy
 -- if vx<0 then
 --  vx=min(0,vx+.0625)
 -- elseif vx>0 then
 --  vx=max(0,vx-.0625)
 -- end
 local ay=o.target==enemy
  and -splitbombhalfgrav
  or splitbombhalfgrav
 vy=min(vy+ay,splitbombmaxvely)
 o.vx,o.vy=vx,vy
 o.x,o.y=o.x+vx,o.y+vy
 update_obj_ani(o)
 obj_fall_out_y(o)
end

function update_fwall_bomb(o)
 local bombs,ay=enbombs,fwallgrav
 if o.target==enemy then
  bombs,ay=ninbombs,-ay
 end
 local vy=o.vy
 vy=ay<0
  and max(.25,vy+ay)
  or min(-.25,vy+ay)
 o.dist=(o.dist or 0)+abs(vy)
 if o.dist>=32 then
  for vx=-2,2 do
   add(bombs,add_bomb({
    target=o.target,
    x=o.x,y=o.y,
    vx=vx,
    vy=o.target==enemy
     and -1.5 or 1.5,
    ax=vx*-.0625
   }, "flame"))
  end
  add_puff {
   x=o.x,y=o.y,
   vy=-.5,
   ani=sprs.flamepuff
  }
  kill_obj(o)
 end
 o.vy=vy
 o.x,o.y=o.x+o.vx,o.y+vy
 update_obj_ani(o)
 obj_fall_out_y(o)
end

function update_fwall_flame(o)
 local vx,vy,ax=o.vx,o.vy,o.ax
 if vx<0 then
  vx=min(0,vx+ax)
 elseif vx>0 then
  vx=max(0,vx+ax)
 end
 local ay=o.target==enemy
  and -flamegrav
  or flamegrav
 if ay<0 then
  vy=max(vy+ay,1)
 else
  vy=min(vy+ay,-1)
 end
 o.dist=(o.dist or 0)+abs(vy)
 o.vx,o.vy=vx,vy
 o.x,o.y=o.x+vx,o.y+vy
 update_obj_ani(o)
 if o.dist>=80 then
  add_flame_puffs(obj_spr_center(o))
  kill_obj(o)
 end
end

function update_fbomb_expls(o)
 if o.age%6==0 then
  local dist=(o.expldist or 0)+4
  o.expldist=dist
  local cx,cy=obj_spr_center(o)
  for dy=-1,1,2 do
   for dx=-1,1,2 do
    add(expls,add_normal_expl(
     cx+dx*dist,cy+dy*dist
    ))
   end
  end
 end
 if o.age>=30 then
  kill_obj(o)
 end
end

function update_fbomb_preexpl(o)
 update_obj_ani(o)
 local target=o.target
 local cx,cy=obj_spr_center(o)
 local tx,ty=obj_spr_center(target)
 local vx,vy=unitv(cx,cy,tx,ty)
 o.vx,o.vy=vx*.5,vy*.5
 o.x,o.y=o.x+o.vx,o.y+o.vy
 local t=(o.t or 30)-1
 o.t=t
 if t<=0 then
  bomb_explode(o)
  add_obj({
   x=o.x,y=o.y,
   w=o.w,h=o.h,
   update=update_fbomb_expls
  })
 end
end

function update_fbomb_fall(o)
 update_obj_ani(o)
 if o.x<8 then
  o.vx=abs(o.vx)
 elseif o.x>112 then
  o.vx=-abs(o.vx)
 end
 o.x,o.y=o.x+o.vx,o.y+o.vy
 local tx,ty=o.target.x,o.target.y
 if not o.target.dying
 and abs(tx-o.x)<fbombexpldist
 and abs(ty-o.y)<fbombexpldist then
  o.vx,o.vy=0,0
  o.update=update_fbomb_preexpl
 end
end

function update_godbomb_fly(o)
 o.x,o.y=o.x+o.vx,o.y+o.vy
 update_obj_ani(o)
 obj_fall_out_y(o)
end

function update_godbomb_prefly(o)
 o.y=o.y+o.vy
 o.dist=(o.dist or 0)+abs(o.vy)
 if o.dist>=16 then
  local vx,vy=0,-1
  if not o.target.hidden then
   local cx,cy=obj_spr_center(o)
   local tx=o.target.x+(o.target.w*4)
   local ty=o.target.y
   vx,vy=unitv(cx,cy,tx,ty)
  end
  o.vx,o.vy=vx*godbombspeed,vy*godbombspeed
  o.update=update_godbomb_fly
  sfx(snds.godbomb)
 end
 update_obj_ani(o)
end

function update_bomb_fuse(o)
 o.fuse=o.fuse-1
 if o.fuse<=0 then
  bomb_explode(o)
 end
 update_obj_ani(o)
end

function start_bomb_fuse(o)
 o.fuse=abs(o.fuse)
 o.updateonthrow=o.updateonthrow or o.update
 o.update=update_bomb_fuse
end

function start_bomb_thrown(o)
 o.update=o.updateonthrow
 o.updateonthrow=nil
 o.fuse=-1
 o.target=enemy
 o.flpy=true
 o.dist=nil
end

local bombtmpls={
 normal={
  fuse=180,
  vx=0,vy=1.5,
  ani=sprs.bomb.normal,
  update=update_bomb_normal,
 },
 split={
  fuse=180,
  vx=0,vy=2,
  ani=sprs.bomb.split,
  update=update_bomb_split_whole,
 },
 splithalf={
  fuse=180,
  ani=sprs.bomb.split,
  update=update_bomb_split_half,
 },
 fwall={
  fuse=180,
  vx=0,vy=1.5,
  ani=sprs.bomb.fwall,
  update=update_fwall_bomb,
 },
 flame={
  h=2,
  fuse=0,
  cantcatch=true,
  ani=sprs.flame,
  addexpl=add_flame_expl,
  update=update_fwall_flame,
 },
 fbomb={
  fuse=180,
  vx=1.5,vy=1.5,
  ani=sprs.fbomb,
  update=update_fbomb_fall,
  updateonthrow=update_fbomb_fall,
 },
 godbomb={
  fuse=180,
  vy=.5,
  ani=sprs.godbomb,
  update=update_godbomb_prefly,
  updateonthrow=update_godbomb_prefly,
 }
}

function add_bomb(o,tmpl)
 if type(tmpl)=="string" then
  tmpl=bombtmpls[tmpl]
 end
 tmpl=type(tmpl)=="table" and tmpl
  or bombtmpls.normal
 for k,v in pairs(tmpl) do
  o[k]=v
 end
 add_obj_spr(o)
 o.draw=draw_bomb
 o.fuse=-o.fuse
 o.addexpl=o.addexpl
  or add_normal_expl
 return o
end

function obj_explode_bombs(o,bombs)
 local heldbomb=o.bomb
 for bomb in all(bombs) do
  if bomb~=o
  and bomb~=heldbomb
  and aabbs(o.x,o.y,
   o.w*8,o.h*8,
   bomb.x+(bomb.w*2),
   bomb.y+(bomb.w*2),
   bomb.w*4,bomb.h*4)
  then
   bomb_explode(bomb)
  end
 end
end

function obj_hit_any_expl(o)
 for expl in all(expls) do
  if aabbs(o.x,o.y,
   o.w*8,o.h*8,
   expl.x,expl.y,
   expl.w*8,expl.h*8)
  then
   return expl
  end
 end
end
-->8
--ninja

local ninstartlife=5
local ninmaxstartlife=9
local ninrunaccel=.25
local nintoprunspd=1.5
local nintopfallspd=4
local ningrav=1/8
local ninclimbaccel=.5
local nintopclimbspd=1.5
local ninjumpvely=-2
local ninjumpinvely=-3
local ninblownoutvely=-3
local ninthrowbombvely=-4
local nininvul=180

function update_nin_invul(o)
 if o.invul then
  o.invul=o.invul-1
  if o.invul<=0 then
   o.invul=nil
  end
 end
end

function nin_update_held_bomb(o)
 local b=o.bomb
 if b then
  if obj_dead(b) then
   o.bomb=nil
  else
   b.x,b.y=o.x,o.y-4
  end
 end
end

function cam_on_nin(o)
 local vy=mid(-camtopspd,o.y-96-cam.y,camtopspd)
 cam.y=min(cam.y+vy,worldbtm-128)
end

function update_nin_death(o)
 update_obj_ani(o,sprs.ninja.blownup)
 o.vy=o.vy+ningrav
 o.y=o.y+o.vy
 if o.y>cam.y+128 then
  if o.life>0 then
   o.dying=nil
   o.y=cam.y+128
   start_nin_jumpin(o)
  else
   sfx(-1)
   music(snds.deadmus)
   kill_obj(o)
   clock_pause(true)
  end
 end
end

function nin_start_dying(o)
 o.life=o.life-1
 if o.life<=0 then
  music(-1)
 end
 o.vx=0
 o.vy=ninblownoutvely
 o.dying=true
 o.update=update_nin_death
 if o.bomb then
  bomb_explode(o.bomb)
  o.bomb=nil
 end
end

function nin_hit_objs(o)
 if not o.invul then
  obj_explode_bombs(o,enbombs)
  if obj_hit_any_expl(o) then
   nin_start_dying(o)
  end
 end
end

function nin_coll_vy(x,y,w,h,vy)
 local bnd,edge,cmp

 if vy<0 then
  bnd=-10000
  edge=y
  cmp=max
 elseif vy>0 then
  bnd=mapbtm
  edge=y+h
  cmp=min
 else
  return 0
 end

 for x=x,x+w-1,w-1 do
  local cbnd=cell_bound(x,edge,1,vy)
  if cbnd then
   bnd=cbnd
   break
  end
 end
 return cmp(0,bnd-edge)
end

function nin_coll_vx(x,y,w,h,vx)
 local bnd,edge,cmp

 if vx<0 then
  bnd=0
  edge=x
  cmp=max
 elseif vx>0 then
  bnd=128
  edge=x+w
  cmp=min
 else
  return 0
 end

 -- check only his top corner against block
 -- so he can mantle onto block's top corner
 -- for y=y,y+h-1,h-1 do
  local cbnd=cell_bound(edge,y,0,vx)
  if cbnd then
   bnd=cbnd
   -- break
  end
 -- end
 return cmp(0,bnd-edge)
end

function nin_move_x(o)
 local inx=
  (btn(⬅️) and -1 or 0) +
  (btn(➡️) and 1 or 0)
 local vx,vy=o.vx,o.vy
 if inx==0 then
  if vx<0 then
   vx=min(vx+ninrunaccel,0)
  elseif vx>0 then
   vx=max(0,vx-ninrunaccel)
  end
 else
  vx=mid(-nintoprunspd,vx+inx*ninrunaccel,nintoprunspd)
 end
 vx=vx+nin_coll_vx(o.x+vx,o.y,o.w*8,o.h*8,vx)
 o.vx=vx
 o.x=o.x+vx
end

function nin_climb_y(o)
 local iny=
  (btn(⬆️) and -1 or 0) +
  (btn(⬇️) and 1 or 0)
 local vy=o.vy
 if iny==0 then
  if vy<0 then
   vy=min(vy+ninclimbaccel,0)
  elseif vy>0 then
   vy=max(0,vy-ninclimbaccel)
  end
 else
  vy=mid(-nintopclimbspd,vy+iny*ninclimbaccel,nintopclimbspd)
 end
 local collvy=nin_coll_vy(o.x,o.y+vy,o.w*8,o.h*8,vy)
 vy=vy+collvy
 o.vy=vy
 o.y=o.y+vy
 return collvy
end

function nin_drop_y(o)
 local vx,vy=o.vx,o.vy
 vy=min(vy+ningrav,nintopfallspd)
 vy=vy+nin_coll_vy(o.x,o.y+vy,o.w*8,o.h*8,vy)
 o.vy=vy
 o.y=o.y+vy
end

function update_nin_flpx(o,dirx)
 if dirx~=0 then
  o.flpx=dirx<0
 end
end

function update_nin_air_ani(o)
 update_nin_flpx(o,dir_input_x())
 update_obj_ani(o,sprs.ninja.jump)
end

function update_nin_ground_ani(o)
 local inx=dir_input_x()
 update_nin_flpx(o,inx)
 local ani
 if inx~=0 then
  ani=sprs.ninja.run
 else
  ani=sprs.ninja.idle
 end
 update_obj_ani(o,ani)
end

function nin_try_jump(o,holdok)
 if holdok and btn(🅾️) or btnp(🅾️) then
  o.vy=ninjumpvely
  o.update=update_nin_air
  return true
 end
end

function nin_catch_allowed(o)
 return not o.bomb and not o.dying
  and not o.climbing
end
function nin_catch_box(o)
 local w,h=o.w*8,o.h*4
 return o.x,o.y-h,w,h
end

function nin_find_catch_bomb(o)
 local x,y,w,h=nin_catch_box(o)
 for i=1,#enbombs do
  local b=enbombs[i]
  if not b.cantcatch
  and aabbs(x,y,w,h,
   b.x,b.y,
   b.w*8,b.h*8)
  then
   return b,i
  end
 end
end

function nin_find_coming_bomb(o)
 local bomb,dst=nil,0x7fff
 local x,y,w,h=nin_catch_box(o)
 local warnh=96
 y,h=y-warnh,h+warnh
 local heldbomb=o.bomb
 for b in all(enbombs) do
  if b~=heldbomb
  and not b.cantcatch
  and aabbs(x,y,w,h,
   b.x,b.y,
   b.w*8,b.h*8)
  then
   local d=y+warnh-b.y-(b.h*8)
   if d<dst then
    bomb,dst=b,d
   end
  end
 end
 return bomb,dst
end

function nin_try_catch_bomb(o)
 if not btnp(⬆️) and not btnp(❎) then
  return
 end
 local bomb=o.bomb
 if bomb then
  o.bomb=nil
  add(ninbombs,bomb)
  start_bomb_thrown(bomb)
  bomb.vy=ninthrowbombvely
  sfx(snds.throw)
 else
  local bi
  bomb,bi=nin_find_catch_bomb(o)
  if bomb then
   bomb.vx=0
   bomb.vy=0
   o.bomb=bomb
   swappop(enbombs,bi)
   start_bomb_fuse(bomb)
   sfx(snds.catch)
   return bomb
  end
 end
end

function update_nin_climb_ani(o)
 local iny=dir_input_y()
 local ani
 if iny~=0 then
  ani=sprs.ninja.climb
 else
  ani=sprs.ninja.hang
 end
 update_obj_ani(o,ani)
end

function update_nin_climb(o)
 o.climbing=true
 nin_hit_objs(o)
 if o.dying then
  o.climbing=nil
  return
 end
 update_nin_invul(o)
 if nin_try_jump(o) then
  o.vx=nintoprunspd*dir_input_x()
  o.climbing=nil
 else
  local collvy=nin_climb_y(o)
  if collvy<0 then
   o.update=update_nin_ground
   o.climbing=nil
  elseif not obj_ladder(o) then
   o.update=update_nin_air
   o.climbing=nil
  end
 end
 update_nin_climb_ani(o)
 cam_on_nin(o)
end

function nin_try_climb(o)
 local iny=dir_input_y()
 local climbldr=iny~=0
  and not o.bomb
  and obj_ladder(o)
 if climbldr then
  o.jumpagain=nil
  o.x=climbldr
  o.vx=0
  o.vy=min(0,o.vy)
  o.update=update_nin_climb
  return true
 end
end

function update_nin_air(o)
 nin_try_catch_bomb(o)
 nin_hit_objs(o)
 if o.dying then
  return
 end
 update_nin_invul(o)
 nin_drop_y(o)
 nin_move_x(o)
 o.jumpagain=o.jumpagain or btnp(🅾️)
 if nin_try_climb(o) then
 elseif obj_ground(o) then
  if o.jumpagain and nin_try_jump(o,true) then
  else
   o.update=update_nin_ground
  end
  o.jumpagain=nil
 end
 nin_update_held_bomb(o)
 update_nin_air_ani(o)
 cam_on_nin(o)
end

function update_nin_ground(o)
 nin_try_catch_bomb(o)
 nin_hit_objs(o)
 if o.dying then
  return
 end
 update_nin_invul(o)
 nin_move_x(o)
 if nin_try_climb(o) then
 elseif nin_try_jump(o) then
 else
  local grnd=obj_ground(o)
  if grnd then
   o.vy=grnd-o.y-(o.h*8)
   o.y=o.y+o.vy
  else
   o.update=update_nin_air
  end
 end
 nin_update_held_bomb(o)
 update_nin_ground_ani(o)
 cam_on_nin(o)
end

function update_nin_jumpin(o)
 local vy=o.vy
 vy=min(vy+ningrav,nintopfallspd)
 o.vy=vy
 o.y=o.y+vy
 update_nin_air_ani(o)
 if o.vy>0 then
  clock_pause(nil)
  o.update=update_nin_air
  return
 end
end

function start_nin_jumpin(o)
 o.vx=0
 o.vy=ninjumpinvely
 o.invul=nininvul
 o.update=update_nin_jumpin
end

function update_plane_flyin(o)
 o.vx=o.vx+o.ax
 o.vy=o.vy+o.ay
 o.x=o.x+o.vx
 o.y=o.y+o.vy
 if o.nin then
  o.nin.x=o.x+4
  o.nin.y=o.y-4
  -- cam_on_nin(o.nin)
 end
 if o.vy>=0 then
  o.ax=abs(o.ax)
  if o.nin then
   start_nin_jumpin(o.nin)
   o.nin=nil
  end
 end
 if o.x>128 then
  kill_obj(o)
 end
 update_obj_ani(o,
  o.vy<-1 and sprs.plane.up
  or o.vy>1 and sprs.plane.down
  or sprs.plane.fwd)
end

function add_plane()
 return add_obj_spr {
  ani=sprs.plane.up,
  x=-16,y=cam.y+88,
  w=2,h=2,
  vx=2.5,vy=-2,
  ax=-1/32,ay=.0625,
  nin=ninja,
  update=update_plane_flyin
 }
end

function draw_ninja(o)
 if (o.invul or 0)%4<=1 then
  draw_obj_spr(o)
 end
 if nin_catch_allowed(o)
 or o.climbing then
  local b,d=nin_find_coming_bomb(o)
  if b then
   d=max(0,d)
   local x,y,w,h=nin_catch_box(o)
   local clr,fp=5,░
   if d<32 then
    clr,fp=7,█
   elseif d<64 then
    clr,fp=6,▒
   end
   pal()
   fillp(fp)
   oval(x-(d*2),y-d,x+w+(d*2),y+h+d,clr)
   if o.climbing then
    txt("⬅️\n🅾️",o.x-8,o.y,7)
    txt("➡️\n🅾️",o.x+8,o.y,7)
   else
    txt("❎",x+1,y,clr)
   end
   fillp()
  end
 end
end

function add_ninja()
 return add_obj_spr {
  x=-8,y=worldbtm-8,
  ani=sprs.ninja.duck,
  life=ninstartlife,
  draw=draw_ninja
 }
end

function draw_life(life)
 pal()
 fillp()
 local y=121
 local x=0
 for i=1,life do
  spr(sprs.heart,x,y)
  x=x+8
 end
end

function draw_clock()  
 local f=clock%60
 local s=flr(clock/60)%60
 local m=flr(clock/3600)
 if f<10 then
  f="0"..f
 end
 if s<10 then
  s="0"..s
 end
 pal()
 fillp()
 txt(""..m..":"..s..":"..f,100,123,7)
end
-->8
--enemy

local enemyrunspd=2
local enemyhopvely=-4
local enemyhopgrav=1/4
local enemyhurtvely=-2
local enemyhurttime=60
local enemyjumpvely=-4

function enemy_hit_objs(o)
 obj_explode_bombs(o,ninbombs)
 if obj_hit_any_expl(o) then
  start_enemy_hurt(o)
  return true
 end
end

function update_enemy_shot(o)
 if enemy_hit_objs(o) then
  return
 end
 if obj_ani_ending(o) then
  start_enemy_move(o)
  return
 end
 update_obj_ani(o,o.sprset.throw)
end

function start_enemy_shot(o)
 o.vx=0
 o.vy=0
 o.readytofire=nil
 o.update=update_enemy_shot
 update_obj_ani(o,o.sprset.throw)
 local b=add_bomb({
  target=ninja,
  x=o.x+(o.w*2),
  y=o.y+(o.h*2)
 },o.bombtmpl)
 if o.flpx and b.vx then
  b.vx=-b.vx
 end
 add(enbombs,b)
end

function set_enemy_level(o,l)
 o.level=l
 local lvl=enemylevels[l]
 if lvl then
  for k,v in pairs(lvl) do
   o[k]=v
  end
  o.ladderdrops=scopy(o.ladderdrops)
 end
end

function update_enemy_jump(o)
 local ladders=o.ladderdrops
 if ladders then
  local ly=o.laddery or o.y
  for i,lx in ipairs(ladders) do
   if lx then
    local c,r=room_cell(lx,ly)
    local spri=mget(c,r)
    if fget(spri, breakflag)
    or not fget(spri,solidflag) then
     mset(c,r,sprs.ladder)
    else
     ladders[i]=false
    end
   end
  end
  o.laddery=ly+8
 end
 o.y=o.y+o.vy
 update_obj_ani(o,o.sprset.jump)
 if o.y<=o.floory then
  o.y=o.floory
  o.laddery=nil
  set_enemy_level(o,o.level+1)
  start_enemy_move(o)
 end
end

function start_enemy_jump(o)
 o.vy=enemyjumpvely
 o.floory=o.y-128
 o.update=update_enemy_jump
 clock_pause(nil)
end

function update_enemy_warpin(o)
 update_obj_ani(o,o.sprset.warpin)
 if obj_ani_ending(o) then
  start_enemy_shot(o)
 end
end

function update_enemy_hiding(o)
 o.hidetime=o.hidetime+1
 if o.hidetime>120 then
  o.x=8+rnd(96)
  o.flpx=ninja.x<o.x
  o.hidden=false
  o.hidetime=nil
  o.update=update_enemy_warpin
 end
end

function update_enemy_warpout(o)
 update_obj_ani(o,o.sprset.warpout)
 if obj_ani_ending(o) then
  o.hidden=true
  o.hidetime=0
  o.update=update_enemy_hiding
 end
end

function update_enemy_getup(o)
 update_obj_ani(o,o.sprset.getup)
 if obj_ani_ending(o) then
  start_enemy_jump(o)
 end
end

function update_enemy_dying(o)
 update_obj_ani(o)
 local i=(o.dyingtime or 0)+1
 o.dyingtime=i
 if i<=300 then
  if i>240 then
   o.fillp=░
  elseif i>180 then
   o.fillp=▒
  end
  if i%6==0 then
   add_normal_expl(o.x+rnd(16),o.y+rnd(16))
  end
  if i==300 then
   o.hidden=true
   hazeptn=░
   hazeclr=0
  end
 elseif i==330 then
  hazeptn=▒
 elseif i==360 then
  hazeptn=█
 elseif i==480 then
  kill_obj(o)
 end
end

function enemy_change(o)
 add_obj_spr({
  x=o.x,y=o.y,
  vy=-.5,
  w=o.w,h=o.h,
  flpx=o.flpx,
  ani=o.ani,
  update=update_obj_disintegrate
 })
 o.sprset=sprs.enemyskull
end

function update_enemy_hurt(o)
 update_obj_ani(o,o.sprset.knocked)
 o.vy=o.vy+ningrav
 o.y=o.y+o.vy
 if o.y>=o.floory then
  o.y=o.floory
  local time=o.time or 0
  time=time+1
  if time>enemyhurttime then
   o.time=nil
   if o.level<#enemylevels then
    if o.level+1==#enemylevels then
     enemy_change(o)
    end
    o.update=update_enemy_getup
    local mus=enemylevels[o.level+1].music
    if mus then
     music(mus)
    end
   else
    clock_savebest()
    o.update=update_enemy_dying
   end
  else
   o.time=time
  end
 end
end

function enemy_say_taunt(o)
 local taunt=o.taunt
 if taunt then
  o.taunt=nil
  add_obj_text {
   text=taunt,
   x=0,y=16,
   clr=8,
   update=function(o)
    o.x=cam.x
    o.y=cam.y+24
    if o.age>=180 then
     kill_obj(o)
    end
   end
  }
 end
end

function start_enemy_hurt(o)
 o.vx=0
 o.vy=enemyhurtvely
 o.update=update_enemy_hurt
 ninja.invul=180
 if o.level>=#enemylevels
 or enemylevels[o.level+1].music then
  music(-1)
 end
 sfx(snds.expl2)
 clock_pause(true)
end

function enemy_move_x(o)
 local x=o.x+o.vx
 if x>=104 then
  o.x=104
  o.vx=-o.vx
  o.readytofire=true
 elseif x<8 then
  o.x=8
  o.vx=-o.vx
  o.readytofire=true
 else
  o.x=x
 end
 o.flpx=o.vx<0
end

function enemy_hop_y(o)
 local vy=o.vy+enemyhopgrav
 local y=o.y+vy
 if y>=o.floory then
  y=o.floory
  vy=enemyhopvely
 end
 o.y,o.vy=y,vy
end

function enemy_try_fire(o)
 if ninja.y<o.y+128
 and o.readytofire
 and o.y==o.floory then
  local firedistx=o.firedistx or 2
  local dx=ninja.x+(ninja.w*4)
   -(o.x+(o.w*4))
  if abs(dx)<firedistx then
   start_enemy_shot(o)
   return true
  end
 end
end

function update_enemy_hop(o)
 if enemy_hit_objs(o) then
  return
 end
 if ninja.y<o.floory+128 then
  enemy_say_taunt(o)
 end
 if enemy_try_fire(o) then
  return
 end
 enemy_move_x(o)
 enemy_hop_y(o)
 update_obj_ani(o,
  o.vy<0 and o.sprset.jump
  or o.sprset.drop)
end

function update_enemy_run(o)
 if enemy_hit_objs(o) then
  return
 end
 if ninja.y<o.y+128 then
  enemy_say_taunt(o)
 end
 if enemy_try_fire(o) then
  return
 end
 enemy_move_x(o)
 update_obj_ani(o,o.sprset.run)
end

function start_enemy_move(o)
 o.vx=o.flpx and -enemyrunspd
  or enemyrunspd
 o.vy=0
 o.readytofire=nil
 o.update=o.movefunc or update_enemy_run
end

enemylevels={
 [1]={
  bombtmpl=bombtmpls.normal,
  ladderdrops={32,88},
  movefunc=update_enemy_run,
  taunt="          here, catch!          "
 },
 [2]={
  bombtmpl=bombtmpls.split,
  ladderdrops={24},
  firedistx=4,
  movefunc=update_enemy_run,
  taunt="        double your pain!       "
 },
 [3]={
  bombtmpl=bombtmpls.fwall,
  ladderdrops={104},
  firedistx=8,
  movefunc=update_enemy_run,
  taunt="          you're toast!         "
 },
 [4]={
  bombtmpl=bombtmpls.fbomb,
  firedistx=128,
  ladderdrops={16},
  movefunc=update_enemy_hop,
  taunt="       x marks your grave!      "
 },
 [5]={
  music=snds.finalmus,
  bombtmpl=bombtmpls.godbomb,
  movefunc=update_enemy_warpout,
  firedistx=32,
 }
}

function draw_enemy(o)
 if not o.hidden then
  draw_obj_spr(o)
 end
end

function add_enemy(lvl)
 lvl=lvl or 1
 local o=add_obj_spr{
  x=56,y=mapbtm-128*(1+lvl),
  vx=0,vy=0,
  w=2,h=2,
  sprset=sprs.enemy,
  draw=draw_enemy
 }
 o.floory=o.y
 set_enemy_level(o,lvl)
 start_enemy_move(o)
 return o
end
-->8
--game phases

local stars={}
for y=16,80,32 do
 for x=16,80,32 do
  add(stars,x+rnd(32))
  add(stars,y+rnd(32))
 end
end
local clouds={}
for y=120,128,8 do
 for x=0,112,16 do
  add(clouds,x+rnd(16))
  add(clouds,y+rnd(16))
 end
end

function draw_sky()
 pal()
 fillp(░)
 rectfill(0,104,128,108,1)
 fillp(▒)
 rectfill(0,108,128,128,1)
 fillp()
 circfill(96,24,4,6)
 for i=2,#stars,2 do
  pset(stars[i-1],stars[i],6)
 end
 for i=2,#clouds,2 do
  local x,y=clouds[i-1],clouds[i]
  circfill(x,y,16,13)
  circfill(x-1,y+1,16,1)
 end
end

function draw_credits()
 cls()
 draw_sky()
 draw_objs()
end

function update_credits()
 update_objs()
 if btnp(🅾️) then
  start_title()
 end
end

function start_credits()
 camera()
 clear_game_objs()
 add_obj_text {
  x=16,y=128,
  update=function(o)
   local vy=(btn(⬆️) or btn(⬇️))
    and -1 or -.125
   o.y=max(8,o.y+vy)
  end,
  text=[[
A toy box jam 2023 GAME

CONCEPT
DESIGN
PROGRAM

 iori branford

GRAPHICS
SOUNDS

 tom hall
 lafolie
 toby hefflin

MUSIC

 gruber
]]
 }
 add_obj_text {
  text="🅾️close",
  x=96,y=120
 }
 music(snds.endmus)
 _update60=update_credits
 _draw=draw_credits
end

function update_game()
 if not clockpaused
 and clock<clocklimit then
  clock=clock+1
 end
 update_objs()
 cleanup_dead_objs()
 cleanup(enbombs,obj_dead)
 cleanup(ninbombs,obj_dead)
 cleanup(expls,obj_dead)

 if obj_dead(ninja) then
  if bit.band(btn(), 0x3f)~=0 then
   start_title()
  end
 elseif obj_dead(enemy) then
  start_credits()
 end
end

function draw_game()
 cls()
 draw_sky()
 camera(cam.x,cam.y)
 draw_objs()
 camera()
 draw_life(ninja.life)
 draw_clock()
 if obj_dead(ninja) then
  spr(sprs.gameover,
   64-16,64-8,
   4,2)
 end
 if hazeptn and hazeclr then
  fillp(hazeptn)
  rectfill(0,0,128,128,hazeclr)
 end
end

function start_game()
 local lvl=nil
 cam.x=0
 cam.y=worldbtm-128
 if lvl then
  cam.y=cam.y-128*lvl
 end
 clear_game_objs()
 add_rooms()
 enemy=add_enemy(lvl)
 ninja=add_ninja()
 add_plane()
 poke(0X5F5C, 255)
 music(snds.gamemus)
 _update60=update_game
 _draw=draw_game
end

function update_title()
 if btnp(🅾️) then
  start_game()
 elseif btnp(❎) then
  start_credits()
 elseif btnp(⬅️) then
  ninstartlife=max(1,ninstartlife-1)
 elseif btnp(➡️) then
  ninstartlife=min(ninmaxstartlife,
   ninstartlife+1)
 end
end

function draw_title()
 cls()
 draw_sky()
 draw_objs()
 draw_life(ninstartlife)
 txt("best",80,123,7)
 draw_clock()
end

function start_title()
 reload(0x2000,0x2000,0x1000)
 pal()
 poke(0X5F5C, 0)
 clear_game_objs()
 clock_loadbest()
 camera()
 add_obj_text {
  x=8,y=48,
  text=[[
rise to the commander
  of the wolf triad

⬅️/➡️ set starting life 1-9
🅾️ start game
❎ view credits
]]
 }
 music(snds.titlemus)
 _update60=update_title
 _draw=draw_title
end

function _init()
 cartdata("rttcotwt")
 start_title()
end
