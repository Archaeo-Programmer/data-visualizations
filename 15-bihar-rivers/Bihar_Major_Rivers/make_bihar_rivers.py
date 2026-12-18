import shapely, geopandas as gpd, pandas as pd, numpy as np, os, matplotlib; matplotlib.use('Agg'); import matplotlib.pyplot as plt
from shapely.geometry import box
W="/path/to/India Water"; out=f"{W}/Bihar_Major_Rivers"; U=32645
VIEW=(82.9,23.8,88.7,27.95)
bihar=gpd.read_file(f"{out}/bihar_boundary.geojson").to_crs(U)
viewU=gpd.GeoSeries([box(*VIEW)],crs=4326).to_crs(U).iloc[0]
biharU=bihar.buffer(5000).iloc[0]
hr=gpd.read_file(f"{W}/HydroRIVERS_v10_as.gdb/HydroRIVERS_v10_as.gdb", bbox=(81.5,23.0,89.5,29.0), engine='pyogrio').to_crs(U).set_index('HYRIV_ID')
nd=hr.NEXT_DOWN.to_dict(); L=hr.geometry.length; up=hr.UPLAND_SKM.to_dict()
ups={}
for k,v in nd.items(): ups.setdefault(v,[]).append(k)
inview=set(hr.index[hr.intersects(viewU)])
wr=gpd.read_parquet(f"{W}/WRIS_Rivers.parquet", bbox=VIEW).to_crs(U)
# (name, WRIS names, rank) -- order matters: parents before tributaries
spec=[('Ganga',['Ganga'],1),('Kosi',['Kosi'],1),('Gandak',['Gandak','Bari Gandak Or Narayni'],1),('Ghaghara',['Ghaghara'],1),
('Son',['Sone'],1),('Burhi Gandak',['Burhi Gandak'],2),('Bagmati',['Bagmati','Baghmati','Bagmati or Lakhandai or L Beky'],2),
('Kamla',['Kamla','Kamla Balan'],2),('Bhutahi Balan',['Bhati Balan'],3),('Mahananda',['Mahananda'],2),('Kankai',['Kankai'],3),
('Kiul',['Kiul'],2),('Phalgu',['Phalgu','Mohana','Mohani','Dhanahiya','Harohar'],2),('Punpun',['Punpun'],2),('Karmanasa',['Karamnasa'],2),
('North Koel',['North Koel'],3),('Batane',['Batane'],3),('Madar',['Madar'],3),('Barnar',['Barnar'],3),('Chandan',['Chandan'],3),('Barakar',['Barakar'],3)]
xcut=gpd.GeoSeries.from_xy([87.0],[26],crs=4326).to_crs(U).x[0]
assigned={}; rows=[]
def down(s):
    t=[];c=s
    while c in hr.index and c not in assigned: t.append(c); c=nd[c]
    return t, (c if c in assigned else None)
for name,alts,rank in spec:
    w=wr[wr.rivname.isin(alts)]
    if name=='Kamla': w=w[w.geometry.centroid.x<xcut]
    if name=='Phalgu':  # Mohana: keep only the lower branch that carries Phalgu water east (north of 25.25N)
        w=w[(w.rivname!='Mohana')|(w.geometry.centroid.y>gpd.GeoSeries.from_xy([85.3],[25.25],crs=4326).to_crs(U).y[0])]
    wg=w.union_all().intersection(viewU); buf=wg.buffer(2500)
    cand=hr[hr.intersects(buf)]
    cand=cand[(cand.geometry.intersection(buf).length/L[cand.index]>0.5)&(cand.UPLAND_SKM>50)&~cand.index.isin(list(assigned))]
    inbuf=set(cand.index); best=None
    for s in cand.sort_values('DIST_DN_KM',ascending=False).index[:400]:
        t,_=down(s); k=max([i for i,x in enumerate(t) if x in inbuf],default=-1); t=t[:k+1]
        sc=sum(L[x] for x in t if x in inbuf)
        if best is None or sc>best[0]: best=(sc,t)
    t=best[1]
    # downstream continuation to the parent river (max 120 km)
    tail,hit=down(nd[t[-1]]) if nd[t[-1]] in hr.index else ([],None)
    joined=None
    if name=='Punpun': tail=[]; hit=None   # HydroRIVERS routes Punpun into the Mohani channel; WRIS ends it at the Ganga (Fatuha)
    if hit is not None and sum(L[x] for x in tail)<120e3: t=t+tail; joined=assigned[hit]
    elif nd[t[-1]] in assigned: joined=assigned[nd[t[-1]]]
    # upstream extension along the largest tributary, while inside the view
    while len(t)>1 and up[t[1]]>2*up[t[0]]: t=t[1:]   # drop side-tributary reaches at the head
    head=[]; c=t[0]
    while True:
        cs=[x for x in ups.get(c,[]) if x not in assigned and x in inview]
        if not cs: break
        c=max(cs,key=lambda x:up[x])
        if up[c]<150: break
        head.append(c)
    t=head[::-1]+t
    for x in t: assigned[x]=name
    geom=hr.loc[t].union_all()
    if name=='Punpun':
        from shapely.geometry import LineString, Point; from shapely.ops import nearest_points
        g0=hr.loc[t[-1]].geometry; g0=g0.geoms[-1] if hasattr(g0,'geoms') else g0
        e=Point(g0.coords[-1]); gg=hr.loc[[k for k,v in assigned.items() if v=='Ganga']].union_all()
        q=nearest_points(e,gg)[1]
        if e.distance(q)<12000: geom=geom.union(LineString([e,q])); joined='Ganga'
        print('  Punpun connector m:',round(e.distance(q)))
    geom=shapely.line_merge(geom.intersection(viewU)) if geom.intersection(viewU).geom_type=='MultiLineString' else geom.intersection(viewU)
    rows.append(dict(name=name,rank=rank,joins=joined or '',len_km=round(geom.length/1000,1),
        bihar_km=round(geom.intersection(biharU).length/1000,1),dis_cms=round(float(hr.loc[t].DIS_AV_CMS.max()),0),geometry=geom))
    print(f"{name:14s} len={geom.length/1000:6.0f}km bihar={rows[-1]['bihar_km']:6.0f}km joins={joined}")
r=gpd.GeoDataFrame(rows,crs=U).to_crs(4326)
for e in ['geojson','shp','shx','dbf','prj','cpg']:
    p=f"{out}/bihar_major_rivers.{e}"; os.path.exists(p) and os.remove(p)
r.to_file(f"{out}/bihar_major_rivers.geojson",driver='GeoJSON'); r.to_file(f"{out}/bihar_major_rivers.shp")
fig,ax=plt.subplots(figsize=(13,9.5)); ax.set_facecolor('#e9efe0')
bihar.to_crs(4326).plot(ax=ax,color='#b9cf9c',edgecolor='#555',linewidth=1.5)
r.plot(ax=ax,color='#2f7fc1',linewidth=r['rank'].map({1:2.6,2:1.4,3:0.9}))
for _,x in r.iterrows():
    g=x.geometry; g=max(g.geoms,key=lambda l:l.length) if hasattr(g,'geoms') else g
    p=g.interpolate(0.45,normalized=True); ax.annotate(x['name'],(p.x,p.y),fontsize=9,color='#223')
ax.set_xlim(VIEW[0],VIEW[2]); ax.set_ylim(VIEW[1],VIEW[3]); ax.set_aspect(1/np.cos(np.radians(26)))
ax.set_title('Major rivers of Bihar (HydroRIVERS centerlines, named via India-WRIS)')
plt.savefig(f"{out}/preview.png",dpi=100,bbox_inches='tight')
