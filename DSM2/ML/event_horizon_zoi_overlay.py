"""Recreate Shiny Event Horizon reaches and overlay week-one ZOI contours.
Place at DSM2/ML/event_horizon_zoi_overlay.py.
Run: python DSM2/ML/event_horizon_zoi_overlay.py 20261201
Requires: geopandas, shapely>=2, pandas, numpy, matplotlib, folium.
"""
from __future__ import annotations
import argparse
import logging
from pathlib import Path
import pandas as pd
import geopandas as gpd
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from shapely.geometry import LineString, MultiLineString
from shapely.ops import substring

LOG=logging.getLogger('EH_ZOI')
ROOT=Path(__file__).resolve().parents[2]
EMULATOR=ROOT/'ShinyApp'/'STN_EMULATOR'
SHAPES=EMULATOR/'shapefiles'


def col(frame, choices):
    lookup={c.lower():c for c in frame.columns}
    for name in choices:
        if name.lower() in lookup:return lookup[name.lower()]
    raise ValueError(f'Missing one of {choices} in columns {list(frame.columns)}')


def read_channels():
    txt=EMULATOR/'channel_std_delta_grid_NAVD_20121214.txt'
    lines=txt.read_text(errors='replace').splitlines()
    header=next(i for i,s in enumerate(lines) if s.strip().upper()=='CHANNEL')
    rows=[]
    for line in lines[header+2:]:
        fields=line.split()
        if not fields or fields[0].upper()=='END':break
        if len(fields)>=6:
            try:rows.append((int(fields[0]),float(fields[1]),int(fields[4]),int(fields[5])))
            except ValueError:break
    if not rows:raise ValueError(f'No channel rows parsed from {txt}')
    return pd.DataFrame(rows,columns=['CHAN_NO','LENGTH_FT','UPNODE','DOWNNODE'])


def lines_of(geom):
    if geom.geom_type=='LineString':return [geom]
    if geom.geom_type=='MultiLineString':return list(geom.geoms)
    raise ValueError(f'Expected channel line, got {geom.geom_type}')


def orient(geom,from_point):
    pieces=lines_of(geom)
    # Preserve each component, ordering by proximity to the preceding endpoint.
    remaining=list(pieces);ordered=[];current=from_point
    while remaining:
        best=min(range(len(remaining)),key=lambda i:min(current.distance(__import__('shapely').geometry.Point(remaining[i].coords[0])),current.distance(__import__('shapely').geometry.Point(remaining[i].coords[-1]))))
        part=remaining.pop(best)
        from shapely.geometry import Point
        if current.distance(Point(part.coords[-1]))<current.distance(Point(part.coords[0])):
            part=LineString(list(part.coords)[::-1])
        ordered.append(part);current=Point(part.coords[-1])
    return ordered


def eh_geometry(distance_miles,paths,definition,nodes,channels):
    # Same start-node/region filter and DSM2-length truncation as Shiny.
    paths=paths[(paths.Start_Node==72)&(paths.Region.astype(str).str.upper()=='OMR')]
    if paths.empty:raise ValueError('No OMR paths starting at DSM2 node 72')
    node_id=col(nodes,['DSM2_Node','DSM2NODE','NODE','NODE_ID','NODEID','ID'])
    chan_id=col(channels,['CHAN_NO','CHANO','CHANNEL','CHANNEL_ID','CHANNELID','CHAN','ID'])
    nodes=nodes.copy();channels=channels.copy()
    nodes['_id']=pd.to_numeric(nodes[node_id],errors='coerce')
    channels['_id']=pd.to_numeric(channels[chan_id],errors='coerce')
    node_lookup={int(r['_id']):r.geometry for _,r in nodes.iterrows() if pd.notna(r['_id'])}
    chan_lookup={int(k):group.geometry.tolist() for k,group in channels.groupby('_id') if pd.notna(k)}
    edges={}
    for row in definition.itertuples(index=False):
        edges.setdefault((int(row.UPNODE),int(row.DOWNNODE)),row)
        edges.setdefault((int(row.DOWNNODE),int(row.UPNODE)),row)
    target=float(distance_miles)*5280
    records=[]
    for path in paths.itertuples(index=False):
        sequence=[int(x) for x in str(path.Path).split('_')]
        cumulative=0.0
        for order,(a,b) in enumerate(zip(sequence,sequence[1:]),start=1):
            edge=edges.get((a,b))
            if edge is None:
                LOG.warning('Missing DSM2 channel definition for edge %s->%s',a,b);continue
            if cumulative>=target:break
            fraction=min(1.,(target-cumulative)/float(edge.LENGTH_FT))
            chan=int(edge.CHAN_NO)
            if chan not in chan_lookup or a not in node_lookup:
                LOG.warning('Missing geometry for channel %s',chan);cumulative+=edge.LENGTH_FT;continue
            for g in chan_lookup[chan]:
                ordered=orient(g,node_lookup[a])
                total=sum(piece.length for piece in ordered)
                remaining=fraction*total
                for part in ordered:
                    if remaining<=0:break
                    length=min(part.length,remaining)
                    if length>0:
                        geom=substring(part,0,length)
                        records.append({'CHAN_NO':chan,'Path_Order':order,'Visual_Only':False,'geometry':geom})
                    remaining-=length
            # Shiny adds a visual-only bridge channel 144 before edge 121->123.
            if (a,b)==(121,123) and 144 in chan_lookup:
                for g in chan_lookup[144]:
                    for part in lines_of(g):records.append({'CHAN_NO':144,'Path_Order':order-0.1,'Visual_Only':True,'geometry':part})
            cumulative+=edge.LENGTH_FT
    if not records:raise ValueError('No Event Horizon reach geometry generated')
    return gpd.GeoDataFrame(records,geometry='geometry',crs=channels.crs).to_crs(4326)


def main():
    import folium
    ap=argparse.ArgumentParser(description=__doc__);ap.add_argument('date');a=ap.parse_args()
    logging.basicConfig(level=logging.INFO,format='%(levelname)s: %(message)s')
    prediction=ROOT/'DSM2'/'ML'/'Output'/a.date/f'{a.date}_EventHorizon_predictions.csv'
    eh=pd.read_csv(prediction)
    paths=pd.read_csv(EMULATOR/'Region_Location_Node_Path.csv');paths.columns=paths.columns.str.strip()
    definition=read_channels()
    nodes=gpd.read_file(SHAPES/'i12_DSM2_Grid_V2025-05-28_Hist_nodes.shp').to_crs(26910)
    channels=gpd.read_file(SHAPES/'i12_DSM2_Grid_V2025-05-28_Hist_channels_centerlines.shp').to_crs(26910)
    zoi_path=ROOT/'DSM2'/'ZOI'/a.date/'0.75Contour_week1_shapefile'/'0.75Contour_week1.shp'
    zoi=gpd.read_file(zoi_path).to_crs(4326)
    scen_col=col(zoi,['OMR_flow','OMRI_Scenario']);zoi['_omri']=pd.to_numeric(zoi[scen_col],errors='coerce')
    output=ROOT/'DSM2'/'ML'/'Output'/a.date/'DSM2_Comparison';output.mkdir(parents=True,exist_ok=True)
    palette=['#440154','#31688e','#35b779','#fde725']
    scenarios=sorted(set(pd.to_numeric(eh.OMRI_Scenario)),reverse=True)
    colors={scen:palette[i%len(palette)] for i,scen in enumerate(scenarios)}
    reaches={}
    for row in eh.itertuples(index=False):
        scen=int(row.OMRI_Scenario);miles=float(row.Prediction_Final)
        reach=eh_geometry(miles,paths,definition,nodes,channels)
        reach['OMRI_Scenario']=scen;reach['Event_Horizon_Miles']=miles
        reaches[scen]=reach
    gpd.GeoDataFrame(pd.concat(reaches.values(),ignore_index=True),crs=4326).to_file(output/'event_horizon_reaches.geojson',driver='GeoJSON')
    # One composite plot: all week-one ZOI contours and all scenario-specific EH reaches.
    fig,ax=plt.subplots(figsize=(11,11),layout='constrained')
    channels.to_crs(4326).plot(ax=ax,color='#c9c9c9',linewidth=.35,zorder=1)
    styles=['solid','dashed','dotted','dashdot']
    handles=[]
    for i,scen in enumerate(scenarios):
        zz=zoi[zoi._omri==scen]
        if not zz.empty:zz.plot(ax=ax,color=colors[scen],linewidth=2.5,linestyle=styles[i%4],zorder=3)
        reaches[scen].plot(ax=ax,color=colors[scen],linewidth=1.8,zorder=4)
        handles.append(Line2D([0],[0],color=colors[scen],lw=2.5,ls=styles[i%4],label=f'ZOI {scen}'))
        handles.append(Line2D([0],[0],color=colors[scen],lw=1.8,label=f'EH {scen}: {float(eh.loc[eh.OMRI_Scenario==scen,"Prediction_Final"].iloc[0]):.1f} mi'))
    ax.legend(handles=handles,ncol=2,loc='upper center',bbox_to_anchor=(.5,1.15),fontsize=9)
    ax.set(xlabel='Longitude',ylabel='Latitude',title=f'Week 1 | ZOI 0.75 contours and Event Horizon reaches | {a.date}')
    ax.set_xlim(-121.78,-121.25);ax.set_ylim(37.71,38.10)
    fig.savefig(output/'ZOI_EH_week1_combined.png',dpi=250,bbox_inches='tight');plt.close(fig)
    m=folium.Map(location=[37.94,-121.53],zoom_start=10,tiles='OpenStreetMap')
    for scen in scenarios:
        z=zoi[zoi._omri==scen]
        if not z.empty:folium.GeoJson(z.__geo_interface__,name=f'ZOI {scen}',style_function=lambda f,c=colors[scen]:{'color':c,'weight':3}).add_to(m)
        folium.GeoJson(reaches[scen].__geo_interface__,name=f'Event Horizon {scen}',style_function=lambda f,c=colors[scen]:{'color':c,'weight':5,'opacity':.8}).add_to(m)
    folium.LayerControl(collapsed=False).add_to(m)
    m.save(str(output/'ZOI_EH_week1_combined.html'))
    LOG.info('Wrote overlay outputs to %s',output)

if __name__=='__main__':main()
