"""Weekly DSM2 PTM-versus-emulator comparisons and ZOI/Event Horizon maps.
Install in: delta-model-automation/DSM2/ML/DSM2_ML_compare.py
Run: python DSM2_ML_compare.py 20261201
Optional: --spatial-only or --ptm-only
Dependencies: pandas numpy matplotlib geopandas shapely folium plotly pydsstools
All paths are relative to the script's repository root, not the shell CWD.
"""
from __future__ import annotations
import argparse
import logging
import re
import sys
from pathlib import Path
from collections import defaultdict
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import FuncFormatter

LOG=logging.getLogger('DSM2_ML_compare')
ROOT=Path(__file__).resolve().parents[2]
ML=ROOT/'DSM2'/'ML'
EM=ROOT/'ShinyApp'/'STN_EMULATOR'
SHAPES=EM/'shapefiles'

# Scenario palette matches the original ZOI plotting script for the familiar 4 bins.
# For other scenario sets, colors are interpolated from the same viridis scale.
ZOI_STYLES=['solid',(0,(5,5)),'dotted',(0,(3,1,1,1))]
EH_STYLES=['solid',(0,(7,3)),(0,(2,2)),(0,(8,2,2,2))]
EH_MARKERS=['o','s','^','D','P','X','v','*']
EH_COLOR='#8b1724'

def field(df,options):
    cols={str(c).lower():c for c in df.columns}
    for option in options:
        if option.lower() in cols:return cols[option.lower()]
    raise ValueError(f'Expected field among {options}, available: {list(df.columns)}')

def scenario_manifest(date):
    sys.path.insert(0,str(ROOT/'DSM2'/'Model'))
    from scenario_discovery import load_scenarios
    raw=load_scenarios(date)
    mapping={}
    for key,info in raw.items():
        candidates=[str(key).strip().upper()]
        m=re.search(r'(?:^|[-_])\d+([A-Z])$',candidates[0])
        if m:candidates.append(m.group(1))
        for name in ('letter','scenario','scenario_id','suffix','id','name'):
            if name in info:candidates.append(str(info[name]).strip().upper())
        letters={x for x in candidates if re.fullmatch('[A-Z]',x)}
        if len(letters)!=1:raise ValueError(f'Cannot resolve scenario letter for {key}: {info}')
        letter=letters.pop();omri=int(info['omri'])
        if letter in mapping:raise ValueError(f'Duplicate scenario letter {letter}')
        mapping[letter]=omri
    return mapping

def discover_dss(directory,letters,scenarios):
    files=sorted(directory.glob('*.dss'))
    if not files:raise FileNotFoundError(f'No DSS files in {directory}')
    out={}
    for p in files:
        m=re.search(r'-(\d+)([A-Za-z])_PPptm_(\d+)$',p.stem,re.I)
        if not m:continue
        letter=m.group(2).upper();node=int(m.group(3))
        if letter not in letters:raise ValueError(f'{p.name}: scenario letter {letter} missing from manifest')
        omri=letters[letter]
        if omri not in scenarios:continue
        key=(omri,node)
        if key in out:raise ValueError(f'Duplicate DSS node/scenario: {out[key].name} and {p.name}')
        out[key]=p
    missing=scenarios-{k[0] for k in out}
    if missing:raise ValueError(f'No DSS files for emulator scenarios: {sorted(missing)}')
    LOG.info('Matched %d DSS scenario/node files',len(out))
    return out

def read_dss(path):
    from pydsstools.heclib.dss import HecDss
    data={};units={}
    with HecDss.Open(str(path),mode='r') as fid:
        paths=fid.path_dict().get('ts',[])
        for export in ('EXPORT_CVP','EXPORT_SWP'):
            matches=[]
            for name in paths:
                parts=name.strip('/').split('/')
                if len(parts)==6 and parts[1].upper()==export and parts[2].upper()=='FLUX' and parts[4].upper()=='15MIN':
                    matches.append(name)
            if not matches:raise ValueError(f'{path.name}: missing {export} 15MIN FLUX')
            blocks=[];block_units=set()
            for name in sorted(matches):
                ts=fid.read_ts(name)
                values=np.asarray(ts.values,dtype=float).copy()
                values[~np.isfinite(values)|(np.abs(values)>1e30)]=np.nan
                times=pd.to_datetime([t.datetime() for t in ts.times])
                if len(times)!=len(values):raise ValueError(f'Timestamp mismatch: {name}')
                blocks.append(pd.Series(values,index=times))
                block_units.add(str(ts.data_units).strip().upper())
            if len(block_units)!=1:raise ValueError(f'{path.name}: inconsistent {export} units {block_units}')
            units[export]=block_units.pop()
            combined=pd.concat(blocks).sort_index()
            if combined.index.has_duplicates:
                for timestamp,group in combined.groupby(level=0):
                    valid=group.dropna().to_numpy()
                    if len(valid)>1 and not np.allclose(valid,valid[0],rtol=1e-6,atol=1e-6):
                        raise ValueError(f'{path.name}: conflicting {export} at {timestamp}')
                combined=combined.groupby(level=0).first()
            data[export]=combined
    if units['EXPORT_CVP']!=units['EXPORT_SWP'] or units['EXPORT_CVP'] not in ('PERCENT','%'):
        raise ValueError(f'{path.name}: confirm CVP/SWP flux units {units}')
    df=pd.concat(data,axis=1).sort_index()
    df['Combined_Percent']=df[['EXPORT_CVP','EXPORT_SWP']].sum(axis=1,min_count=2)
    return df,units

def day_value(series,start,day):
    target=start+pd.Timedelta(days=day)
    diffs=np.abs((series.index-target).total_seconds())
    if not len(diffs):return np.nan
    i=int(np.argmin(diffs))
    return float(series.iloc[i]) if diffs[i]<=900 and np.isfinite(series.iloc[i]) else np.nan

def day30_projection(series,start):
    points=[(day,day_value(series,start,day)) for day in range(14,22)]
    points=[(x,y) for x,y in points if np.isfinite(y)]
    if len(points)<5:return (np.nan,)*3
    x,y=np.asarray(points,dtype=float).T
    slope,intercept=np.polyfit(x,y,1)
    var=np.sum((y-(slope*x+intercept))**2)/(len(x)-2)
    se=np.sqrt(var*(1+1/len(x)+(30-x.mean())**2/np.sum((x-x.mean())**2)))
    pred=slope*30+intercept
    return tuple(float(np.clip(v,0,100)) for v in (pred,pred-1.96*se,pred+1.96*se))


# BEGIN PTM FIGURE V2

def plot_7day_scatter(detail, out):
    """Readable all-node agreement plot, small multiples, and difference plot."""
    import numpy as np
    import pandas as pd
    import matplotlib.pyplot as plt
    from matplotlib.colors import to_hex
    from matplotlib.lines import Line2D
    from math import ceil
    import plotly.graph_objects as go
    import plotly.express as px
    from plotly.subplots import make_subplots

    d=detail.loc[detail['Model'].eq('PTM Emulator 7-Day Entrainment')].copy()
    d['DSM2_CVP_SWP_Percent']=pd.to_numeric(d['DSM2_CVP_SWP_Percent'],errors='coerce')
    d['Prediction_Final']=pd.to_numeric(d['Prediction_Final'],errors='coerce')
    d['DSM2_Node']=pd.to_numeric(d['DSM2_Node'],errors='coerce')
    d=d.dropna(subset=['DSM2_CVP_SWP_Percent','Prediction_Final','DSM2_Node','OMRI_Scenario'])
    if d.empty:
        print('WARNING: no matched valid day-7 values; skipping new plots')
        return
    d['DSM2_Node']=d['DSM2_Node'].astype(int)
    d['OMRI_Scenario']=d['OMRI_Scenario'].astype(int)
    d['Difference_pp']=d['Prediction_Final']-d['DSM2_CVP_SWP_Percent']
    scenarios=sorted(d.OMRI_Scenario.unique(),reverse=True)
    nodes=sorted(d.DSM2_Node.unique())
    viridis=plt.get_cmap('viridis')
    colors={int(s):to_hex(viridis(np.clip((int(s)+2000)/-4500,0,1))) for s in scenarios}
    d['OMRI_Label']=d.OMRI_Scenario.map(lambda s:f'OMRI {s}')
    d['Node_Label']=d.DSM2_Node.astype(str)
    d['Abs_Difference_pp']=d.Difference_pp.abs()
    # Show a handful of high-error labels only. Everything is hoverable in HTML.
    threshold=10.0
    label_rows=d[d.Abs_Difference_pp>=threshold].sort_values('Abs_Difference_pp',ascending=False).head(12)
    fig,ax=plt.subplots(figsize=(10,9),layout='constrained')
    for scen in scenarios:
        g=d[d.OMRI_Scenario==scen]
        ax.scatter(g.DSM2_CVP_SWP_Percent,g.Prediction_Final,color=colors[int(scen)],
                   s=52,alpha=.78,edgecolor='white',linewidth=.6,label=f'OMRI {scen}',zorder=3)
    ax.plot([0,100],[0,100],'--',color='#777',lw=1.5,label='1:1 agreement')
    ax.set(xlim=(0,100),ylim=(0,100),xlabel='DSM2 PTM day-7 CVP + SWP flux (%)',
           ylabel='PTM emulator 7-day entrainment (%)',
           title='7-day PTM comparison: all matched nodes')
    ax.set_aspect('equal');ax.grid(alpha=.25)
    ax.legend(loc='upper left',fontsize=9)
    fig.savefig(out/'PTM_7day_scatter_all_nodes.png',dpi=200);plt.close(fig)
    # HTML: all nodes visible on hover, no permanent labels.
    h=px.scatter(d,x='DSM2_CVP_SWP_Percent',y='Prediction_Final',color='OMRI_Label',
        color_discrete_map={f'OMRI {s}':c for s,c in colors.items()},
        custom_data=['DSM2_Node','Location','Difference_pp'],
        labels={'DSM2_CVP_SWP_Percent':'DSM2 PTM day-7 CVP + SWP flux (%)',
                'Prediction_Final':'PTM emulator 7-day entrainment (%)','OMRI_Label':'OMRI scenario'},
        title='7-day PTM comparison: all matched nodes')
    h.update_traces(marker=dict(size=10,opacity=.78,line=dict(color='white',width=.6)),
       hovertemplate='Node %{customdata[0]}<br>%{fullData.name}<br>DSM2 %{x:.2f}%<br>Emulator %{y:.2f}%<br>Difference %{customdata[2]:+.2f} pp<br>%{customdata[1]}<extra></extra>')
    h.add_shape(type='line',x0=0,y0=0,x1=100,y1=100,line=dict(color='gray',dash='dash'))
    h.update_xaxes(range=[0,100]);h.update_yaxes(range=[0,100],scaleanchor='x',scaleratio=1)
    h.update_layout(template='plotly_white',height=800)
    h.write_html(str(out/'PTM_7day_scatter_all_nodes.html'),include_plotlyjs=True)

    # One panel per actual matched node. Scenario colors remain consistent.
    ncols=3
    nrows=ceil(len(nodes)/ncols)
    fig,axs=plt.subplots(nrows,ncols,figsize=(15,max(4,3.5*nrows)),squeeze=False,
                         sharex=True,sharey=True,layout='constrained')
    for ax,node in zip(axs.flat,nodes):
        g=d[d.DSM2_Node==node]
        for scen in scenarios:
            v=g[g.OMRI_Scenario==scen]
            if not v.empty:
                ax.scatter(v.DSM2_CVP_SWP_Percent,v.Prediction_Final,color=colors[int(scen)],
                           s=38,edgecolor='white',linewidth=.5)
        ax.plot([0,100],[0,100],ls='--',color='#999',lw=.9)
        ax.set(xlim=(0,100),ylim=(0,100),title=f'Node {node}')
        ax.grid(alpha=.2)
    for ax in list(axs.flat)[len(nodes):]:ax.axis('off')
    fig.supxlabel('DSM2 PTM day-7 flux (%)');fig.supylabel('Emulator 7-day entrainment (%)')
    fig.suptitle('7-day PTM agreement by DSM2 release node',fontsize=15,y=1.015)
    handles=[Line2D([0],[0],marker='o',color='none',markerfacecolor=colors[int(s)],
                    markeredgecolor='white',label=f'OMRI {s}',markersize=8) for s in scenarios]
    fig.legend(handles=handles,loc='lower center',ncol=min(4,len(scenarios)),bbox_to_anchor=(.5,-.015),frameon=False)
    fig.savefig(out/'PTM_7day_by_node_panels.png',dpi=180);plt.close(fig)
    fig=make_subplots(rows=nrows,cols=ncols,subplot_titles=[f'Node {n}' for n in nodes])
    for i,node in enumerate(nodes):
        row=i//ncols+1;col=i%ncols+1
        g=d[d.DSM2_Node==node]
        for scen in scenarios:
            v=g[g.OMRI_Scenario==scen]
            if v.empty:continue
            fig.add_trace(go.Scatter(x=v.DSM2_CVP_SWP_Percent,y=v.Prediction_Final,
                mode='markers',name=f'OMRI {scen}',legendgroup=str(scen),showlegend=(i==0),
                marker=dict(color=colors[int(scen)],size=9),
                text=v.Location,customdata=v[['Difference_pp']].to_numpy(),
                hovertemplate=f'Node {node}, OMRI {scen}<br>DSM2 %{{x:.2f}}%<br>Emulator %{{y:.2f}}%<br>Difference %{{customdata[0]:+.2f}} pp<br>%{{text}}<extra></extra>'),row=row,col=col)
        fig.add_trace(go.Scatter(x=[0,100],y=[0,100],mode='lines',line=dict(color='#aaa',dash='dash'),
                showlegend=False,hoverinfo='skip'),row=row,col=col)
        fig.update_xaxes(range=[0,100],row=row,col=col)
        fig.update_yaxes(range=[0,100],row=row,col=col)
    fig.update_layout(title='7-day PTM agreement by DSM2 release node',height=max(550,nrows*270),
                      template='plotly_white')
    fig.write_html(str(out/'PTM_7day_by_node_panels.html'),include_plotlyjs=True)

    # Difference chart: all matched nodes, all scenarios; positive = emulator higher.
    fig,ax=plt.subplots(figsize=(max(11,len(nodes)*.7),6),layout='constrained')
    x=np.arange(len(nodes));width=.8/max(1,len(scenarios))
    for i,scen in enumerate(scenarios):
        values=d[d.OMRI_Scenario==scen].set_index('DSM2_Node').Difference_pp.reindex(nodes)
        ax.bar(x-.4+width*(i+.5),values,width=width,color=colors[int(scen)],label=f'OMRI {scen}')
    ax.axhline(0,color='#555',lw=1)
    ax.set_xticks(x,[str(n) for n in nodes],rotation=45)
    ax.set(xlabel='DSM2 release node',ylabel='Emulator minus DSM2 (percentage points)',
           title='7-day PTM entrainment differences by node')
    ax.legend(ncol=min(4,len(scenarios)),loc='upper center',bbox_to_anchor=(.5,1.15),frameon=False);ax.grid(axis='y',alpha=.2)
    fig.savefig(out/'PTM_7day_difference_by_node.png',dpi=200);plt.close(fig)
    h=px.bar(d,x='Node_Label',y='Difference_pp',color='OMRI_Label',barmode='group',
        category_orders={'Node_Label':[str(n) for n in nodes]},
        color_discrete_map={f'OMRI {s}':c for s,c in colors.items()},
        hover_data=['Location','DSM2_CVP_SWP_Percent','Prediction_Final'],
        labels={'Node_Label':'DSM2 release node','Difference_pp':'Emulator minus DSM2 (percentage points)'},
        title='7-day PTM entrainment differences by node')
    h.add_hline(y=0,line_color='#555')
    h.update_layout(template='plotly_white',height=650)
    h.write_html(str(out/'PTM_7day_difference_by_node.html'),include_plotlyjs=True)
# END PTM FIGURE V2


def compare_ptm(date,pred,out):
    letters=scenario_manifest(date)
    LOG.info('Model scenario letters: %s',letters)
    scenarios=set(pred.OMRI_Scenario.unique())
    if scenarios-set(letters.values()):raise ValueError(f'Emulator scenarios not in DSM2 manifest: {scenarios-set(letters.values())}')
    files=discover_dss(ROOT/'DSM2'/'Model'/'Output'/date/'PTM'/'pp',letters,scenarios)
    inputs=pd.read_csv(ML/'Output'/date/f'{date}_model_inputs.csv')
    starts=inputs.Window_Start_Date.dropna().unique()
    if len(starts)!=1:raise ValueError('Expected one Window_Start_Date')
    start=pd.Timestamp(starts[0]);rows=[];traces=[]
    for (scen,node),path in sorted(files.items()):
        df,units=read_dss(path)
        if df.index.min()>start+pd.Timedelta(minutes=15) or df.index.max()<start+pd.Timedelta(days=21)-pd.Timedelta(minutes=15):
            raise ValueError(f'{path.name}: does not cover forecast day 0-21 beginning {start}')
        s=df.Combined_Percent;v7=day_value(s,start,7);v21=day_value(s,start,21)
        projection,low,high=day30_projection(s,start)
        if not np.isfinite(v7) or not np.isfinite(v21):LOG.warning('%s: missing day 7 or 21 value',path.name)
        matching=pred[(pred.OMRI_Scenario==scen)&(pred.DSM2_Node==node)]
        for r in matching.itertuples(index=False):
            if r.Model not in ('PTM Emulator 7-Day Entrainment','PTM Emulator 30-Day Entrainment'):continue
            day=7 if '7-Day' in r.Model else 30
            benchmark=v7 if day==7 else v21
            rows.append(dict(OMRI_Scenario=scen,DSM2_Node=node,Location=r.Location,Model=r.Model,
                Prediction_Final=r.Prediction_Final,DSM2_Day=7 if day==7 else 21,
                DSM2_CVP_SWP_Percent=benchmark,Emulator_minus_DSM2_Percentage_Points=r.Prediction_Final-benchmark,
                Unsimulated_Days_to_Emulator=0 if day==7 else 9,
                Exploratory_Day30_Projection=np.nan if day==7 else projection,
                Exploratory_Day30_Low=np.nan if day==7 else low,
                Exploratory_Day30_High=np.nan if day==7 else high,DSS_File=path.name,DSS_Units=units['EXPORT_CVP']))
        t=df.reset_index().rename(columns={'index':'Timestamp'});t.insert(0,'OMRI_Scenario',scen)
        t.insert(1,'DSM2_Node',node);t.insert(2,'DSS_File',path.name);traces.append(t)
    detail=pd.DataFrame(rows)
    if detail.empty:raise ValueError('No matching DSS/emulator node predictions')
    detail.to_csv(out/'ptm_comparison.csv',index=False)
    pd.concat(traces,ignore_index=True).to_csv(out/'dss_export_timeseries.csv',index=False)
    expected=pred[pred.Model.isin(['PTM Emulator 7-Day Entrainment','PTM Emulator 30-Day Entrainment'])]
    keys=set(zip(detail.OMRI_Scenario,detail.DSM2_Node,detail.Model))
    unmatched=expected[[ (r.OMRI_Scenario,r.DSM2_Node,r.Model) not in keys for r in expected.itertuples()]]
    unmatched.to_csv(out/'unmatched_emulator_nodes.csv',index=False)
    LOG.info('PTM comparison rows: %d; unmatched emulator rows: %d',len(detail),len(unmatched))
    plot_7day_scatter(detail,out)
    for scen,group in detail.groupby('OMRI_Scenario'):
        fig,axes=plt.subplots(2,1,figsize=(14,10),layout='constrained')
        for ax,model,day in zip(axes,['PTM Emulator 7-Day Entrainment','PTM Emulator 30-Day Entrainment'],[7,30]):
            d=group[group.Model==model].sort_values('DSM2_Node')
            if d.empty:continue
            x=np.arange(len(d));w=.38
            ax.bar(x-w/2,d.Prediction_Final,width=w,label=f'Emulator day {day}',color='#2474a6')
            ax.bar(x+w/2,d.DSM2_CVP_SWP_Percent,width=w,label=f'DSM2 day {7 if day==7 else 21}',color='#e18b3c')
            ax.set_xticks(x,[str(v) for v in d.DSM2_Node],rotation=65)
            ax.set_ylabel('Percent');ax.set_ylim(bottom=0)
            ax.set_title(f'OMRI {scen}: node-specific comparison'+(' (9-day horizon mismatch)' if day==30 else ''))
            ax.legend()
        fig.savefig(out/f'PTM_nodes_OMRI_{scen}.png',dpi=180);plt.close(fig)
    import plotly.express as px
    long=detail.assign(Node=detail.DSM2_Node.astype(str)).melt(
        id_vars=['OMRI_Scenario','Node','Model','Location'],value_vars=['Prediction_Final','DSM2_CVP_SWP_Percent'],var_name='Source',value_name='Percent')
    px.bar(long,x='Node',y='Percent',color='Source',facet_row='Model',facet_col='OMRI_Scenario',
           barmode='group',hover_data=['Location'],title='PTM emulator vs DSM2 CVP+SWP (day 30 emulator compared to day 21 DSM2)').write_html(
           str(out/'PTM_node_comparison.html'),include_plotlyjs=True)

# ---- Event Horizon path geometry, ported from Shiny server.R ----
def channel_definition():
    text=(EM/'channel_std_delta_grid_NAVD_20121214.txt').read_text(errors='replace').splitlines()
    begin=next(i for i,s in enumerate(text) if s.strip().upper()=='CHANNEL')
    rows=[]
    for line in text[begin+2:]:
        f=line.split()
        if not f or f[0].upper()=='END':break
        if len(f)<6:continue
        try:rows.append((int(f[0]),float(f[1]),int(f[4]),int(f[5])))
        except ValueError:break
    if not rows:raise ValueError('Channel definition file contains no parsed channels')
    return pd.DataFrame(rows,columns=['CHAN_NO','LENGTH_FT','UPNODE','DOWNNODE'])

def parts(geometry):
    if geometry.geom_type=='LineString':return [geometry]
    if geometry.geom_type=='MultiLineString':return list(geometry.geoms)
    raise ValueError(f'Not a channel line: {geometry.geom_type}')

def orient(geometry,point):
    from shapely.geometry import Point,LineString
    remaining=parts(geometry);out=[];cursor=point
    while remaining:
        i=min(range(len(remaining)),key=lambda j:min(cursor.distance(Point(remaining[j].coords[0])),cursor.distance(Point(remaining[j].coords[-1]))))
        g=remaining.pop(i)
        if cursor.distance(Point(g.coords[-1]))<cursor.distance(Point(g.coords[0])):g=LineString(list(g.coords)[::-1])
        out.append(g);cursor=Point(g.coords[-1])
    return out

def build_eh(miles,path_table,definition,nodes,channels):
    import geopandas as gpd
    from shapely.ops import substring
    selected=path_table[(path_table.Start_Node==72)&(path_table.Region.astype(str).str.upper()=='OMR')]
    if selected.empty:raise ValueError('No OMR paths starting at node 72')
    nc=field(nodes,['DSM2_Node','DSM2NODE','NODE','NODE_ID','NODEID','ID'])
    cc=field(channels,['CHAN_NO','CHANO','CHANNEL','CHANNEL_ID','CHANNELID','CHAN','ID'])
    node_map={int(k):g for k,g in zip(pd.to_numeric(nodes[nc],errors='coerce'),nodes.geometry) if pd.notna(k)}
    channel_map=defaultdict(list)
    for k,g in zip(pd.to_numeric(channels[cc],errors='coerce'),channels.geometry):
        if pd.notna(k):channel_map[int(k)].append(g)
    edges={}
    for r in definition.itertuples(index=False):
        edges.setdefault((int(r.UPNODE),int(r.DOWNNODE)),r)
        edges.setdefault((int(r.DOWNNODE),int(r.UPNODE)),r)
    records=[];target=miles*5280
    for r in selected.itertuples(index=False):
        sequence=[int(n) for n in str(r.Path).split('_')]
        cumulative=0
        for order,(a,b) in enumerate(zip(sequence,sequence[1:]),start=1):
            if cumulative>=target:break
            edge=edges.get((a,b))
            if edge is None:
                LOG.warning('EH path missing channel definition %s -> %s',a,b);continue
            length=float(edge.LENGTH_FT)
            if length<=0:continue
            frac=min(1.,(target-cumulative)/length)
            chan=int(edge.CHAN_NO)
            if a not in node_map or chan not in channel_map:
                LOG.warning('EH missing node/channel geometry: %s / %s',a,chan)
                cumulative+=length;continue
            last_record=None
            for geom in channel_map[chan]:
                ordered=orient(geom,node_map[a]);remaining=frac*sum(p.length for p in ordered)
                for segment in ordered:
                    keep=min(segment.length,remaining)
                    if keep>0:
                        records.append({'CHAN_NO':chan,'Path_Order':float(order),'Visual_Only':False,
                                        'Endpoint':False,'geometry':substring(segment,0,keep)})
                        last_record=records[-1]
                    remaining-=keep
                    if remaining<=0:break
            # Mark the actual terminal point on this path when it reaches the distance.
            if frac<1 and last_record is not None:last_record['Endpoint']=True
            # Shiny's special visual bridge, excluded from distance accumulation.
            if (a,b)==(121,123) and 144 in channel_map:
                for geom in channel_map[144]:
                    for piece in parts(geom):
                        records.append({'CHAN_NO':144,'Path_Order':order-.1,'Visual_Only':True,'Endpoint':False,'geometry':piece})
            cumulative+=length
        # Exact channel boundary also counts as a terminal point.
        if cumulative>=target and last_record is not None:last_record['Endpoint']=True
    if not records:raise ValueError(f'No Event Horizon geometry for {miles} miles')
    return gpd.GeoDataFrame(records,crs=channels.crs).to_crs(4326)

def endpoint_points(reach):
    """Exact tips from the last clipped channel on each Shiny OMR path."""
    from shapely.geometry import Point
    ends=reach[reach.Endpoint & ~reach.Visual_Only]
    points=[Point(list(g.coords)[-1]) for geom in ends.geometry for g in parts(geom)]
    unique=[]
    for p in points:
        if all(p.distance(q)>0.0002 for q in unique):unique.append(p)
    return unique

def plot_spatial(date,pred,out):
    import geopandas as gpd
    import folium
    from shapely.geometry import Point
    eh=pred[pred.Model=='Event Horizon'].copy()
    if eh.empty:LOG.warning('No Event Horizon predictions, skipping map');return
    path_table=pd.read_csv(EM/'Region_Location_Node_Path.csv');path_table.columns=path_table.columns.str.strip()
    definition=channel_definition()
    nodes=gpd.read_file(SHAPES/'i12_DSM2_Grid_V2025-05-28_Hist_nodes.shp').to_crs(26910)
    channels=gpd.read_file(SHAPES/'i12_DSM2_Grid_V2025-05-28_Hist_channels_centerlines.shp').to_crs(26910)
    zoi_path=ROOT/'DSM2'/'ZOI'/date/'0.75Contour_week1_shapefile'/'0.75Contour_week1.shp'
    zoi=gpd.read_file(zoi_path).to_crs(4326)
    zoi_col=field(zoi,['OMR_flow','OMRI_Scenario'])
    zoi['_omri']=pd.to_numeric(zoi[zoi_col],errors='coerce')
    scenarios=sorted(set(int(x) for x in eh.OMRI_Scenario),reverse=True)
    cmap=plt.get_cmap('viridis')
    colors={s:cmap(np.clip((s+2000)/(-4500),0,1)) for s in scenarios}
    from matplotlib.colors import to_hex
    reaches={}
    for r in eh.itertuples(index=False):
        scen=int(r.OMRI_Scenario)
        g=build_eh(float(r.Prediction_Final),path_table,definition,nodes,channels)
        g['OMRI_Scenario']=scen;g['Event_Horizon_Miles']=float(r.Prediction_Final)
        reaches[scen]=g
    gpd.GeoDataFrame(pd.concat(list(reaches.values()),ignore_index=True),crs=4326).to_file(out/'event_horizon_reaches.geojson',driver='GeoJSON')
    # ZOI original-style static map, with a separate red EH overlay and tip symbols.
    fig,ax=plt.subplots(figsize=(11,11))
    fig.subplots_adjust(top=.79,bottom=.12)
    channels.to_crs(4326).plot(ax=ax,color='#c2c2c2',linewidth=.45,zorder=1)
    handles=[]
    for i,scen in enumerate(scenarios):
        subset=zoi[zoi._omri==scen]
        if not subset.empty:
            subset.plot(ax=ax,color=colors[scen],linewidth=2.8,linestyle=ZOI_STYLES[i%len(ZOI_STYLES)],zorder=3)
        handles.append(Line2D([0],[0],color=colors[scen],lw=3,ls=ZOI_STYLES[i%len(ZOI_STYLES)],label=str(scen)))
    # Longest first, shortest last: smaller scenarios are never hidden underneath.
    for i,scen in sorted(enumerate(scenarios),key=lambda item:float(eh.loc[eh.OMRI_Scenario==item[1],'Prediction_Final'].iloc[0]),reverse=True):
        reach=reaches[scen]
        reach.plot(ax=ax,color=EH_COLOR,linewidth=1.8,linestyle=EH_STYLES[i%len(EH_STYLES)],zorder=6+i)
        # Mark exact distance endpoints on every path, not the northernmost point.
        for tip in endpoint_points(reach):
            x,y=tip.x,tip.y
            ax.scatter([x],[y],marker=EH_MARKERS[i%len(EH_MARKERS)],s=68,
                       facecolor='white',edgecolor=EH_COLOR,linewidth=1.8,zorder=20+i)
            ax.annotate(str(scen),(x,y),xytext=(5,5),textcoords='offset points',
                        fontsize=8,color=EH_COLOR,fontweight='bold',zorder=25+i)
    # Original ZOI geographic framing and legend treatment.
    ax.set_xlim(-121.78,-121.25);ax.set_ylim(37.71,38.10)
    ax.set_aspect(1/np.cos(np.deg2rad(37.9)))
    ax.xaxis.set_major_formatter(FuncFormatter(lambda x,pos:f'{abs(x):.2f}°W'))
    ax.yaxis.set_major_formatter(FuncFormatter(lambda y,pos:f'{y:.2f}°N'))
    plt.setp(ax.get_xticklabels(),rotation=45,ha='right')
    ax.annotate('N',xy=(.91,.96),xycoords='axes fraction',ha='center',fontsize=13,fontweight='bold')
    ax.annotate('',xy=(.91,.955),xytext=(.91,.88),xycoords='axes fraction',arrowprops={'arrowstyle':'-|>','lw':1.8,'color':'black'})
    # A real 10-km scale bar, calculated in WGS84 at the map's southern latitude.
    from pyproj import Geod
    lon0,lat0=-121.75,37.735
    lon1,_,_=Geod(ellps='WGS84').fwd(lon0,lat0,90,10000)
    ax.plot([lon0,lon1],[lat0,lat0],color='black',lw=4,zorder=10)
    ax.text((lon0+lon1)/2,lat0-.009,'10 km',ha='center',fontsize=9)
    fig.legend(handles=handles,title='OMR Flow (cfs) | ZOI 0.75',loc='upper center',
               bbox_to_anchor=(.57,.90),ncol=min(4,len(handles)),frameon=False,fontsize=10)
    eh_handles=[]
    for i,scen in enumerate(scenarios):
        miles=float(eh.loc[eh.OMRI_Scenario==scen,'Prediction_Final'].iloc[0])
        eh_handles.append(Line2D([0],[0],color=EH_COLOR,lw=2,ls=EH_STYLES[i%len(EH_STYLES)],
            marker=EH_MARKERS[i%len(EH_MARKERS)],markerfacecolor='white',markeredgecolor=EH_COLOR,
            label=f'{scen}: {miles:.1f} mi'))
    fig.legend(handles=eh_handles,title='Event Horizon (river miles)',loc='upper center',
               bbox_to_anchor=(.57,.855),ncol=min(4,len(eh_handles)),frameon=False,fontsize=9)
    # Source metadata from the existing ZOI shapefile; do not invent flow conditions.
    meta=zoi.iloc[0]
    def get_meta(*names):
        for name in names:
            if name in zoi.columns and pd.notna(meta[name]):return str(meta[name])
        return None
    dates=get_meta('Week_dates','Week_dates_','Week_date')
    sac=get_meta('SacFlow_cfs','SacFlow_cf')
    sj=get_meta('SanJoaquinFlow_cfs','SanJoaqui','SanJoan_Fl')
    inflow=get_meta('InflowBin','InflowBin_')
    week_text=dates if dates and dates.lower().startswith('week') else ('Week 1'+(f' ({dates})' if dates else ''))
    title=['0.75 Contour + Event Horizon',week_text]
    if sac:title.append(f'Sacramento Flow = {sac} cfs')
    if sj:title.append(f'San Joaquin Flow = {sj} cfs')
    if inflow:title.append(f'Inflow bin = {inflow}')
    fig.text(.12,.97,'\n'.join(title),ha='left',va='top',fontsize=11)
    ax.set_xlabel('');ax.set_ylabel('')
    fig.savefig(out/'ZOI_EH_week1_combined.png',dpi=250,bbox_inches='tight');plt.close(fig)
    # Interactive map: independent layers for ZOI and EH, one scenario at a time.
    m=folium.Map(location=[37.94,-121.53],zoom_start=10,tiles='OpenStreetMap')
    for i,scen in enumerate(scenarios):
        subset=zoi[zoi._omri==scen]
        if not subset.empty:
            folium.GeoJson(subset.__geo_interface__,name=f'ZOI {scen}',
                style_function=lambda f,c=to_hex(colors[scen]):{'color':c,'weight':4}).add_to(m)
        group=folium.FeatureGroup(name=f'Event Horizon {scen}',show=True)
        folium.GeoJson(reaches[scen].__geo_interface__,
            style_function=lambda f,idx=i:{'color':EH_COLOR,'weight':3,'opacity':.9,
                'dashArray':['','9 5','3 5','9 3 2 3'][idx%4]},
            tooltip=f'Event Horizon {scen}: {float(eh.loc[eh.OMRI_Scenario==scen,"Prediction_Final"].iloc[0]):.1f} river miles').add_to(group)
        for tip in endpoint_points(reaches[scen]):
            folium.Marker([tip.y,tip.x],tooltip=f'Event Horizon {scen} endpoint',
                icon=folium.DivIcon(html=f'<div style="background:white;color:{EH_COLOR};border:2px solid {EH_COLOR};border-radius:50%;padding:2px;font-weight:bold;white-space:nowrap">{scen}</div>')).add_to(group)
        group.add_to(m)
    folium.LayerControl(collapsed=False).add_to(m)
    m.save(str(out/'ZOI_EH_week1_combined.html'))
    LOG.info('Saved spatial PNG, HTML, and Event Horizon GeoJSON')

def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('date',help='YYYYMMDD run identifier')
    mode=ap.add_mutually_exclusive_group()
    mode.add_argument('--spatial-only',action='store_true')
    mode.add_argument('--ptm-only',action='store_true')
    a=ap.parse_args()
    if not re.fullmatch(r'\d{8}',a.date):ap.error('Date must be YYYYMMDD')
    logging.basicConfig(level=logging.INFO,format='%(levelname)s: %(message)s')
    pred=pd.read_csv(ML/'Output'/a.date/f'{a.date}_ALL_predictions.csv')
    pred['OMRI_Scenario']=pd.to_numeric(pred.OMRI_Scenario).astype(int)
    pred['DSM2_Node']=pd.to_numeric(pred.DSM2_Node,errors='coerce').astype('Int64')
    out=ML/'Output'/a.date/'DSM2_Comparison';out.mkdir(parents=True,exist_ok=True)
    LOG.info('Emulator scenarios: %s',sorted(pred.OMRI_Scenario.unique()))
    if not a.spatial_only:compare_ptm(a.date,pred,out)
    if not a.ptm_only:plot_spatial(a.date,pred,out)
    LOG.info('Completed: %s',out)

if __name__=='__main__':main()
