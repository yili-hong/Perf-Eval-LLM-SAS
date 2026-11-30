#!/usr/bin/env python
# coding: utf-8


# Make Figures 5 and 6 from the files written by 1-Data_plots.r.

from pathlib import Path

import pandas as pd
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

SCRIPT_DIR = Path(__file__).resolve().parent
# OUTPUT_DIR = SCRIPT_DIR.parents[1] / "tex" / "figures"
OUTPUT_DIR = Path.cwd()
OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

df = pd.read_csv(SCRIPT_DIR / "ind_mean.csv")
df.set_index("Model", inplace=True)
print(df.head())
print(df.shape)


print('matplotlib: {}'.format(matplotlib.__version__))


df1 = pd.read_csv(SCRIPT_DIR / "ind_sd.csv")
df1.set_index("Model", inplace=True)
print(df1.head())
print(df1.shape)



df.columns.tolist()


QUESTION_GROUPS = {
    **{f"Q{i}": "Q1-Q5" for i in range(1, 6)},
    **{f"Q{i}": "Q6-Q7" for i in range(6, 8)},
    **{f"Q{i}": "Q8-Q10" for i in range(8, 11)},
}


GROUP_COLORS = {
    "Q1-Q5": "#008080",   # 
    "Q6-Q7": "#2600C1",  # 
    "Q8-Q10": "#A500C1",   # 
}

GROUP_CODES = {"Q1-Q5": "Group 1", "Q6-Q7": "Group 2", "Q8-Q10": "Group 3"}
GROUP_MARKERS = {"Q1-Q5": "*", "Q6-Q7": "^", "Q8-Q10": "h"}
GROUP_FONTS = {"Q1-Q5": "Times New Roman", "Q6-Q7": "Arial", "Q8-Q10": "Georgia"}
GROUP_LABELS = {
    "Q1-Q5": "Group 1: Code Quality",
    "Q6-Q7": "Group 2: Code Executability",
    "Q8-Q10": "Group 3: Output Quality",
}


def radar_plot(df_pd, save_path):
    categories = df_pd.columns.tolist()
    num_vars = len(categories)
    angles = np.linspace(0, 2 * np.pi, num_vars, endpoint=False)
    angles = np.concatenate((angles, [angles[0]]))  # Close the circle.
    marker_styles = ['o', 's', 'D', '^', 'P']
    fig, ax = plt.subplots(figsize=(7, 7), subplot_kw=dict(polar=True))
    ax.set_theta_offset(np.pi / 2)
    ax.set_theta_direction(-1)
    model_colors = ["#4c78a8", "#f58518", "#54a24b"]
    for i, (model_name, row) in enumerate(df_pd.iterrows()):
        values = row.values
        values = np.concatenate((values, [values[0]]))  
        ax.plot(angles, values, color=model_colors[i], linewidth=2,
                marker=marker_styles[i % len(marker_styles)], markersize=6)
        ax.fill(angles, values, color=model_colors[i], alpha=0.15)
    
    ax.set_xticks(angles[:-1])
    ax.set_xticklabels(categories, fontsize=18, fontname='Times New Roman')

    for label, category, i in zip(ax.get_xticklabels(), categories, range(len(angles))):
        angle_rad=angles[i]
        
        if angle_rad==0.0:
            ha='center'
            va="bottom"
            angle_text=90
        elif 0.0<angle_rad <= np.pi/2:
            ha= 'left'
            va= "bottom"
            angle_text=angle_rad*(-180/np.pi)+90
        elif np.pi/2 < angle_rad < np.pi:
            ha= 'left'
            va= "top"
            angle_text=angle_rad*(-180/np.pi)+90
        elif angle_rad == np.pi:
            ha= 'center'
            va= "top"
            angle_text=90            
        elif np.pi < angle_rad <= (3*np.pi/2):
            ha= 'right'
            va= "top"  
            angle_text=angle_rad*(-180/np.pi)-90
        else:
            ha= 'right'
            va= "bottom"
            angle_text=angle_rad*(-180/np.pi)-90
        group = QUESTION_GROUPS[category.split(':', 1)[0]]
        label.set_fontname(GROUP_FONTS[group])
        label.set_color(GROUP_COLORS[group])
        label.set_verticalalignment(va)
        label.set_horizontalalignment(ha)
        label.set_rotation(angle_text)    
    
    max_val = df_pd.max().max()
    ax.set_ylim(0, max_val * 1.2)  
    model_handles = [
        plt.scatter([], [], marker=marker_styles[i % len(marker_styles)],
                    color=model_colors[i], s=80, label=model_name)
        for i, model_name in enumerate(df_pd.index)
    ]
    fig.subplots_adjust(top=0.82, bottom=0.18)
    fig.legend(handles=model_handles, loc='upper center',
               bbox_to_anchor=(0.5, 0.98), ncol=3,
               prop={'family': 'Arial', 'size': 18}, frameon=False)
    group_handles = [
        plt.Line2D([], [], linestyle='None', marker=GROUP_MARKERS[group],
                   color=color, markersize=10, markeredgewidth=1.2, label=GROUP_LABELS[group])
        for group, color in GROUP_COLORS.items()
    ]
    group_legend = fig.legend(handles=group_handles, loc='lower center',
               bbox_to_anchor=(0.5, 0.02), ncol=3,
               prop={'family': 'Times New Roman', 'size': 18},
               columnspacing=1, handlelength=1, handletextpad=0.5, frameon=False)
    for text, group in zip(group_legend.get_texts(), GROUP_COLORS):
        text.set_color(GROUP_COLORS[group])
        text.set_fontname(GROUP_FONTS[group])
    # Add each group's marker beside its question label.
    fig.canvas.draw()
    renderer = fig.canvas.get_renderer()
    for label, category in zip(ax.get_xticklabels(), categories):
        group = QUESTION_GROUPS[category.split(':', 1)[0]]
        bounds = label.get_window_extent(renderer)
        x, y = fig.transFigure.inverted().transform(
            (bounds.x0 - 9 * fig.dpi / 72, (bounds.y0 + bounds.y1) / 2))
        fig.add_artist(plt.Line2D([x], [y], transform=fig.transFigure,
            marker=GROUP_MARKERS[group], color=GROUP_COLORS[group],
            markersize=10, markeredgewidth=1.2, linestyle='None', clip_on=False))
    plt.savefig(save_path, bbox_inches='tight')
    plt.close(fig)
    return df_pd


# Figure 5: mean criterion scores.


radar_plot(df_pd=df, save_path=OUTPUT_DIR / "mean_radar_ind.pdf")


# Figure 6: SDs of criterion scores.


radar_plot(df_pd=df1, save_path=OUTPUT_DIR / "sd_radar_ind.pdf")





