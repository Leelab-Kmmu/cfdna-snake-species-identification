from __future__ import annotations
import os
import sys
import json
import random
import warnings
from io import StringIO
from pathlib import Path
from collections import Counter

warnings.filterwarnings("ignore")

# ===================== 0. 环境/随机种子 =====================
BASELINE_VERSIONS = {
    "python": "3.13.15",
    "pandas": "2.3.2",
    "scikit-learn": "1.10.0",
    "torch": "2.16.0+cpu",
    "numpy": "2.5.5",
    "scipy": "1.18.1",
    "openpyxl": "3.1.5",
    "shap": "0..1",
    "matplotlib": "3.11.2",
    "seaborn": "0.13.2",
}

SEED = 42
DATA_DIR = Path(r"C:\Users\gxy_2\Desktop\shuju")
# 新目录，避免覆盖旧结果
OUTPUT_DIR = DATA_DIR / "未知样本统一预测"
OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

CFG = {
    "known_classes": ["健康人", "烙铁头", "银环蛇", "五步蛇", "眼镜蛇"],
    "target_snake_classes": ["五步蛇", "眼镜蛇", "烙铁头", "银环蛇"],
    # 论文主图统一只展示三种主要蛇种；银环蛇仍参与训练、预测和结果表，但不进入论文主图展示
    "paper_main_snake_classes": ["五步蛇", "眼镜蛇", "烙铁头"],
    "paper_display_classes_with_healthy": ["健康人", "五步蛇", "眼镜蛇", "烙铁头"],

    "outer_test_size": 0.30,
    "cv_splits": 5,
    "cv_repeats": 10,

    "min_expr": 0.1,
    "min_sample_ratio": 0.20,
    "variance_threshold": 0.001,
    "disc_keep_ratio": 0.05,
    "min_disc_features": 1000,
    "pca_n_components": 0.85,

    "novelty_percentile": 95,

    "shap_top_n": 50,
    "shap_nsamples": 100,
    "shap_background_max": 50,

    "paper_heatmap_top_n": 50,
    "paper_shap_show_n": 50,
    "paper_freq_show_n": 50,

    "mlp_hidden_layer_sizes": (128, 64),
    "mlp_activation": "relu",
    "mlp_solver": "adam",
    "mlp_alpha": 0.005,
    "mlp_batch_size": 32,
    "mlp_learning_rate_init": 0.001,
    "mlp_max_iter": 800,
    "mlp_early_stopping": True,
    "mlp_validation_fraction": 0.15,
    "mlp_tol": 1e-4,
    "mlp_n_iter_no_change": 15,

    # ===================== PyTorch MLP + 类别权重配置 =====================
    "model_backend": "pytorch_weighted_mlp",
    "torch_epochs": 800,
    "torch_batch_size": 32,
    "torch_lr": 0.001,
    "torch_weight_decay": 0.004,
    "torch_dropout": 0.10,
    "torch_early_stopping": True,
    "torch_patience": 80,
    "torch_min_delta": 1e-5,
    "torch_restore_best": True,
    "torch_use_class_weight": True,
    "class_weight_gamma": 1.0,
    "class_weight_cap": 15.0,
    "torch_device": "auto",
    "torch_print_epochs": [1, 20, 50, 100, 200, 400, 800],

    # ===================== 新增：OOF校准 OVR阈值四指标配置 =====================
    # 重要：阈值只用于 OOF/Test 的四指标图和四指标表。
    # 不改模型训练、不改ROC/AUC、不改未知样本预测、不改SHAP。
    "use_oof_ovr_threshold_metrics": True,
    "ovr_threshold_min_specificity": {
        "五步蛇": 0.80,
        "眼镜蛇": 0.80,
        "烙铁头": 0.85,
    },
    "ovr_threshold_selection": "max_sensitivity_under_min_specificity_then_ppv_then_youden",
}
# ===================== 出图尺寸集中控制（单位：英寸） =====================
# 所有图的出图尺寸都集中在这里，改下面的数值即可调整对应图的大小；函数内部不需要再单独改 figsize。
#
# ===== v11 排版规范（按用户要求） =====
# A4 纵向：宽 8.27 in，高 11.69 in
# Paper_Figure_1：每张小图占 1/3 A4 宽 x 1/3 A4 高（约 1/9 A4），3 行 x 3 列；
# Paper_Figure_2：A、B 各占 1/2 A4 宽 x 1/2 A4 高（约 1/4 A4）；
#                 C 混淆矩阵占 1/2 A4 宽 x 1/4 A4 高（约 1/8 A4）；
# 每个格子的“边距垫区”专门用来放坐标轴标题/刻度/图注，保证文字不被裁切、不与图重叠。
A4_WIDTH_IN = 8.27
A4_HEIGHT_IN = 11.69

FIG_SIZES = {
    "roc_standalone": (9.0, 6.0),                                 # 单独导出的 ROC 图（Figure_1A_Train_OOF_ROC / Figure_2A_Test_ROC）
    "metrics_panel_standalone": (13.0, 9.0),                      # 单独导出的四指标面板（Figure_1B / Figure_2B 及其 argmax 参考版）
    "figure1_fullpage": (A4_WIDTH_IN, A4_HEIGHT_IN),              # Paper_Figure_1 整页（A4 纵向）
    "figure2_fullpage": (A4_WIDTH_IN, A4_HEIGHT_IN),              # Paper_Figure_2 整页（A4 纵向）
    "figure2_c_standalone": (A4_WIDTH_IN / 2.0, A4_HEIGHT_IN / 4.0),   # Figure 2C 混淆矩阵单独导出（1/2 A4 宽 x 1/4 A4 高）
    "figure2_train_metrics_standalone": (4.10, 3.20),             # Train/Val OOF 四指标单独导出（不进整页 Figure 2）
    "figure2_test_metrics_standalone": (4.10, 3.20),              # Independent Test 四指标单独导出（不进整页 Figure 2）
    "figure2_a_standalone": (A4_WIDTH_IN / 2.0, A4_HEIGHT_IN / 2.0),   # Figure 2A SHAP 条形图单独导出（1/2 A4 宽 x 1/2 A4 高）
    "figure2_b_standalone": (A4_WIDTH_IN / 2.0, A4_HEIGHT_IN / 2.0),   # Figure 2B Top50 基因热图单独导出（1/2 A4 宽 x 1/2 A4 高）
    # Paper_Figure_1 每张小图的目标格子尺寸（1/3 A4 宽 x 1/3 A4 高）
    "figure1_panel_cell": (A4_WIDTH_IN / 3.0, A4_HEIGHT_IN / 3.0),
}


ACTUAL_SAMPLE_PATIENT_MAP_TSV = """
样本名称	病人名称	原始分类
Lib-100	蒋海亚	未知
Lib-117	未知	未知
Lib-119	未知	未知
Lib-120	未知	未知
Lib-134	未知	未知
Lib-164	秦桂英	未知
Lib-167	邓启聪	未知
Lib-172	曾士明	未知
Lib2-SD	蒋海亚	未知
Lib23-SD	戴邦振	未知
Lib32-SD	未知	未知
Lib37-SD	陈长发	未知
Lib38-SD	吴子良	未知
Lib39-SD	黄继明	未知
Lib41-SD	邓舒洋	未知
Lib5-SD	未知	未知
shedu100	廖丽杰	未知
shedu103	彭世真	未知
shedu104	陈元正	未知
shedu15	秦桂英	未知
shedu19	曾士明	未知
shedu2	蒋海亚	未知
shedu23	戴邦振	未知
shedu28	曹兰芳	未知
shedu32	未知	未知
shedu33	何素琴	未知
shedu37	陈长发	未知
shedu38	吴子良	未知
shedu39	黄继明	未知
shedu41	邓舒洋	未知
shedu42	莫升龙	未知
shedu44	唐诗淼	未知
shedu45	蒋天生	未知
shedu47	全明武	未知
shedu48	韦建松	未知
shedu49	俸蜜	未知
shedu5	未知	未知
shedu50	阳义芳	未知
shedu51	刘四清	未知
shedu53	王松	未知
shedu54	天名	未知
shedu55	苏庆灵	未知
shedu56	李青海	未知
shedu58	罗梅英	未知
shedu59	石海平	未知
shedu60	赵细川	未知
shedu62	未知	未知
shedu63	江苑婷	未知
shedu64	李二养	未知
shedu66	马云玉	未知
shedu67	莫小文	未知
shedu69	刘明军	未知
shedu71	阳学壮	未知
shedu72	黎运凤	未知
shedu74	汤兆珍	未知
shedu78	胡冬孙	未知
shedu79	张经红	未知
shedu8	邓启聪	未知
shedu85	周文丽	未知
shedu86	韦贱生	未知
shedu88	阳小英	未知
shedu90	何丁凤	未知
shedu91	梁凤珍	未知
shedu92	邓小菊	未知
shedu95	唐贷地	未知
shedu98	崔业刚	未知
shedu99	杜山林	未知
"""

# ===================== 未知病人分组映射 =====================
# key = standardize_sample_name() 标准化后的样本名
# value = 未知病人内部统一ID；同一ID的样本会被当作同一病人合并预测
UNKNOWN_PATIENT_GROUP_MAP = {
    "lib117": "未知病人1", "lib119": "未知病人1", "shedu6": "未知病人1",
    "lib5":   "未知病人2", "shedu5": "未知病人2",
    "lib32":  "未知病人3", "shedu32": "未知病人3",
    "shedu62": "未知病人4",
    "lib120":  "未知病人5",
    "lib134":  "未知病人6",
}


os.environ["PYTHONHASHSEED"] = str(SEED)
os.environ["OMP_NUM_THREADS"] = "1"
os.environ["OPENBLAS_NUM_THREADS"] = "1"
os.environ["MKL_NUM_THREADS"] = "1"

def set_all_seeds(seed=42):
    random.seed(seed)
    os.environ["PYTHONHASHSEED"] = str(seed)
    try:
        import numpy as np
        np.random.seed(seed)
    except Exception:
        pass

set_all_seeds(SEED)

# ===================== 1. 导入库 =====================
import numpy as np
import pandas as pd

import matplotlib
matplotlib.use("Agg")
# ===== AI/Illustrator友好导出：PDF内嵌TrueType字体，SVG保留文字对象 =====
matplotlib.rcParams["pdf.fonttype"] = 42
matplotlib.rcParams["ps.fonttype"] = 42
matplotlib.rcParams["svg.fonttype"] = "none"
matplotlib.rcParams["font.family"] = "sans-serif"
matplotlib.rcParams["font.sans-serif"] = ["Arial", "Microsoft YaHei", "SimHei", "DejaVu Sans"]
matplotlib.rcParams["axes.unicode_minus"] = False
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
import seaborn as sns
from matplotlib.gridspec import GridSpec, GridSpecFromSubplotSpec

from sklearn.model_selection import train_test_split, StratifiedKFold
from sklearn.preprocessing import LabelEncoder, StandardScaler
from sklearn.feature_selection import VarianceThreshold
from sklearn.decomposition import PCA
from sklearn.metrics import (
    accuracy_score,
    f1_score,
    roc_auc_score,
    roc_curve,
    auc,
    confusion_matrix,
    classification_report,
)
from scipy.spatial.distance import cdist

import shap

# ===================== PyTorch：用于类别加权 MLP =====================
try:
    import torch
    import torch.nn as nn
    import torch.nn.functional as F
    from torch.utils.data import TensorDataset, DataLoader
    HAS_TORCH = True
    TORCH_IMPORT_ERROR = None
except Exception as _torch_e:
    HAS_TORCH = False
    TORCH_IMPORT_ERROR = _torch_e


UNKNOWN_LABELS = {
    "", "未知", "未分类", "未标注", "待分类", "待定", "待测", "待判断",
    "unknown", "unk", "na", "nan", "none", "null", "?"
}

UNKNOWN_PATIENT_TOKENS = {
    "", "未知", "unknown", "unk", "na", "nan", "none", "null", "?"
}

CLASS_DISPLAY_NAME_MAP = {
    "五步蛇": "Deinagkistrodon acutus",
    "烙铁头": "Protobothrops mucrosquamatus",
    "眼镜蛇": "Naja atra",
    "银环蛇": "Bungarus multicinctus",
    "健康人": "Healthy",
    "未知": "Unknown",
}

# 绘图专用显示名：仅蛇种拉丁名斜体；Healthy / Unknown 不斜体
# 注意：这里用 Matplotlib mathtext 语法，空格需要写成 \ 。
CLASS_DISPLAY_NAME_PLOT_MAP = {
    "五步蛇": r"$\it{Deinagkistrodon\ acutus}$",
    "烙铁头": r"$\it{Protobothrops\ mucrosquamatus}$",
    "眼镜蛇": r"$\it{Naja\ atra}$",
    "银环蛇": r"$\it{Bungarus\ multicinctus}$",
    "健康人": "Healthy",
    "未知": "Unknown",
}

CLASS_COLOR_MAP = {
    "健康人": "#9E9E9E",
    "五步蛇": "#F39C12",
    "眼镜蛇": "#2CA02C",
    "烙铁头": "#1F77B4",
    "银环蛇": "#D62728",
    "未知": "#9467BD",
}

DEFAULT_CLASS_COLORS = [
    "#F39C12", "#2CA02C", "#1F77B4", "#D62728", "#9E9E9E", "#9467BD"
]

def get_display_name(class_name: str) -> str:
    return CLASS_DISPLAY_NAME_MAP.get(class_name, str(class_name))

def get_display_name_for_plot(class_name: str) -> str:
    """绘图专用显示名：蛇种拉丁名斜体，Healthy/Unknown保持正体。"""
    return CLASS_DISPLAY_NAME_PLOT_MAP.get(class_name, get_display_name(class_name))

def get_class_color(class_name: str) -> str:
    return CLASS_COLOR_MAP.get(class_name, DEFAULT_CLASS_COLORS[abs(hash(str(class_name))) % len(DEFAULT_CLASS_COLORS)])

def build_class_legend_handles(class_names, marker="o", markersize=8):
    handles = []
    seen = set()
    for cls in class_names:
        if cls in seen:
            continue
        seen.add(cls)
        handles.append(
            Line2D(
                [0], [0],
                marker=marker,
                color=get_class_color(cls),
                label=get_display_name_for_plot(cls),
                linestyle="",
                markersize=markersize,
            )
        )
    return handles

# ===================== 2. 基础工具 =====================
def section(title: str):
    print("\n" + "=" * 96)
    print(title)
    print("=" * 96)

def save_csv(df: pd.DataFrame, path: Path):
    df.to_csv(path, index=False, encoding="utf-8-sig")
    print(f"已保存: {path}")

def save_json(obj: dict, path: Path):
    with open(path, "w", encoding="utf-8") as f:
        json.dump(obj, f, ensure_ascii=False, indent=2)
    print(f"已保存: {path}")

def read_csv_robust(path: Path, **kwargs) -> pd.DataFrame:
    last_err = None
    for enc in ["utf-8", "utf-8-sig", "gbk", "gb18030"]:
        try:
            return pd.read_csv(path, encoding=enc, **kwargs)
        except Exception as e:
            last_err = e
    raise last_err

def standardize_sample_name(sample_name):
    if pd.isna(sample_name):
        return ""
    sample_name = str(sample_name).strip()
    sample_name = sample_name.replace("\\", "/").split("/")[-1]
    for suffix in [
        ".bam", ".fastq", ".fq", ".csv", ".txt",
        "_filtered", "_2k", "_1k", "-SD", "_SD",
        "_1", "_2", "-rep", ".1", ".2", "-v1", "-v2"
    ]:
        sample_name = sample_name.replace(suffix, "")
    sample_name = sample_name.replace("_", "").replace("-", "")
    sample_name = sample_name.replace(" ", "").replace("\t", "")
    sample_name = sample_name.lower()
    return sample_name

def clean_label(x):
    if pd.isna(x):
        return "未知"
    s = str(x).strip()
    if s in UNKNOWN_LABELS or s.lower() in UNKNOWN_LABELS:
        return "未知"
    return s

def infer_sample_col(df: pd.DataFrame):
    for c in ["样本", "sample", "Sample", "样本名", "样本名称", "编号", "ID", "id"]:
        if c in df.columns:
            return c
    return df.columns[0]

def infer_label_col(df: pd.DataFrame):
    for c in ["分类", "label", "Label", "类别", "分组", "group", "Group"]:
        if c in df.columns:
            return c
    return df.columns[1]

def infer_patient_col(df: pd.DataFrame):
    for c in ["病人", "患者", "病人名", "patient", "Patient", "姓名"]:
        if c in df.columns:
            return c
    return None

def add_panel_label(ax, label):
    ax.text(-0.08, 1.05, label, transform=ax.transAxes,
            fontsize=14, fontweight="bold", va="top", ha="right")


# ===================== 2B. 论文组图比例控制 =====================
def set_compact_box_aspect(ax, box_aspect=0.82):
    """
    控制单张子图绘图区的高宽比，避免 A4 纵向页面把子图纵向拉长。

    参数：
    box_aspect = 绘图区高度 / 绘图区宽度

    例如：
    0.82 表示绘图区高度约为宽度的 82%。
    """
    try:
        ax.set_box_aspect(float(box_aspect))
    except Exception:
        pass


# ===================== 2C. A4 精确格子排版辅助（v11 新增） =====================
def _norm_rect(figsize_in, x0_in, y0_in, w_in, h_in):
    """把 (x0, y0, w, h) 的英寸矩形转成 fig.add_axes 需要的 0-1 比例矩形。"""
    fig_w_in, fig_h_in = figsize_in
    return [x0_in / fig_w_in, y0_in / fig_h_in, w_in / fig_w_in, h_in / fig_h_in]


def add_axes_in_cell(
    fig,
    figsize_in,
    cell_x0_in,
    cell_y0_in,
    cell_w_in,
    cell_h_in,
    pad_left=0.0,
    pad_right=0.0,
    pad_top=0.0,
    pad_bottom=0.0,
):
    """
    在一个以英寸精确定义的“格子”里放坐标轴。

    格子尺寸 = 目标小图尺寸（例如 1/3 A4 x 1/3 A4）；
    四周 pad 是专门留给文字标签（坐标轴标题、刻度、图注、面板字母）的安全区，
    保证所有文字都落在格子内部，不会显示不全或与图重叠。
    """
    ax_x0 = cell_x0_in + pad_left
    ax_y0 = cell_y0_in + pad_bottom
    ax_w = max(0.3, cell_w_in - pad_left - pad_right)
    ax_h = max(0.3, cell_h_in - pad_top - pad_bottom)
    return fig.add_axes(_norm_rect(figsize_in, ax_x0, ax_y0, ax_w, ax_h))


def get_display_name_two_lines_for_plot(class_name: str) -> str:
    """
    两行文版显示名：属名一行、种加词一行，均保持斜体。

    用于拥挤的坐标轴刻度（混淆矩阵、热图）：长拉丁名拆成两行后宽度减半，
    不再互相重叠或被裁切。Healthy / Unknown 保持单行。
    """
    full_name = get_display_name(class_name)
    parts = full_name.split(" ")
    if len(parts) == 2 and class_name not in ("健康人", "未知"):
        return r"$\it{" + parts[0] + r"}$" + "\n" + r"$\it{" + parts[1] + r"}$"
    return get_display_name_for_plot(class_name)


# ===================== 3. 数据加载与对齐 =====================
def load_label_table(data_dir: Path) -> pd.DataFrame:
    label_path = data_dir / "label.xlsx"
    df = pd.read_excel(label_path)

    sample_col = infer_sample_col(df)
    label_col = infer_label_col(df)
    patient_col = infer_patient_col(df)

    out = pd.DataFrame()
    out["原始样本名"] = df[sample_col].astype(str)
    out["标准化样本名"] = out["原始样本名"].map(standardize_sample_name)
    out["分类"] = df[label_col].map(clean_label)

    if patient_col is not None:
        out["病人"] = df[patient_col].fillna("").astype(str).str.strip()
    else:
        out["病人"] = ""

    out = out.drop_duplicates(subset=["标准化样本名"], keep="first").reset_index(drop=True)
    return out

def build_actual_sample_patient_map_from_tsv() -> dict:
    df = pd.read_csv(StringIO(ACTUAL_SAMPLE_PATIENT_MAP_TSV.strip()), sep="\t")
    df["标准化样本名"] = df["样本名称"].astype(str).map(standardize_sample_name)
    df["病人名称"] = df["病人名称"].fillna("").astype(str).str.strip()

    out = {}
    for _, row in df.iterrows():
        std_name = row["标准化样本名"]
        patient_name = row["病人名称"]
        if std_name == "":
            continue
        if patient_name in UNKNOWN_PATIENT_TOKENS:
            continue
        out[std_name] = patient_name
    return out

def load_optional_patient_map(data_dir: Path) -> dict:
    merged_map = {}

    map_path = data_dir / "sample_patient_map.csv"
    if map_path.exists():
        try:
            df = read_csv_robust(map_path)
            sample_col = infer_sample_col(df)
            patient_col = infer_patient_col(df)
            if patient_col is not None:
                df["标准化样本名"] = df[sample_col].astype(str).map(standardize_sample_name)
                df["病人"] = df[patient_col].fillna("").astype(str).str.strip()
                df = df[df["标准化样本名"] != ""].copy()
                df = df[df["病人"] != ""].copy()
                df = df[~df["病人"].isin(UNKNOWN_PATIENT_TOKENS)].copy()
                df = df.drop_duplicates(subset=["标准化样本名"], keep="first")
                merged_map.update(dict(zip(df["标准化样本名"], df["病人"])))
        except Exception:
            pass

    try:
        hardcoded_map = build_actual_sample_patient_map_from_tsv()
        for k, v in hardcoded_map.items():
            if k not in merged_map:
                merged_map[k] = v
    except Exception:
        pass

    return merged_map

def resolve_patient_info(label_df: pd.DataFrame, data_dir: Path) -> pd.DataFrame:
    ext_map = load_optional_patient_map(data_dir)

    patient_list = []
    source_list = []
    mapped_count = 0
    fallback_count = 0

    for _, row in label_df.iterrows():
        std_name = row["标准化样本名"]
        raw_name = row["原始样本名"]
        label_patient = str(row["病人"]).strip()

        if label_patient != "" and label_patient not in UNKNOWN_PATIENT_TOKENS:
            patient_list.append(label_patient)
            source_list.append("label")
            mapped_count += 1
        elif std_name in ext_map:
            patient_list.append(ext_map[std_name])
            source_list.append("actual_sample_patient_map_tsv")
            mapped_count += 1
        elif std_name in UNKNOWN_PATIENT_GROUP_MAP:
            patient_list.append(UNKNOWN_PATIENT_GROUP_MAP[std_name])
            source_list.append("未知病人组映射")
            mapped_count += 1
        else:
            patient_list.append(raw_name)
            source_list.append("样本名回退")
            fallback_count += 1

    out = label_df.copy()
    out["病人"] = patient_list
    out["病人名称来源"] = source_list

    print(f"病人映射命中样本数: {mapped_count}")
    print(f"病人映射回退样本数: {fallback_count}")
    return out

def read_feature_matrix(path: Path, label_names: set[str]) -> tuple[pd.DataFrame, str]:
    df = read_csv_robust(path, index_col=0)

    col_overlap = sum(standardize_sample_name(c) in label_names for c in df.columns)
    idx_overlap = sum(standardize_sample_name(i) in label_names for i in df.index)

    if col_overlap >= idx_overlap:
        X = df.copy().T
        X.index = [standardize_sample_name(c) for c in df.columns]
        orient = "样本在列，直接转置"
    else:
        X = df.copy()
        X.index = [standardize_sample_name(i) for i in df.index]
        orient = "样本在行，直接使用"

    X = X[~X.index.duplicated(keep="first")].copy()
    X = X.apply(pd.to_numeric, errors="coerce").fillna(0.0)
    X.index.name = "标准化样本名"
    return X, orient

def load_and_align_all(data_dir: Path):
    label_df = load_label_table(data_dir)
    label_df = resolve_patient_info(label_df, data_dir)
    label_names = set(label_df["标准化样本名"].tolist())

    ndr, ndr_orient = read_feature_matrix(data_dir / "ndr.csv", label_names)
    ndr2k, ndr2k_orient = read_feature_matrix(data_dir / "ndr2k.csv", label_names)

    common = sorted(set(ndr.index) & set(ndr2k.index) & set(label_df["标准化样本名"]))
    if len(common) == 0:
        raise ValueError("没有共同样本，请检查样本名标准化或矩阵方向。")

    ndr = ndr.loc[common].copy()
    ndr2k = ndr2k.loc[common].copy()
    label_df = label_df.set_index("标准化样本名").loc[common].reset_index()

    X_all = np.concatenate(
        [ndr.values.astype(np.float32), ndr2k.values.astype(np.float32)],
        axis=1
    )
    all_gene_names = list(ndr.columns) + list(ndr2k.columns)
    all_gene_sources = ["NDR"] * ndr.shape[1] + ["NDR2K"] * ndr2k.shape[1]

    return {
        "label_df": label_df,
        "ndr_orient": ndr_orient,
        "ndr2k_orient": ndr2k_orient,
        "X_all_raw": X_all,
        "all_gene_names": all_gene_names,
        "all_gene_sources": all_gene_sources,
    }

# ===================== 4. 特征工程 =====================
def filter_low_expression_fit(X, min_expr=0.1, min_sample_ratio=0.2):
    expr_mask = (X > min_expr).sum(axis=0) / X.shape[0] >= min_sample_ratio
    if expr_mask.sum() == 0:
        expr_mask[:] = True
    return expr_mask

def calc_feature_discrimination(X, y_text):
    disc_scores = []
    unique_cls, cls_indices = np.unique(y_text, return_index=True)
    unique_cls = unique_cls[np.argsort(cls_indices)]

    for i in range(X.shape[1]):
        feat_vals = X[:, i]
        class_means = [np.mean(feat_vals[y_text == cls]) for cls in unique_cls]
        class_stds = [np.std(feat_vals[y_text == cls]) for cls in unique_cls if (y_text == cls).sum() > 1]
        if len(class_stds) == 0:
            disc_scores.append(0.0)
        else:
            disc_scores.append((np.max(class_means) - np.min(class_means)) / (np.mean(class_stds) + 1e-8))
    return np.array(disc_scores)

def fit_feature_pipeline(X_train_raw, y_train_text, gene_names, gene_sources, cfg):
    expr_mask = filter_low_expression_fit(
        X_train_raw,
        min_expr=cfg["min_expr"],
        min_sample_ratio=cfg["min_sample_ratio"]
    )
    X1 = X_train_raw[:, expr_mask]
    genes1 = [gene_names[i] for i, keep in enumerate(expr_mask) if keep]
    src1 = [gene_sources[i] for i, keep in enumerate(expr_mask) if keep]

    if X1.shape[1] == 0:
        raise ValueError("低表达过滤后没有特征。")

    var_selector = VarianceThreshold(threshold=cfg["variance_threshold"])
    X2 = var_selector.fit_transform(X1)
    var_mask = var_selector.get_support()
    genes2 = [genes1[i] for i, keep in enumerate(var_mask) if keep]
    src2 = [src1[i] for i, keep in enumerate(var_mask) if keep]

    if X2.shape[1] == 0:
        X2 = X1.copy()
        genes2 = genes1.copy()
        src2 = src1.copy()
        var_selector = None

    disc_scores = calc_feature_discrimination(X2, y_train_text)
    keep_n = max(cfg["min_disc_features"], int(len(disc_scores) * cfg["disc_keep_ratio"]))
    keep_n = min(keep_n, len(disc_scores))
    top_disc_idx = np.argsort(disc_scores)[::-1][:keep_n]

    X3 = X2[:, top_disc_idx]
    genes3 = [genes2[i] for i in top_disc_idx]
    src3 = [src2[i] for i in top_disc_idx]
    disc3 = [float(disc_scores[i]) for i in top_disc_idx]
    rank3 = list(range(1, len(genes3) + 1))

    pca = PCA(n_components=cfg["pca_n_components"], random_state=SEED)
    X4 = pca.fit_transform(X3)

    scaler = StandardScaler()
    X5 = scaler.fit_transform(X4)

    pipe = {
        "expr_mask": expr_mask,
        "var_selector": var_selector,
        "top_disc_idx": top_disc_idx,
        "selected_gene_names": genes3,
        "selected_gene_sources": src3,
        "selected_gene_disc_scores": disc3,
        "selected_gene_rank": rank3,
        "pca": pca,
        "scaler": scaler,
        "n_input_genes": len(gene_names),
        "n_after_expr": X1.shape[1],
        "n_after_var": X2.shape[1],
        "n_after_disc": X3.shape[1],
        "n_after_pca": X4.shape[1],
    }
    return pipe, X5

def transform_feature_pipeline(pipe, X_raw):
    X1 = X_raw[:, pipe["expr_mask"]]

    if pipe["var_selector"] is not None:
        X2 = pipe["var_selector"].transform(X1)
    else:
        X2 = X1

    X3 = X2[:, pipe["top_disc_idx"]]
    X4 = pipe["pca"].transform(X3)
    X5 = pipe["scaler"].transform(X4)
    return X5

def transform_to_selected_pre_pca(pipe, X_raw):
    X1 = X_raw[:, pipe["expr_mask"]]
    if pipe["var_selector"] is not None:
        X2 = pipe["var_selector"].transform(X1)
    else:
        X2 = X1
    X3 = X2[:, pipe["top_disc_idx"]]
    return X3

# ===================== 5. 训练集保持真实样本（不做数据增强） =====================
def prepare_training_data_real_only(X_train, y_train_text, stage_name="训练集"):
    y_train_text = np.asarray(y_train_text)

    print(f"\n📊 【{stage_name}】不做任何数据增强，全部使用真实样本：")
    unique, counts = np.unique(y_train_text, return_counts=True)
    for cls, count in zip(unique, counts):
        print(f"   - 类别 {cls}: {count} 样本")
    print(f"   - 总样本数: {len(X_train)} (全部为真实样本，无任何合成样本)")

    return X_train.copy(), y_train_text.copy()

# ===================== 6. 模型/评估 =====================
def _torch_set_all_seeds(seed=42):
    random.seed(seed)
    np.random.seed(seed)
    os.environ["PYTHONHASHSEED"] = str(seed)
    if HAS_TORCH:
        torch.manual_seed(seed)
        if torch.cuda.is_available():
            torch.cuda.manual_seed_all(seed)
        try:
            torch.backends.cudnn.deterministic = True
            torch.backends.cudnn.benchmark = False
        except Exception:
            pass

def _get_torch_device():
    if not HAS_TORCH:
        raise ImportError(
            "当前环境没有成功导入 torch。请先安装 PyTorch，例如：\n"
            "pip install torch\n"
            f"原始错误: {TORCH_IMPORT_ERROR}"
        )
    device_cfg = str(CFG.get("torch_device", "auto")).lower()
    if device_cfg == "cpu":
        return torch.device("cpu")
    if device_cfg.startswith("cuda") and torch.cuda.is_available():
        return torch.device(device_cfg)
    if device_cfg == "auto" and torch.cuda.is_available():
        return torch.device("cuda")
    return torch.device("cpu")

def compute_class_weights_for_torch(y_train_enc, n_classes, class_names=None, cfg=CFG, stage_name="训练集"):
    y_train_enc = np.asarray(y_train_enc, dtype=int)
    counts = np.bincount(y_train_enc, minlength=n_classes)
    nonzero_counts = counts[counts > 0]
    max_count = int(nonzero_counts.max()) if len(nonzero_counts) > 0 else 1

    gamma = float(cfg.get("class_weight_gamma", 1.0))
    cap = float(cfg.get("class_weight_cap", 15.0))

    weights = np.ones(n_classes, dtype=np.float32)
    rows = []

    for i in range(n_classes):
        n_i = int(counts[i])
        cls_name = str(class_names[i]) if class_names is not None else str(i)

        if n_i <= 0:
            w = 1.0
        else:
            w = (max_count / n_i) ** gamma
            w = min(w, cap)

        weights[i] = float(w)
        rows.append({
            "阶段": stage_name,
            "类别编码": i,
            "类别": cls_name,
            "当前训练集样本数": n_i,
            "max_count": max_count,
            "gamma": gamma,
            "cap": cap,
            "类别权重": round(float(w), 6),
        })

    weight_df = pd.DataFrame(rows)
    print(f"\n📌 【{stage_name}】PyTorch CrossEntropyLoss 类别权重：")
    print(weight_df.to_string(index=False))

    try:
        weight_dir = OUTPUT_DIR / "class_weight_tables"
        weight_dir.mkdir(parents=True, exist_ok=True)
        safe_name = str(stage_name)
        for ch in ['/', '\\', ':', '*', '?', '"', '<', '>', '|', ' ', '\t', '\n']:
            safe_name = safe_name.replace(ch, "_")
        save_csv(weight_df, weight_dir / f"class_weight_{safe_name}.csv")
    except Exception:
        pass

    return torch.tensor(weights, dtype=torch.float32), weight_df

class TorchMLPNet(nn.Module):
    def __init__(self, input_dim, n_classes, hidden_layer_sizes=(128, 64), dropout=0.10):
        super().__init__()
        layers = []
        last_dim = int(input_dim)
        for h in hidden_layer_sizes:
            layers.append(nn.Linear(last_dim, int(h)))
            layers.append(nn.ReLU())
            if dropout is not None and float(dropout) > 0:
                layers.append(nn.Dropout(float(dropout)))
            last_dim = int(h)
        layers.append(nn.Linear(last_dim, int(n_classes)))
        self.net = nn.Sequential(*layers)

    def forward(self, x):
        return self.net(x)

class TorchMLPClassifier:
    def __init__(
        self,
        input_dim,
        n_classes,
        class_weight_tensor=None,
        seed=42,
        hidden_layer_sizes=(128, 64),
        lr=0.001,
        weight_decay=0.005,
        batch_size=32,
        epochs=800,
        dropout=0.10,
        stage_name="训练集",
    ):
        if not HAS_TORCH:
            raise ImportError(f"未能导入torch: {TORCH_IMPORT_ERROR}")

        self.input_dim = int(input_dim)
        self.n_classes = int(n_classes)
        self.classes_ = np.arange(self.n_classes)
        self.seed = int(seed)
        self.stage_name = stage_name
        self.batch_size = int(batch_size)
        self.epochs = int(epochs)
        self.print_epochs = set(int(x) for x in CFG.get("torch_print_epochs", []))

        _torch_set_all_seeds(seed)
        self.device = _get_torch_device()

        self.model = TorchMLPNet(
            input_dim=self.input_dim,
            n_classes=self.n_classes,
            hidden_layer_sizes=hidden_layer_sizes,
            dropout=dropout,
        ).to(self.device)

        if class_weight_tensor is not None and CFG.get("torch_use_class_weight", True):
            self.class_weight_tensor = class_weight_tensor.to(self.device)
        else:
            self.class_weight_tensor = None

        self.loss_fn = nn.CrossEntropyLoss(weight=self.class_weight_tensor)
        self.optimizer = torch.optim.Adam(
            self.model.parameters(),
            lr=float(lr),
            weight_decay=float(weight_decay),
        )

    def fit(self, X, y):
        X = np.asarray(X, dtype=np.float32)
        y = np.asarray(y, dtype=np.int64)

        dataset = TensorDataset(
            torch.tensor(X, dtype=torch.float32),
            torch.tensor(y, dtype=torch.long),
        )

        generator = torch.Generator()
        generator.manual_seed(self.seed)

        loader = DataLoader(
            dataset,
            batch_size=self.batch_size,
            shuffle=True,
            generator=generator,
            num_workers=0,
        )

        self.model.train()
        print(
            f"\n🚀 PyTorch MLP训练开始：{self.stage_name} | "
            f"device={self.device} | n={len(y)} | p={X.shape[1]}"
        )

        use_early_stopping = bool(CFG.get("torch_early_stopping", True))
        patience = int(CFG.get("torch_patience", 80))
        min_delta = float(CFG.get("torch_min_delta", 1e-5))
        restore_best = bool(CFG.get("torch_restore_best", True))

        best_loss = np.inf
        best_epoch = 0
        best_state = None
        bad_epochs = 0
        self.loss_history_ = []

        for epoch in range(1, self.epochs + 1):
            losses = []

            for xb, yb in loader:
                xb = xb.to(self.device)
                yb = yb.to(self.device)

                self.optimizer.zero_grad(set_to_none=True)
                logits = self.model(xb)
                loss = self.loss_fn(logits, yb)
                loss.backward()
                self.optimizer.step()

                losses.append(float(loss.detach().cpu().item()))

            mean_loss = float(np.mean(losses)) if len(losses) > 0 else np.nan

            improved = False
            if use_early_stopping and np.isfinite(mean_loss):
                if mean_loss < best_loss - min_delta:
                    best_loss = mean_loss
                    best_epoch = epoch
                    bad_epochs = 0
                    improved = True

                    if restore_best:
                        best_state = {
                            k: v.detach().cpu().clone()
                            for k, v in self.model.state_dict().items()
                        }
                else:
                    bad_epochs += 1

            self.loss_history_.append({
                "stage_name": self.stage_name,
                "epoch": epoch,
                "train_loss": mean_loss,
                "best_loss": float(best_loss) if np.isfinite(best_loss) else np.nan,
                "best_epoch": int(best_epoch),
                "bad_epochs": int(bad_epochs),
                "improved": bool(improved),
                "early_stopping_enabled": bool(use_early_stopping),
                "patience": int(patience),
                "min_delta": float(min_delta),
            })

            if epoch in self.print_epochs or epoch == self.epochs:
                if use_early_stopping:
                    print(
                        f"   epoch {epoch:>4}/{self.epochs} | "
                        f"loss={mean_loss:.6f} | "
                        f"best_loss={best_loss:.6f} | "
                        f"best_epoch={best_epoch} | "
                        f"bad_epochs={bad_epochs}/{patience}"
                    )
                else:
                    print(f"   epoch {epoch:>4}/{self.epochs} | loss={mean_loss:.6f}")

            if use_early_stopping and bad_epochs >= patience:
                print(
                    f"   ✅ 触发训练loss早停："
                    f"epoch={epoch}, best_epoch={best_epoch}, "
                    f"best_loss={best_loss:.6f}, patience={patience}"
                )
                break

        self.stopped_epoch_ = int(epoch)
        self.best_epoch_ = int(best_epoch)
        self.best_loss_ = float(best_loss) if np.isfinite(best_loss) else np.nan

        if restore_best and best_state is not None:
            self.model.load_state_dict(best_state)
            print(
                f"   ✅ 已恢复最佳模型参数："
                f"best_epoch={best_epoch}, best_loss={best_loss:.6f}"
            )

        try:
            log_dir = OUTPUT_DIR / "torch_training_loss_logs"
            log_dir.mkdir(parents=True, exist_ok=True)
            safe_name = str(self.stage_name)
            for ch in ['/', '\\', ':', '*', '?', '"', '<', '>', '|', ' ', '\t', '\n']:
                safe_name = safe_name.replace(ch, "_")
            loss_df = pd.DataFrame(self.loss_history_)
            save_csv(loss_df, log_dir / f"loss_history_{safe_name}.csv")
        except Exception as e:
            print(f"⚠️ loss轨迹保存失败，但不影响模型训练：{e}")

        return self

    def predict_proba(self, X):
        X = np.asarray(X, dtype=np.float32)
        self.model.eval()
        probs_all = []
        with torch.no_grad():
            for start in range(0, len(X), 512):
                xb = torch.tensor(X[start:start + 512], dtype=torch.float32).to(self.device)
                logits = self.model(xb)
                probs = F.softmax(logits, dim=1).detach().cpu().numpy()
                probs_all.append(probs)
        return np.vstack(probs_all) if len(probs_all) > 0 else np.zeros((0, self.n_classes), dtype=float)

def fit_mlp(
    X_train,
    y_train_enc,
    seed,
    n_classes=None,
    class_names=None,
    stage_name="训练集",
):
    if n_classes is None:
        n_classes = int(np.max(y_train_enc)) + 1

    class_weight_tensor, _ = compute_class_weights_for_torch(
        y_train_enc=y_train_enc,
        n_classes=n_classes,
        class_names=class_names,
        cfg=CFG,
        stage_name=stage_name,
    )

    model = TorchMLPClassifier(
        input_dim=X_train.shape[1],
        n_classes=n_classes,
        class_weight_tensor=class_weight_tensor,
        seed=seed,
        hidden_layer_sizes=CFG["mlp_hidden_layer_sizes"],
        lr=CFG["torch_lr"],
        weight_decay=CFG["torch_weight_decay"],
        batch_size=CFG["torch_batch_size"],
        epochs=CFG["torch_epochs"],
        dropout=CFG["torch_dropout"],
        stage_name=stage_name,
    )
    model.fit(X_train, y_train_enc)
    return model

def align_prob_columns(prob, model_classes_enc, global_classes_enc):
    out = np.zeros((prob.shape[0], len(global_classes_enc)), dtype=float)
    for i, cls_enc in enumerate(model_classes_enc):
        j = np.where(global_classes_enc == cls_enc)[0][0]
        out[:, j] = prob[:, i]
    return out

def safe_multiclass_auc(y_true_enc, prob, average="weighted"):
    try:
        return float(roc_auc_score(y_true_enc, prob, multi_class="ovr", average=average))
    except Exception:
        return np.nan

def get_target_class_indices(all_class_names, target_class_names):
    return [i for i, c in enumerate(all_class_names) if c in target_class_names]

# ===================== 6B. 指标函数：argmax 和 OOF校准阈值 =====================
def _binary_metrics_from_pred(y_true_bin, y_pred_bin):
    y_true_bin = np.asarray(y_true_bin).astype(int)
    y_pred_bin = np.asarray(y_pred_bin).astype(int)

    tp = int(((y_true_bin == 1) & (y_pred_bin == 1)).sum())
    fn = int(((y_true_bin == 1) & (y_pred_bin == 0)).sum())
    fp = int(((y_true_bin == 0) & (y_pred_bin == 1)).sum())
    tn = int(((y_true_bin == 0) & (y_pred_bin == 0)).sum())

    sensitivity = tp / (tp + fn) if (tp + fn) > 0 else np.nan
    specificity = tn / (tn + fp) if (tn + fp) > 0 else np.nan
    ppv = tp / (tp + fp) if (tp + fp) > 0 else np.nan
    npv = tn / (tn + fn) if (tn + fn) > 0 else np.nan
    youden = sensitivity + specificity - 1 if np.isfinite(sensitivity) and np.isfinite(specificity) else np.nan

    return {
        "Sensitivity": sensitivity,
        "Specificity": specificity,
        "PPV": ppv,
        "NPV": npv,
        "Youden": youden,
        "TP": tp,
        "FN": fn,
        "FP": fp,
        "TN": tn,
        "真实阳性数": int(y_true_bin.sum()),
        "真实阴性数": int((y_true_bin == 0).sum()),
        "预测阳性数": int(y_pred_bin.sum()),
    }

def _binary_metrics_from_score_threshold(y_true_bin, y_score, threshold):
    y_pred_bin = (np.asarray(y_score).astype(float) >= float(threshold)).astype(int)
    out = _binary_metrics_from_pred(y_true_bin, y_pred_bin)
    out["threshold"] = float(threshold)
    return out

def compute_binary_panel_metrics(y_true_enc, y_pred_enc, class_names, target_class_names, dataset_name=""):
    """
    原始 argmax 版四指标。保留用于附图/参考，不作为主图默认。
    """
    target_indices = get_target_class_indices(class_names, target_class_names)
    if len(target_indices) == 0:
        return pd.DataFrame()

    rows = []
    for old_idx in target_indices:
        y_true_bin = (y_true_enc == old_idx).astype(int)
        y_pred_bin = (y_pred_enc == old_idx).astype(int)
        m = _binary_metrics_from_pred(y_true_bin, y_pred_bin)
        cls_name = class_names[old_idx]

        rows.append({
            "数据集": dataset_name,
            "类别": cls_name,
            "显示名": get_display_name(cls_name),
            "判定方式": "argmax",
            **m,
        })
    return pd.DataFrame(rows)

def find_optimal_thresholds(
    y_true_enc,
    prob,
    class_names,
    target_class_names,
    cfg=CFG,
    dataset_name="TrainVal_OOF",
):
    """
    只用 TrainVal OOF 概率自动寻找每个主蛇种的 OVR 阈值。

    选择规则：
    1. 先筛选 Specificity >= cfg 中每个蛇种的最低要求，且预测阳性数 > 0；
    2. 候选中优先 Sensitivity 最大；
    3. 若 Sensitivity 相同，PPV 更高者优先；
    4. 再相同，Youden 更高者优先；
    5. 如果没有候选满足最低 Specificity，则退回 Youden 最大。
    """
    y_true_enc = np.asarray(y_true_enc)
    prob = np.asarray(prob)
    min_spec_cfg = cfg.get("ovr_threshold_min_specificity", {})

    rows = []
    candidate_rows = []

    for cls_name in target_class_names:
        if cls_name not in list(class_names):
            continue

        cls_idx = list(class_names).index(cls_name)
        y_true_bin = (y_true_enc == cls_idx).astype(int)
        y_score = prob[:, cls_idx].astype(float)

        pos_n = int(y_true_bin.sum())
        neg_n = int((y_true_bin == 0).sum())

        if pos_n == 0 or neg_n == 0:
            rows.append({
                "数据集": dataset_name,
                "蛇种": cls_name,
                "显示名": get_display_name(cls_name),
                "阈值": np.nan,
                "选择规则": "跳过：阳性或阴性样本不足",
                "最低Specificity约束": np.nan,
                "Sensitivity": np.nan,
                "Specificity": np.nan,
                "PPV": np.nan,
                "NPV": np.nan,
                "Youden": np.nan,
                "TP": np.nan,
                "FN": np.nan,
                "FP": np.nan,
                "TN": np.nan,
                "真实阳性数": pos_n,
                "真实阴性数": neg_n,
                "预测阳性数": np.nan,
            })
            continue

        unique_scores = np.unique(np.round(y_score, 10))
        candidate_thresholds = np.unique(np.concatenate([
            np.array([0.0, 1e-12]),
            unique_scores,
            np.array([1.0])
        ]))

        min_spec = float(min_spec_cfg.get(cls_name, 0.80))
        cand = []

        for thr in candidate_thresholds:
            m = _binary_metrics_from_score_threshold(y_true_bin, y_score, thr)
            cand.append(m)
            candidate_rows.append({
                "数据集": dataset_name,
                "蛇种": cls_name,
                "显示名": get_display_name(cls_name),
                "候选阈值": m["threshold"],
                "最低Specificity约束": min_spec,
                "Sensitivity": m["Sensitivity"],
                "Specificity": m["Specificity"],
                "PPV": m["PPV"],
                "NPV": m["NPV"],
                "Youden": m["Youden"],
                "TP": m["TP"],
                "FN": m["FN"],
                "FP": m["FP"],
                "TN": m["TN"],
                "真实阳性数": m["真实阳性数"],
                "真实阴性数": m["真实阴性数"],
                "预测阳性数": m["预测阳性数"],
            })

        cand_df = pd.DataFrame(cand)
        valid_df = cand_df[
            (cand_df["Specificity"] >= min_spec) &
            (cand_df["预测阳性数"] > 0)
        ].copy()

        if len(valid_df) > 0:
            best = (
                valid_df
                .sort_values(
                    ["Sensitivity", "PPV", "Youden", "threshold"],
                    ascending=[False, False, False, False]
                )
                .iloc[0]
            )
            rule = "满足最低Specificity后：Sensitivity优先，其次PPV/Youden"
        else:
            fallback_df = cand_df[cand_df["预测阳性数"] > 0].copy()
            if len(fallback_df) == 0:
                fallback_df = cand_df.copy()
            best = (
                fallback_df
                .sort_values(
                    ["Youden", "Sensitivity", "PPV", "Specificity", "threshold"],
                    ascending=[False, False, False, False, False]
                )
                .iloc[0]
            )
            rule = "未满足最低Specificity，退回Youden最大"

        rows.append({
            "数据集": dataset_name,
            "蛇种": cls_name,
            "显示名": get_display_name(cls_name),
            "阈值": float(best["threshold"]),
            "选择规则": rule,
            "最低Specificity约束": min_spec,
            "Sensitivity": float(best["Sensitivity"]) if pd.notna(best["Sensitivity"]) else np.nan,
            "Specificity": float(best["Specificity"]) if pd.notna(best["Specificity"]) else np.nan,
            "PPV": float(best["PPV"]) if pd.notna(best["PPV"]) else np.nan,
            "NPV": float(best["NPV"]) if pd.notna(best["NPV"]) else np.nan,
            "Youden": float(best["Youden"]) if pd.notna(best["Youden"]) else np.nan,
            "TP": int(best["TP"]),
            "FN": int(best["FN"]),
            "FP": int(best["FP"]),
            "TN": int(best["TN"]),
            "真实阳性数": int(best["真实阳性数"]),
            "真实阴性数": int(best["真实阴性数"]),
            "预测阳性数": int(best["预测阳性数"]),
        })

    return pd.DataFrame(rows), pd.DataFrame(candidate_rows)

def _threshold_df_to_dict(threshold_df):
    if threshold_df is None or len(threshold_df) == 0:
        return {}
    out = {}
    for _, row in threshold_df.iterrows():
        cls = str(row["蛇种"])
        thr = row.get("阈值", np.nan)
        if pd.notna(thr):
            out[cls] = float(thr)
    return out

def compute_binary_panel_metrics_ovr_threshold(
    y_true_enc,
    prob,
    class_names,
    target_class_names,
    threshold_df,
    dataset_name="",
):
    y_true_enc = np.asarray(y_true_enc)
    prob = np.asarray(prob)
    threshold_map = _threshold_df_to_dict(threshold_df)

    rows = []
    for cls_name in target_class_names:
        if cls_name not in list(class_names):
            continue
        if cls_name not in threshold_map:
            continue

        cls_idx = list(class_names).index(cls_name)
        y_true_bin = (y_true_enc == cls_idx).astype(int)
        y_score = prob[:, cls_idx]
        thr = threshold_map[cls_name]

        m = _binary_metrics_from_score_threshold(y_true_bin, y_score, thr)
        if len(np.unique(y_true_bin)) >= 2:
            cls_auc = float(roc_auc_score(y_true_bin, y_score))
        else:
            cls_auc = np.nan

        rows.append({
            "数据集": dataset_name,
            "类别": cls_name,
            "显示名": get_display_name(cls_name),
            "判定方式": "OOF_calibrated_OVR_threshold",
            "阈值来源": "TrainVal_OOF",
            "OVR阈值": thr,
            "AUC_one_vs_rest": cls_auc,
            "Sensitivity": m["Sensitivity"],
            "Specificity": m["Specificity"],
            "PPV": m["PPV"],
            "NPV": m["NPV"],
            "Youden": m["Youden"],
            "TP": m["TP"],
            "FN": m["FN"],
            "FP": m["FP"],
            "TN": m["TN"],
            "真实阳性数": m["真实阳性数"],
            "真实阴性数": m["真实阴性数"],
            "预测阳性数": m["预测阳性数"],
        })
    return pd.DataFrame(rows)

def compute_per_species_ovr_metrics(
    y_true_enc,
    y_pred_enc,
    prob,
    class_names,
    target_class_names,
    dataset_name,
    fold=None,
):
    rows = []
    y_true_enc = np.asarray(y_true_enc)
    y_pred_enc = np.asarray(y_pred_enc)
    prob = np.asarray(prob)

    for cls_name in target_class_names:
        if cls_name not in list(class_names):
            continue
        cls_idx = list(class_names).index(cls_name)

        y_true_bin = (y_true_enc == cls_idx).astype(int)
        y_pred_bin = (y_pred_enc == cls_idx).astype(int)
        y_score = prob[:, cls_idx]

        positive_n = int(y_true_bin.sum())
        negative_n = int((y_true_bin == 0).sum())
        pred_positive_n = int(y_pred_bin.sum())

        if len(np.unique(y_true_bin)) >= 2:
            cls_auc = float(roc_auc_score(y_true_bin, y_score))
        else:
            cls_auc = np.nan

        m = _binary_metrics_from_pred(y_true_bin, y_pred_bin)

        rows.append({
            "数据集": dataset_name,
            "fold": fold,
            "蛇种": cls_name,
            "显示名": get_display_name(cls_name),
            "判定方式": "argmax",
            "AUC_one_vs_rest": cls_auc,
            "Sensitivity": m["Sensitivity"],
            "Specificity": m["Specificity"],
            "PPV": m["PPV"],
            "NPV": m["NPV"],
            "真实该蛇种样本数": positive_n,
            "真实非该蛇种样本数": negative_n,
            "预测为该蛇种样本数": pred_positive_n,
            "TP": m["TP"],
            "FN": m["FN"],
            "FP": m["FP"],
            "TN": m["TN"],
        })

    return pd.DataFrame(rows)

def compute_per_species_ovr_metrics_threshold(
    y_true_enc,
    prob,
    class_names,
    target_class_names,
    threshold_df,
    dataset_name,
    fold=None,
):
    panel_df = compute_binary_panel_metrics_ovr_threshold(
        y_true_enc=y_true_enc,
        prob=prob,
        class_names=class_names,
        target_class_names=target_class_names,
        threshold_df=threshold_df,
        dataset_name=dataset_name,
    )
    if panel_df.empty:
        return panel_df
    out = panel_df.rename(columns={
        "类别": "蛇种",
        "真实阳性数": "真实该蛇种样本数",
        "真实阴性数": "真实非该蛇种样本数",
        "预测阳性数": "预测为该蛇种样本数",
    })
    out["fold"] = fold
    return out

def plot_roc_multiclass(y_true_enc, prob, class_names, target_class_names, title, save_path_pdf, save_path_png):
    target_indices = get_target_class_indices(class_names, target_class_names)
    if len(target_indices) == 0:
        return

    plt.figure(figsize=FIG_SIZES["roc_standalone"])

    for cls_idx in target_indices:
        y_true_bin = (y_true_enc == cls_idx).astype(int)
        y_score = prob[:, cls_idx]

        if len(np.unique(y_true_bin)) < 2:
            continue

        cls_name = class_names[cls_idx]
        fpr, tpr, _ = roc_curve(y_true_bin, y_score)
        roc_auc = auc(fpr, tpr)
        plt.plot(
            fpr, tpr, lw=2.5,
            color=get_class_color(cls_name),
            label=f"{get_display_name_for_plot(cls_name)} AUC={roc_auc:.3f}",
        )

    plt.plot([0, 1], [0, 1], "k--", lw=1.2, label="Chance")
    plt.xlabel("1 - Specificity")
    plt.ylabel("Sensitivity")
    plt.title(title)
    plt.legend(loc="lower right", fontsize=9, title="Species")
    plt.grid(False)
    plt.tight_layout()
    plt.savefig(save_path_pdf, dpi=600, bbox_inches="tight", format="pdf")
    plt.savefig(save_path_png, dpi=300, bbox_inches="tight")
    save_path_svg = Path(save_path_pdf).with_suffix(".svg")
    plt.savefig(save_path_svg, bbox_inches="tight", format="svg")
    plt.close()
    print(f"已保存: {save_path_pdf}")
    print(f"已保存: {save_path_png}")
    print(f"已保存: {save_path_svg}")

def plot_metric_panel(metric_df, title, save_path_pdf, save_path_png):
    if metric_df.empty:
        return

    metric_names = ["Sensitivity", "Specificity", "PPV", "NPV"]
    fig, axes = plt.subplots(2, 2, figsize=FIG_SIZES["metrics_panel_standalone"])
    axes = axes.flatten()

    for m_idx, ax in enumerate(axes):
        m = metric_names[m_idx]
        for i in range(len(metric_df)):
            cls = metric_df.iloc[i]["类别"]
            ax.scatter(i, metric_df.iloc[i][m], s=120, color=get_class_color(cls))
        ax.set_title(m, fontweight="bold")
        ax.set_xticks(range(len(metric_df)))
        ax.set_xticklabels([get_display_name_for_plot(c) for c in metric_df["类别"].tolist()], rotation=45, ha="right")
        ax.set_ylim(0, 1.05)
        ax.grid(False)

    fig.legend(
        handles=build_class_legend_handles(metric_df["类别"].tolist()),
        loc="lower center",
        ncol=min(3, len(metric_df)),
        frameon=False,
        bbox_to_anchor=(0.5, 0.01),
        title="Species",
    )
    plt.suptitle(title, fontweight="bold", fontsize=15)
    plt.tight_layout(rect=[0, 0.06, 1, 1])
    plt.savefig(save_path_pdf, dpi=600, bbox_inches="tight", format="pdf")
    plt.savefig(save_path_png, dpi=300, bbox_inches="tight")
    save_path_svg = Path(save_path_pdf).with_suffix(".svg")
    plt.savefig(save_path_svg, bbox_inches="tight", format="svg")
    plt.close()
    print(f"已保存: {save_path_pdf}")
    print(f"已保存: {save_path_png}")
    print(f"已保存: {save_path_svg}")

def summarize_eval(y_true_enc, prob, class_names, dataset_name):
    pred_enc = prob.argmax(axis=1)
    rows = []

    for i, cls in enumerate(class_names):
        y_true_bin = (y_true_enc == i).astype(int)
        try:
            cls_auc = roc_auc_score(y_true_bin, prob[:, i])
        except Exception:
            cls_auc = np.nan

        rows.append({
            "数据集": dataset_name,
            "类别": cls,
            "AUC": cls_auc,
            "Support": int((y_true_enc == i).sum())
        })

    rows.append({
        "数据集": dataset_name,
        "类别": "__OVERALL__",
        "AUC_weighted_ovr": safe_multiclass_auc(y_true_enc, prob, average="weighted"),
        "AUC_macro_ovr": safe_multiclass_auc(y_true_enc, prob, average="macro"),
        "Accuracy": accuracy_score(y_true_enc, pred_enc),
        "Weighted_F1": f1_score(y_true_enc, pred_enc, average="weighted"),
        "Macro_F1": f1_score(y_true_enc, pred_enc, average="macro"),
        "Support": len(y_true_enc),
    })

    return pd.DataFrame(rows)

# ===================== 7. SHAP =====================
def calculate_shap_analysis_single_model(
    model,
    le,
    X_background_trans,
    X_unknown_trans,
    pred_classes_unknown,
    pca,
    selected_gene_names,
    top_n=50,
    nsamples=100,
    background_max=50
):
    shap_results = {
        "snake_positive_genes": {},
        "snake_negative_genes": {},
        "sample_gene_detail": []
    }

    try:
        if X_background_trans.shape[0] < 5:
            raise ValueError("背景数据量不足，无法做SHAP。")

        bg_n = min(background_max, X_background_trans.shape[0])
        background_data = shap.sample(X_background_trans, bg_n, random_state=SEED)

        explainer = shap.KernelExplainer(model.predict_proba, background_data, link="identity")
        print("\n🔹 开始SHAP特征贡献分析（严格版）...")
        shap_values = explainer.shap_values(
            X_unknown_trans,
            nsamples=nsamples,
            l1_reg="aic",
            silent=True
        )

        valid_classes_text = le.inverse_transform(model.classes_)
        target_groups = CFG["target_snake_classes"]
        pca_components = pca.components_

        for group in target_groups:
            if group not in valid_classes_text:
                print(f"⚠️ 类别 {group} 不在当前模型有效类别里，跳过。")
                continue

            group_sample_indices = [i for i, cls in enumerate(pred_classes_unknown) if cls == group]
            if len(group_sample_indices) == 0:
                print(f"⚠️ 未找到预测为 {group} 的未知样本，跳过。")
                continue

            group_cls_idx = list(valid_classes_text).index(group)

            if isinstance(shap_values, list):
                group_shap_pca = shap_values[group_cls_idx][group_sample_indices]
            else:
                if len(shap_values.shape) == 3:
                    group_shap_pca = shap_values[group_sample_indices, :, group_cls_idx]
                else:
                    group_shap_pca = shap_values[group_sample_indices]

            positive_shap = group_shap_pca.copy()
            positive_shap[positive_shap < 0] = 0
            mean_pos_shap = np.mean(positive_shap, axis=0)

            negative_shap = group_shap_pca.copy()
            negative_shap[negative_shap > 0] = 0
            mean_neg_shap = np.mean(negative_shap, axis=0)

            pos_gene_contrib = {gene: 0.0 for gene in selected_gene_names}
            for pca_idx in range(len(mean_pos_shap)):
                pca_pos = mean_pos_shap[pca_idx]
                if pca_pos < 1e-8:
                    continue
                gene_coefs = pca_components[pca_idx]
                for gene_idx, gene in enumerate(selected_gene_names):
                    weight = pca_pos * gene_coefs[gene_idx]
                    if weight > 0:
                        pos_gene_contrib[gene] += weight

            sorted_pos = sorted(pos_gene_contrib.items(), key=lambda x: x[1], reverse=True)[:top_n]
            sorted_pos = [(g, round(v, 6)) for g, v in sorted_pos if v > 0]
            shap_results["snake_positive_genes"][group] = pd.DataFrame({
                "排名": range(1, len(sorted_pos) + 1),
                "原始基因名": [g for g, _ in sorted_pos],
                "正贡献值（促进作用）": [v for _, v in sorted_pos]
            })

            neg_gene_contrib = {gene: 0.0 for gene in selected_gene_names}
            for pca_idx in range(len(mean_neg_shap)):
                pca_neg = mean_neg_shap[pca_idx]
                if pca_neg > -1e-8:
                    continue
                gene_coefs = pca_components[pca_idx]
                for gene_idx, gene in enumerate(selected_gene_names):
                    weight = pca_neg * gene_coefs[gene_idx]
                    if weight < 0:
                        neg_gene_contrib[gene] += weight

            sorted_neg = sorted(neg_gene_contrib.items(), key=lambda x: x[1])[:top_n]
            sorted_neg = [(g, round(abs(v), 6)) for g, v in sorted_neg if v < 0]
            shap_results["snake_negative_genes"][group] = pd.DataFrame({
                "排名": range(1, len(sorted_neg) + 1),
                "原始基因名": [g for g, _ in sorted_neg],
                "抑制强度（绝对值）": [v for _, v in sorted_neg]
            })

            print(f"✅ {group}: 正调控Top{len(sorted_pos)} + 负调控Top{len(sorted_neg)}")

        for idx in range(len(pred_classes_unknown)):
            shap_results["sample_gene_detail"].append({
                "原始样本名": "",
                "标准化样本名": "",
                "病人": "",
                "预测蛇毒类型": pred_classes_unknown[idx] if idx < len(pred_classes_unknown) else ""
            })

        print("✅ SHAP分析完成")

    except Exception as e:
        print(f"\n❌ SHAP分析出错：{e}")

    return shap_results

# ===================== 8. 患者级统一 =====================
def _safe_normalize_prob_vector(prob_vec):
    prob_vec = np.asarray(prob_vec, dtype=float)
    prob_vec = np.nan_to_num(prob_vec, nan=0.0, posinf=0.0, neginf=0.0)
    s = prob_vec.sum()
    if s <= 0:
        if len(prob_vec) == 0:
            return prob_vec
        return np.ones(len(prob_vec), dtype=float) / len(prob_vec)
    return prob_vec / s

def _normalized_entropy(prob_vec):
    prob_vec = _safe_normalize_prob_vector(prob_vec)
    k = len(prob_vec)
    if k <= 1:
        return 0.0
    ent = -np.sum(prob_vec * np.log(np.clip(prob_vec, 1e-12, None)))
    return float(ent / np.log(k))

def _build_sample_consensus_weight(row, snake_prob_cols):
    snake_probs = np.array([float(row.get(c, 0.0)) for c in snake_prob_cols], dtype=float)
    snake_probs = _safe_normalize_prob_vector(snake_probs)

    sorted_probs = np.sort(snake_probs)[::-1]
    top1 = float(sorted_probs[0]) if len(sorted_probs) >= 1 else 0.0
    top2 = float(sorted_probs[1]) if len(sorted_probs) >= 2 else 0.0
    margin = top1 - top2
    entropy_norm = _normalized_entropy(snake_probs)

    reliability = 0.55 * top1 + 0.45 * margin
    reliability *= (1.0 - 0.35 * entropy_norm)

    if str(row.get("是否偏健康背景", "否")).strip() == "是":
        reliability *= 0.65

    if str(row.get("是否疑似新蛇种", "否")).strip() == "是":
        reliability *= 0.45

    try:
        dist = float(row.get("特征距离", np.nan))
        thr = float(row.get("疑似新蛇种阈值", np.nan))
        if np.isfinite(dist) and np.isfinite(thr) and thr > 0:
            if dist > thr:
                reliability *= max(0.25, thr / max(dist, 1e-8))
            else:
                closeness = 1.0 - dist / thr
                reliability *= min(1.15, 0.90 + 0.25 * max(0.0, closeness))
    except Exception:
        pass

    reliability = float(np.clip(reliability, 1e-4, 1.0))
    return {
        "样本级top1蛇种概率": round(top1, 4),
        "样本级top2蛇种概率": round(top2, 4),
        "样本级top1_top2差值": round(margin, 4),
        "样本级归一化熵": round(entropy_norm, 4),
        "样本级可靠度": round(reliability, 4),
        "样本级共识权重": round(reliability, 4),
    }

def unify_patient_prediction(df):
    out = df.copy()

    snake_prob_cols = [
        f"{c}概率_蛇种归一化"
        for c in CFG["target_snake_classes"]
        if f"{c}概率_蛇种归一化" in out.columns
    ]
    raw_prob_cols = [
        f"{c}概率"
        for c in CFG["known_classes"]
        if f"{c}概率" in out.columns
    ]

    if len(snake_prob_cols) == 0:
        return out

    if "预测蛇毒类型" in out.columns:
        out["样本级原始预测蛇毒类型"] = out["预测蛇毒类型"]
    if "预测置信度" in out.columns:
        out["样本级原始预测置信度"] = out["预测置信度"]

    sample_weight_rows = out.apply(
        lambda r: pd.Series(_build_sample_consensus_weight(r, snake_prob_cols)),
        axis=1
    )
    out = pd.concat([out, sample_weight_rows], axis=1)

    out["病人级统一预测类型"] = ""
    out["病人级统一预测置信度"] = np.nan
    out["病人级健康加权概率"] = np.nan
    out["病人级新蛇种加权占比"] = np.nan
    out["病人级最大类加权占比"] = np.nan
    out["病人级样本一致率"] = np.nan
    out["病人级融合方式"] = ""

    snake_class_names = [c.replace("概率_蛇种归一化", "") for c in snake_prob_cols]

    for patient in out["病人"].dropna().astype(str).unique():
        patient_mask = out["病人"].astype(str) == patient
        patient_samples = out.loc[patient_mask].copy()
        if patient_samples.empty:
            continue

        if len(patient_samples) <= 1:
            row = patient_samples.iloc[0]

            unified_pred = str(row.get("样本级原始预测蛇毒类型", row.get("预测蛇毒类型", "")))
            try:
                unified_conf = float(row.get("样本级原始预测置信度", row.get("预测置信度", np.nan)))
            except Exception:
                unified_conf = np.nan

            out.loc[patient_mask, "病人级统一预测类型"] = unified_pred
            out.loc[patient_mask, "病人级统一预测置信度"] = round(unified_conf, 4) if np.isfinite(unified_conf) else np.nan
            out.loc[patient_mask, "病人级最大类加权占比"] = 1.0
            out.loc[patient_mask, "病人级样本一致率"] = 1.0
            out.loc[patient_mask, "病人级融合方式"] = "单样本未融合"

            if "健康人概率" in out.columns:
                try:
                    health_prob = float(row.get("健康人概率", np.nan))
                except Exception:
                    health_prob = np.nan
                if np.isfinite(health_prob):
                    out.loc[patient_mask, "病人级健康加权概率"] = round(health_prob, 4)

            if "是否疑似新蛇种" in out.columns:
                outlier_ratio = 1.0 if str(row.get("是否疑似新蛇种", "否")).strip() == "是" else 0.0
                out.loc[patient_mask, "病人级新蛇种加权占比"] = round(outlier_ratio, 4)
            continue

        weights = patient_samples["样本级共识权重"].astype(float).values
        weights = np.clip(weights, 1e-8, None)
        weights = weights / weights.sum()

        snake_prob_matrix = patient_samples[snake_prob_cols].astype(float).values
        weighted_prob = np.average(snake_prob_matrix, axis=0, weights=weights)
        weighted_prob = _safe_normalize_prob_vector(weighted_prob)

        sample_preds = patient_samples["样本级原始预测蛇毒类型"].astype(str).values

        best_idx = int(np.argmax(weighted_prob))
        unified_pred = snake_class_names[best_idx]
        unified_conf = float(weighted_prob[best_idx])

        agree_ratio = float(weights[sample_preds == unified_pred].sum())

        out.loc[patient_mask, "病人级统一预测类型"] = unified_pred
        out.loc[patient_mask, "病人级统一预测置信度"] = round(unified_conf, 4)
        out.loc[patient_mask, "病人级最大类加权占比"] = round(float(weighted_prob[best_idx]), 4)
        out.loc[patient_mask, "病人级样本一致率"] = round(agree_ratio, 4)
        out.loc[patient_mask, "病人级融合方式"] = "纯加权概率"

        out.loc[patient_mask, "预测蛇毒类型"] = unified_pred
        out.loc[patient_mask, "预测置信度"] = round(unified_conf, 4)

        for j, col in enumerate(snake_prob_cols):
            out.loc[patient_mask, col] = round(float(weighted_prob[j]), 4)

        if len(raw_prob_cols) > 0:
            raw_prob_matrix = patient_samples[raw_prob_cols].astype(float).values
            avg_raw_prob = np.average(raw_prob_matrix, axis=0, weights=weights)
            for j, col in enumerate(raw_prob_cols):
                out.loc[patient_mask, col] = round(float(avg_raw_prob[j]), 4)

        if "健康人概率" in out.columns:
            weighted_health_prob = float(np.average(
                patient_samples["健康人概率"].astype(float).values,
                weights=weights
            ))
            out.loc[patient_mask, "健康人概率"] = round(weighted_health_prob, 4)
            out.loc[patient_mask, "病人级健康加权概率"] = round(weighted_health_prob, 4)
            out.loc[patient_mask, "是否偏健康背景"] = "是" if weighted_health_prob > unified_conf else "否"

        if "是否疑似新蛇种" in out.columns:
            outlier_mask = (patient_samples["是否疑似新蛇种"].astype(str) == "是").values
            outlier_ratio = float(weights[outlier_mask].sum())
            out.loc[patient_mask, "病人级新蛇种加权占比"] = round(outlier_ratio, 4)
            out.loc[patient_mask, "是否疑似新蛇种"] = "是" if outlier_ratio >= 0.5 else "否"

        if "特征距离" in out.columns:
            weighted_dist = float(np.average(
                patient_samples["特征距离"].astype(float).values,
                weights=weights
            ))
            out.loc[patient_mask, "特征距离"] = round(weighted_dist, 4)

    out["病人级统一预测类型"] = out["病人级统一预测类型"].replace("", np.nan)
    out["病人级统一预测类型"] = out["病人级统一预测类型"].fillna(out["预测蛇毒类型"])
    out["病人级统一预测置信度"] = out["病人级统一预测置信度"].fillna(out["预测置信度"])
    return out

# ===================== 9. 论文图辅助函数 =====================
def plot_roc_on_ax(ax, y_true_enc, prob, class_names, target_class_names, title):
    target_indices = get_target_class_indices(class_names, target_class_names)
    # v16：曲线只负责画，图例句柄单独显式构造：
    # 每个蛇种固定“一条曲线句柄 + 斜体拉丁名 + AUC 数值”，三者严格一一对应、逐行对齐；
    # Chance 参考线固定排在最后。
    legend_handles = []
    for cls_idx in target_indices:
        y_true_bin = (y_true_enc == cls_idx).astype(int)
        y_score = prob[:, cls_idx]
        if len(np.unique(y_true_bin)) < 2:
            continue
        cls_name = class_names[cls_idx]
        fpr, tpr, _ = roc_curve(y_true_bin, y_score)
        roc_auc = auc(fpr, tpr)
        line_color = get_class_color(cls_name)
        ax.plot(fpr, tpr, lw=2.2, color=line_color)
        legend_handles.append(
            Line2D(
                [0], [0],
                color=line_color,
                lw=2.2,
                label=f"{get_display_name_for_plot(cls_name)} AUC={roc_auc:.3f}",
            )
        )
    # v16b：按用户要求，F/G ROC 不再绘制 Chance 对角参考线，图例中也没有 Chance 行。
    ax.set_xlabel("False Positive Rate", fontsize=9)
    ax.set_ylabel("True Positive Rate", fontsize=9)
    ax.set_title(title, fontsize=8)
    ax.tick_params(axis="both", labelsize=8)
    ax.grid(False)
    # v15：图注收在绘图区内部右下角，字号和色条都调小，更紧凑
    legend_obj = ax.legend(
        handles=legend_handles,
        loc="lower right",
        bbox_to_anchor=(0.985, 0.02),
        fontsize=4.2,
        title="Species",
        title_fontsize=4.6,
        frameon=False,
        borderpad=0.15,
        labelspacing=0.22,
        handlelength=1.4,
        handletextpad=0.35,
        borderaxespad=0.15,
    )
    # v16b：图例文字统一垂直居中，保证色标与蛇种名称严格在同一水平线上
    for _t in legend_obj.get_texts():
        _t.set_verticalalignment("center")

def plot_metrics_panel_on_subgrid(fig, subspec, metric_df, title_prefix="", block_title=""):
    """
    Figure 2A：Train/Validation OOF 四指标模块。

    本版只调整排版，不改变任何指标值、类别顺序、颜色或统计逻辑：
    1. 保持 2 行 × 2 列；
    2. A 图整体加高，避免四张指标图过矮而无法阅读；
    3. A 图内部两列之间仍保留较小间距，使单张子图足够宽；
    4. 指标标题与横坐标标签之间保留适当空间；
    5. 不改变点的位置、数值或颜色。
    """
    metric_names = ["Sensitivity", "Specificity", "PPV", "NPV"]

    subgs = GridSpecFromSubplotSpec(
        2,
        2,
        subplot_spec=subspec,
        wspace=0.14,
        hspace=0.46,
    )

    axes = [fig.add_subplot(subgs[i, j]) for i in range(2) for j in range(2)]

    display_labels = [
        get_display_name_for_plot(c)
        for c in metric_df["类别"].tolist()
    ]

    for ax, metric_name in zip(axes, metric_names):
        for i, row in metric_df.reset_index(drop=True).iterrows():
            cls = row["类别"]
            ax.scatter(
                i,
                row[metric_name],
                s=52,
                color=get_class_color(cls),
                alpha=0.92,
            )

        ax.set_title(metric_name, fontsize=8.8, pad=3)
        ax.set_xticks(range(len(metric_df)))
        ax.set_xticklabels(
            display_labels,
            rotation=0,
            ha="center",
            fontsize=3.8,
        )

        for tick in ax.get_xticklabels():
            tick.set_clip_on(False)

        ax.tick_params(axis="x", pad=1)
        ax.tick_params(axis="y", labelsize=7.0)
        ax.set_ylim(0, 1.05)
        ax.margins(x=0.12)
        ax.grid(False)

        # A 图不再压得过扁：提高单张小图的高度，保证可读性。
        set_compact_box_aspect(ax, box_aspect=0.78)  # v14：子图不再过宽，接近方形的更美观比例

    axes[0].text(
        -0.12,
        1.18,
        title_prefix,
        transform=axes[0].transAxes,
        fontsize=14,
        fontweight="bold",
        va="top",
        ha="right",
    )

    if block_title:
        axes[0].text(
            -0.01,
            1.17,
            block_title,
            transform=axes[0].transAxes,
            fontsize=7.4,
            fontweight="bold",
            va="bottom",
            ha="left",
            linespacing=1.03,
        )

    return axes

def build_feature_frequency_df(feature_record_rows):
    freq_df = pd.DataFrame(feature_record_rows)
    if freq_df.empty:
        return pd.DataFrame(columns=[
            "原始基因名", "来源", "频次", "平均折内排名", "最佳折内排名", "平均判别分数"
        ])

    if "fold_rank" not in freq_df.columns:
        freq_df["fold_rank"] = np.nan
    if "disc_score" not in freq_df.columns:
        freq_df["disc_score"] = np.nan

    freq_df = (
        freq_df.groupby(["原始基因名", "来源"], as_index=False)
        .agg(
            频次=("fold", "nunique"),
            平均折内排名=("fold_rank", "mean"),
            最佳折内排名=("fold_rank", "min"),
            平均判别分数=("disc_score", "mean"),
        )
        .sort_values(
            ["频次", "平均折内排名", "最佳折内排名", "平均判别分数", "原始基因名"],
            ascending=[False, True, True, False, True]
        )
        .reset_index(drop=True)
    )
    return freq_df

def build_final_model_ranked_gene_table(pipe, shap_results=None):
    rows = []
    gene_names = pipe.get("selected_gene_names", [])
    gene_sources = pipe.get("selected_gene_sources", [])
    gene_scores = pipe.get("selected_gene_disc_scores", [np.nan] * len(gene_names))

    shap_sum_map = {}
    shap_best_map = {}
    if shap_results is not None:
        for _, df in shap_results.get("snake_positive_genes", {}).items():
            if df is None or len(df) == 0:
                continue
            tmp = df.copy()
            contrib_col = "正贡献值（促进作用）" if "正贡献值（促进作用）" in tmp.columns else tmp.columns[-1]
            for _, r in tmp.iterrows():
                g = r["原始基因名"]
                v = float(r[contrib_col])
                shap_sum_map[g] = shap_sum_map.get(g, 0.0) + v
                shap_best_map[g] = max(shap_best_map.get(g, 0.0), v)

    for i, (g, s) in enumerate(zip(gene_names, gene_sources), start=1):
        rows.append({
            "最终模型排序": i,
            "原始基因名": g,
            "来源": s,
            "最终判别分数": float(gene_scores[i - 1]) if i - 1 < len(gene_scores) else np.nan,
            "SHAP总强度": float(shap_sum_map.get(g, 0.0)),
            "SHAP最大单类强度": float(shap_best_map.get(g, 0.0)),
        })

    ranked_df = pd.DataFrame(rows)
    if ranked_df.empty:
        return ranked_df

    has_shap_signal = (ranked_df["SHAP总强度"] > 0).any()
    if has_shap_signal:
        ranked_df = ranked_df.sort_values(
            ["SHAP总强度", "SHAP最大单类强度", "最终判别分数", "最终模型排序"],
            ascending=[False, False, False, True]
        ).reset_index(drop=True)
    else:
        ranked_df = ranked_df.sort_values(
            ["最终判别分数", "最终模型排序"],
            ascending=[False, True]
        ).reset_index(drop=True)

    ranked_df["热图排序"] = np.arange(1, len(ranked_df) + 1)
    return ranked_df

def build_top_heatmap_df(pipe, X_known_raw, y_known_text, shap_results=None, top_n=30):
    """
    Figure 2E 热图专用：严格保证尽量展示 top_n 个“唯一基因”。

    为什么要这样改：
    - NDR 和 NDR2K 拼接后，同一个原始基因名可能出现两次；
    - 旧代码直接取 ranked_df.head(top_n)，如果前50里有重复基因名，热图视觉上会显得少；
    - 新代码先按原始基因名去重，再补足到 top_n 个唯一基因；
    - 对 NDR/NDR2K 中重复出现的同名基因，在热图矩阵里按同名基因取均值，避免行名重叠。
    """
    ranked_df = build_final_model_ranked_gene_table(pipe, shap_results=shap_results)
    if ranked_df.empty:
        return pd.DataFrame(), ranked_df

    ranked_unique = ranked_df.drop_duplicates(subset=["原始基因名"], keep="first").copy()

    X_sel = transform_to_selected_pre_pca(pipe, X_known_raw)
    sel_df = pd.DataFrame(X_sel, columns=pipe["selected_gene_names"])
    sel_df["类别"] = y_known_text

    # 先算每个类别的均值，再转置成 gene × class
    class_mean_df = sel_df.groupby("类别").mean(numeric_only=True).T

    # NDR/NDR2K 可能有同名基因；这里按同名基因聚合，避免热图行名重复/重叠导致看起来少。
    if class_mean_df.index.duplicated().any():
        class_mean_df = class_mean_df.groupby(level=0).mean()

    # 先取 top_n 个唯一基因；如果有基因不在矩阵里，再继续从后面的 ranked_unique 里补足。
    genes_keep = []
    for g in ranked_unique["原始基因名"].tolist():
        if g in class_mean_df.index and g not in genes_keep:
            genes_keep.append(g)
        if len(genes_keep) >= top_n:
            break

    heatmap_df = class_mean_df.loc[genes_keep].copy() if len(genes_keep) > 0 else pd.DataFrame()
    print(f"📌 Figure 2E热图：请求Top{top_n}个唯一基因，实际进入热图 {heatmap_df.shape[0]} 个基因。")
    if heatmap_df.shape[0] < top_n:
        print("⚠️ 热图实际基因数少于请求数量，通常说明可用的唯一基因名不足或上游筛选结果中存在大量重复/缺失。")

    if heatmap_df.empty:
        return heatmap_df, ranked_df

    heatmap_df = heatmap_df.apply(lambda s: (s - s.mean()) / (s.std() + 1e-8), axis=1)
    return heatmap_df, ranked_df

def make_pca_vis_df(X_known_trans_all, y_known_text, X_unknown_trans, pred_result):
    X_vis = np.vstack([X_known_trans_all, X_unknown_trans])
    pca2 = PCA(n_components=2, random_state=SEED)
    X2 = pca2.fit_transform(X_vis)

    known_df = pd.DataFrame({
        "PC1": X2[:len(X_known_trans_all), 0],
        "PC2": X2[:len(X_known_trans_all), 1],
        "组别": y_known_text,
        "集合": "已知"
    })

    unknown_df = pd.DataFrame({
        "PC1": X2[len(X_known_trans_all):, 0],
        "PC2": X2[len(X_known_trans_all):, 1],
        "组别": pred_result["预测蛇毒类型"].values,
        "集合": "未知",
        "是否偏健康背景": pred_result["是否偏健康背景"].values
    })
    return known_df, unknown_df

def compute_predicted_class_center_distance_info(X_known_trans_all, y_known_text, X_unknown_trans, unknown_pred_text, snake_class_names, percentile=95):
    """对每个蛇种分别计算类别中心与类别内阈值；未知样本按预测蛇种计算到对应类别中心的距离。"""
    y_known_text = np.asarray(y_known_text)
    unknown_pred_text = np.asarray(unknown_pred_text)

    class_centers = {}
    class_thresholds = {}
    class_known_distance_dict = {}
    summary_rows = []

    for cls in snake_class_names:
        cls_mask = (y_known_text == cls)
        if cls_mask.sum() == 0:
            continue
        cls_X = X_known_trans_all[cls_mask]
        cls_center = cls_X.mean(axis=0)
        cls_dist = cdist(cls_X, cls_center.reshape(1, -1), metric="euclidean").flatten()
        cls_thr = float(np.percentile(cls_dist, percentile))
        class_centers[cls] = cls_center
        class_thresholds[cls] = cls_thr
        class_known_distance_dict[cls] = cls_dist
        summary_rows.append({
            "蛇种": cls,
            "已知样本数": int(cls_mask.sum()),
            "类别中心距离均值": float(np.mean(cls_dist)),
            "类别中心距离中位数": float(np.median(cls_dist)),
            "类别中心距离95分位阈值": float(cls_thr),
            "类别中心距离最大值": float(np.max(cls_dist)),
        })

    predicted_class_distance = np.full(len(X_unknown_trans), np.nan, dtype=float)
    predicted_class_threshold = np.full(len(X_unknown_trans), np.nan, dtype=float)
    predicted_class_is_outlier = np.zeros(len(X_unknown_trans), dtype=bool)
    predicted_center_label = []

    for i, cls in enumerate(unknown_pred_text):
        if cls in class_centers:
            center = class_centers[cls]
            dist = float(cdist(X_unknown_trans[i:i+1], center.reshape(1, -1), metric="euclidean")[0, 0])
            thr = float(class_thresholds[cls])
            predicted_class_distance[i] = dist
            predicted_class_threshold[i] = thr
            predicted_class_is_outlier[i] = dist > thr
            predicted_center_label.append(cls)
        else:
            predicted_center_label.append("未知")

    summary_df = pd.DataFrame(summary_rows)
    return {
        "predicted_class_distance": predicted_class_distance,
        "predicted_class_threshold": predicted_class_threshold,
        "predicted_class_is_outlier": predicted_class_is_outlier,
        "predicted_center_label": np.array(predicted_center_label),
        "class_centers": class_centers,
        "class_thresholds": class_thresholds,
        "class_known_distance_dict": class_known_distance_dict,
        "summary_df": summary_df,
    }

def plot_pca_on_ax(ax, known_df, unknown_df, display_classes=None):
    if display_classes is not None:
        display_classes = list(display_classes)
        known_keep = set(display_classes) | {"健康人"}
        known_df = known_df[known_df["组别"].isin(known_keep)].copy()
        unknown_df = unknown_df[unknown_df["组别"].isin(display_classes)].copy()

    for cls in known_df["组别"].unique():
        sub = known_df[known_df["组别"] == cls]
        ax.scatter(
            sub["PC1"],
            sub["PC2"],
            s=18,
            alpha=0.75,
            color=get_class_color(cls),
            label=f"{get_display_name_for_plot(cls)}",
        )

    for cls in unknown_df["组别"].unique():
        sub = unknown_df[unknown_df["组别"] == cls]
        ax.scatter(
            sub["PC1"],
            sub["PC2"],
            s=40,
            alpha=0.95,
            marker="^",
            color=get_class_color(cls),
            edgecolor="black",
            linewidth=0.3,
            label=f"Predicted {get_display_name_for_plot(cls)}",
        )

    ax.set_title("PCA of Known + Unknown", fontsize=10)
    ax.set_xlabel("PC1", fontsize=9)
    ax.set_ylabel("PC2", fontsize=9)
    ax.tick_params(axis="both", labelsize=8)
    ax.grid(False)
    # v16：图例改为“显式句柄 + 固定顺序”，不再依赖自动收集。
    # 好处：蛇种名称（斜体拉丁名）、颜色、标记图标三者严格一一对应、逐行对齐；
    # 顺序固定为 健康人 -> 三种蛇(已知, 圆点) -> 三种蛇(未知预测, 三角)，不会乱序。
    known_present = list(dict.fromkeys(known_df["组别"].tolist())) if len(known_df) else []
    unknown_present = list(dict.fromkeys(unknown_df["组别"].tolist())) if len(unknown_df) else []
    if display_classes is not None:
        known_order = [c for c in (["健康人"] + list(display_classes)) if c in known_present]
        unknown_order = [c for c in display_classes if c in unknown_present]
    else:
        known_order = known_present
        unknown_order = unknown_present

    legend_handles = []
    for cls in known_order:
        legend_handles.append(
            Line2D(
                [0], [0],
                marker="o",
                color=get_class_color(cls),
                markerfacecolor=get_class_color(cls),
                markeredgecolor=get_class_color(cls),
                label=get_display_name_for_plot(cls),
                linestyle="",
                markersize=3.0,
            )
        )
    for cls in unknown_order:
        legend_handles.append(
            Line2D(
                [0], [0],
                marker="^",
                color=get_class_color(cls),
                markerfacecolor=get_class_color(cls),
                markeredgecolor="black",
                markeredgewidth=0.3,  # v16b：与散点 edge linewidth=0.3 完全一致，不再是粗黑边
                label=f"Predicted {get_display_name_for_plot(cls)}",
                linestyle="",
                markersize=3.0,  # v19：与圆点 markersize 统一，图注内圆/三角大小一致
            )
        )

    # v18：图注放回绘图区内部右下角，字号进一步缩小防重叠
    legend_obj = ax.legend(
        handles=legend_handles,
        fontsize=2.2,
        title="Species",
        title_fontsize=2.5,
        frameon=False,
        loc="lower right",
        bbox_to_anchor=(1.03, 0.00),
        ncol=1,
        numpoints=1,
        borderpad=0.05,
        labelspacing=0.7,
        handlelength=0.8,
        handletextpad=0.6,
        borderaxespad=0.05,
    )
    # v16b：图例文字统一垂直居中，保证图标与蛇种名称严格在同一水平线上
    for _t in legend_obj.get_texts():
        _t.set_verticalalignment("center")

def plot_confidence_distance_on_ax(ax, pred_result, display_classes=None):
    plot_df = pred_result.copy()
    if display_classes is not None:
        plot_df = plot_df[plot_df["预测蛇毒类型"].isin(display_classes)].copy()
    classes = [c for c in plot_df["预测蛇毒类型"].dropna().unique()]

    for cls in classes:
        sub = plot_df[plot_df["预测蛇毒类型"] == cls]
        # 先画所有点（细黑边，用于图例）
        ax.scatter(
            sub["特征距离"],
            sub["预测置信度"],
            s=np.where(sub["是否偏健康背景"] == "是", 65, 35),
            alpha=0.85,
            color=get_class_color(cls),
            edgecolor="black",
            linewidth=0.4,
            label=get_display_name_for_plot(cls),
            zorder=2,
        )
        # 再覆盖画健康背景样本（粗黑边，不生成图例避免重复）
        sub_health = sub[sub["是否偏健康背景"] == "是"]
        if len(sub_health) > 0:
            ax.scatter(
                sub_health["特征距离"],
                sub_health["预测置信度"],
                s=65,
                alpha=0.85,
                color=get_class_color(cls),
                edgecolor="black",
                linewidth=1.2,
                zorder=3,
            )

    if "疑似新蛇种阈值" in plot_df.columns and len(plot_df) > 0:
        thr_map = (
            plot_df[["预测蛇毒类型", "疑似新蛇种阈值"]]
            .dropna()
            .drop_duplicates(subset=["预测蛇毒类型"])
            .sort_values("预测蛇毒类型")
        )

        # v15：三个蛇种的距离标注全部竖排、从图的正下方（x 轴外侧）向下悬挂，
        # 与参考大图样式一致；x 方向按排名小幅错位，避免相邻标注互相重叠。
        xaxis_trans = ax.get_xaxis_transform()  # x 用数据坐标，y 用 0-1 轴比例坐标
        thr_map = thr_map.sort_values("疑似新蛇种阈值").reset_index(drop=True)
        LABEL_Y_START = -0.03                       # 统一从 x 轴正下方向下悬挂
        label_dx_by_rank = [-0.18, 0.18, 0.02]      # 左/中/右三条虚线的水平错位

        for idx, (_, row) in enumerate(thr_map.iterrows()):
            cls = row["预测蛇毒类型"]
            thr = float(row["疑似新蛇种阈值"])
            color = get_class_color(cls)
            ax.axvline(thr, linestyle="--", color=color, lw=1.0, alpha=0.8)

            label_dx = 0.0  # 标注与虚线严格对齐，不做水平错位
            ax.text(
                thr + label_dx,
                LABEL_Y_START,
                f"{get_display_name_for_plot(cls)} thr={thr:.2f}",
                transform=xaxis_trans,
                rotation=90,
                ha="center",
                va="top",
                fontsize=4.6,
                color=color,
            )

    ax.set_xlabel("Distance to Predicted-Species Center", fontsize=9)
    ax.set_ylabel("Snake-class Confidence", fontsize=9)
    # v11：标题字号收到 8，保证最右一列的小图标题也不会超出页面右边界
    ax.set_title("Confidence vs Predicted-Class Distance", fontsize=8)
    ax.tick_params(axis="both", labelsize=8)
    ax.grid(False)
    # v16：图例改为“显式句柄 + 固定顺序”：蛇种名称、颜色、图标严格一一对应、逐行对齐；
    # 顺序固定按 paper_main_snake_classes（五步蛇/眼镜蛇/烙铁头），不再按散点出现顺序自动排列。
    classes_present = list(dict.fromkeys(plot_df["预测蛇毒类型"].dropna().tolist()))
    if display_classes is not None:
        classes_order = [c for c in list(display_classes) if c in classes_present]
    else:
        classes_order = classes_present
    legend_handles = [
        Line2D(
            [0], [0],
            marker="o",
            color=get_class_color(c),
            markerfacecolor=get_class_color(c),
            markeredgecolor="black",
            markeredgewidth=0.4,  # v16b：与散点 edge linewidth=0.4 完全一致，不再是粗黑边
            label=get_display_name_for_plot(c),
            linestyle="",
            markersize=3.4,
        )
        for c in classes_order
    ]

    # v15：图注在绘图区内部右下角，整体调小一号，不与散点和距离标注重叠
    legend_obj = ax.legend(
        handles=legend_handles,
        fontsize=4.2,
        title="Species",
        title_fontsize=4.6,
        frameon=False,
        loc="lower right",
        bbox_to_anchor=(0.97, 0.03),
        ncol=1,
        numpoints=1,
        borderpad=0.10,
        labelspacing=0.22,
        handlelength=1.0,
        handletextpad=0.30,
        borderaxespad=0.10,
    )
    # v16b：图例文字统一垂直居中，保证图标与蛇种名称严格在同一水平线上
    for _t in legend_obj.get_texts():
        _t.set_verticalalignment("center")

def plot_heatmap_on_ax(ax, heatmap_df, title, display_classes=None, cbar_ax=None):
    """
    display_classes 控制展示哪些类别；
    cbar_ax：v11 新增，可传入一个专门的 colorbar 轴，保证 colorbar 落在格子安全区内、
    不会被挤出页面边界；不传则退回 seaborn 默认行为。
    """
    if heatmap_df.empty:
        ax.text(0.5, 0.5, "No heatmap data", ha="center", va="center")
        ax.set_axis_off()
        return
    plot_df = heatmap_df.copy()
    if display_classes is not None:
        keep_cols = [c for c in display_classes if c in plot_df.columns]
        plot_df = plot_df.loc[:, keep_cols]
    if plot_df.empty or plot_df.shape[1] == 0:
        ax.text(0.5, 0.5, "No heatmap data", ha="center", va="center")
        ax.set_axis_off()
        return
    # v11：列名用两行文拉丁名（属名/种加词各占一行），列宽需求减半，不再互相重叠
    plot_df.columns = [get_display_name_two_lines_for_plot(c) for c in plot_df.columns]
    if cbar_ax is not None:
        sns.heatmap(plot_df, cmap="coolwarm", center=0, ax=ax, cbar=True, cbar_ax=cbar_ax)
        cbar_ax.tick_params(labelsize=5.0)
    else:
        sns.heatmap(plot_df, cmap="coolwarm", center=0, ax=ax, cbar=True)
    ax.set_title(title, fontsize=8)
    ax.set_xlabel("Species")
    ax.set_ylabel("Top final-model genes")

    # 强制显示所有 y 轴标签：手动设置刻度和标签，不让 matplotlib 自动跳过
    # seaborn heatmap 的每个横格中心位于 0.5, 1.5, 2.5, ...
    # 因此 y 轴刻度必须整体加 0.5，才能让基因标签位于每个横格正中间。
    n_genes = len(plot_df)
    ax.set_yticks(np.arange(n_genes) + 0.5)
    ax.set_yticklabels(plot_df.index.tolist(), fontsize=3.5, fontstyle="italic", rotation=0)

    # x轴（蛇种名称）：两行文标签、水平标注、不竖直
    ax.set_xticklabels(plot_df.columns.tolist(), rotation=0, ha="center", fontsize=5.2)
    ax.tick_params(axis="x", pad=2)

def plot_feature_frequency_on_ax(ax, feature_freq_df, top_n=25, title="High-Frequency Features"):
    if feature_freq_df.empty:
        ax.text(0.5, 0.5, "No feature frequency data", ha="center", va="center")
        ax.set_axis_off()
        return
    df = feature_freq_df.head(top_n).copy()
    df = df.sort_values(["频次", "平均折内排名"], ascending=[True, False])
    ax.barh(df["原始基因名"], df["频次"], color="#3E7CB1", alpha=0.85)
    ax.set_title(title, fontsize=8)
    ax.set_xlabel("Frequency across CV folds", fontsize=9)
    ax.tick_params(axis="x", labelsize=8)
    ax.tick_params(axis="y", labelsize=4.8)
    for tick in ax.get_yticklabels():
        tick.set_fontstyle("italic")
    ax.grid(False)
    ax.set_axisbelow(True)

def plot_confusion_matrix_on_ax(ax, y_true_enc, prob, class_names, title, display_class_names=None):
    """
    Figure 1 混淆矩阵专用：完整模型原始 argmax + 主图隐藏小样本类别。

    这版解决的问题：
    1. 模型仍然按完整类别训练和预测：健康人、五步蛇、眼镜蛇、烙铁头、银环蛇。
    2. 混淆矩阵数值先按完整 prob.argmax(axis=1) 计算，不会删除银环蛇后重新 argmax。
    3. 主图只显示 display_class_names 指定的类别，例如：健康人、五步蛇、眼镜蛇、烙铁头。
    4. 如果样本原始预测为银环蛇，这个错误不会被重新分配给其他三种蛇；
       只是因为主图不展示银环蛇，所以该格子不会出现在 4×4 主图中。
    5. 同时额外保存完整五分类原始混淆矩阵 CSV，保证结果透明可查。
    """
    if display_class_names is None:
        display_class_names = list(class_names)

    y_true_enc = np.asarray(y_true_enc)
    prob = np.asarray(prob)

    if prob.ndim != 2 or prob.shape[0] != len(y_true_enc):
        ax.text(0.5, 0.5, "No confusion matrix data", ha="center", va="center")
        ax.set_axis_off()
        return

    # ===================== 1. 先用完整类别概率做原始 argmax =====================
    # 关键：这里不能先删掉银环蛇，也不能只在主图展示类别中重新 argmax。
    y_pred_enc_full = prob.argmax(axis=1)

    all_indices = np.arange(len(class_names))

    # 完整类别混淆矩阵：包含健康人 + 所有训练蛇种
    cm_full = confusion_matrix(
        y_true_enc,
        y_pred_enc_full,
        labels=all_indices
    )

    # ===================== 2. 再从完整混淆矩阵里切出主图展示类别 =====================
    display_indices = get_target_class_indices(class_names, display_class_names)

    if len(display_indices) == 0:
        ax.text(0.5, 0.5, "No confusion matrix data", ha="center", va="center")
        ax.set_axis_off()
        return

    # 关键：这里是切完整矩阵，不是重新计算 argmax。
    # 所以预测为银环蛇的样本不会被重新分配给五步蛇/眼镜蛇/烙铁头。
    cm_display = cm_full[np.ix_(display_indices, display_indices)]

    # v11：刻度标签用两行文拉丁名（属名/种加词各一行），
    # 在 1/2 A4 宽 x 1/4 A4 高的紧凑尺寸下也不会互相重叠或被裁切。
    display_names = [get_display_name_two_lines_for_plot(class_names[i]) for i in display_indices]
    plot_df = pd.DataFrame(cm_display, index=display_names, columns=display_names)

    sns.heatmap(
        plot_df,
        annot=True,
        fmt="d",
        cmap="Blues",
        cbar=False,
        ax=ax,
        linewidths=0.5,
        linecolor="white",
        square=False,
        annot_kws={"fontsize": 9}
    )

    ax.set_title(title, fontsize=7.5)
    ax.set_xlabel("Predicted class", fontsize=7)
    ax.set_ylabel("True class", fontsize=7)
    ax.tick_params(axis="x", labelrotation=0, labelsize=5.2, pad=2)
    ax.tick_params(axis="y", labelrotation=0, labelsize=5.2, pad=2)

    # 关键修改：不再用 ax.set_aspect(0.5) 强行压缩矩阵。
    # 混淆矩阵的外框尺寸由排版函数统一控制（Paper2 中为 1/2 A4 宽 x 1/4 A4 高）。
    # 使用 auto 后，混淆矩阵会完整填充指定的宽幅区域。
    ax.set_aspect("auto")

    # 主图不出现银环蛇名字，只说明“隐藏类别没有被重新分配”
    # v11：说明文字缩短为单行并下移，保证在 1/4 A4 高度内完整显示、不压到下一排子图
    ax.text(
        0.5,
        -0.44,
        "Full-class argmax; hidden-class predictions not redistributed.",
        transform=ax.transAxes,
        ha="center",
        va="top",
        fontsize=6,
        color="dimgray"
    )

    # ===================== 3. 保存完整矩阵和主图矩阵 CSV =====================
    # 注意：主图不展示银环蛇，但 CSV 保留完整五分类，方便论文补充材料/排查。
    try:
        cm_dir = OUTPUT_DIR / "confusion_matrix_tables"
        cm_dir.mkdir(parents=True, exist_ok=True)

        safe_title = str(title)
        for ch in ["/", "\\", ":", "*", "?", "\"", "<", ">", "|", " ", "\t", "\n", ";", "(", ")", "+"]:
            safe_title = safe_title.replace(ch, "_")
        while "__" in safe_title:
            safe_title = safe_title.replace("__", "_")
        # v14：Windows 完整路径上限 260 字符；输出目录名本身很长，
        # 这里把标题部分截短，避免 Errno 2 No such file or directory
        safe_title = safe_title.strip("_")[:40]

        cm_full_df = pd.DataFrame(
            cm_full,
            index=[get_display_name_for_plot(c) for c in class_names],
            columns=[get_display_name_for_plot(c) for c in class_names]
        )
        save_csv(
            cm_full_df.reset_index().rename(columns={"index": "True class"}),
            cm_dir / f"{safe_title}_full_class_cm.csv"
        )

        cm_display_df = pd.DataFrame(
            cm_display,
            index=display_names,
            columns=display_names
        )
        save_csv(
            cm_display_df.reset_index().rename(columns={"index": "True class"}),
            cm_dir / f"{safe_title}_display_cm.csv"
        )

        hidden_indices = [i for i in all_indices if i not in display_indices]
        if len(hidden_indices) > 0:
            hidden_summary_rows = []
            for hi in hidden_indices:
                hidden_cls = class_names[hi]
                hidden_summary_rows.append({
                    "隐藏类别": hidden_cls,
                    "隐藏类别显示名": get_display_name(hidden_cls),
                    "真实为该隐藏类别的样本数": int(cm_full[hi, :].sum()),
                    "预测为该隐藏类别的样本数": int(cm_full[:, hi].sum()),
                    "该隐藏类别预测正确数": int(cm_full[hi, hi]),
                    "说明": "该类别参与完整argmax统计，但不在论文主图显示"
                })
            hidden_df = pd.DataFrame(hidden_summary_rows)
            save_csv(
                hidden_df,
                cm_dir / f"{safe_title}_hidden_summary.csv"
            )
    except Exception as e:
        print(f"⚠️ 混淆矩阵CSV保存失败，但不影响画图: {e}")


# v16：特征来源显示名映射（只改图上显示，不改底层“来源”字段和任何统计结果）
SOURCE_DISPLAY_NAME_MAP = {
    "NDR": "NDR",
    "NDR2K": "TSS2K",
}

def plot_source_pie_on_ax(ax, feature_freq_df, title="Feature Source Composition"):
    if feature_freq_df.empty:
        ax.text(0.5, 0.5, "No source data", ha="center", va="center")
        ax.set_axis_off()
        return
    src_sum = feature_freq_df.groupby("来源")["频次"].sum()
    # v16：H图来源标签按 SOURCE_DISPLAY_NAME_MAP 显示，NDR2K 在图上显示为 TSS2K
    pie_labels = [SOURCE_DISPLAY_NAME_MAP.get(str(s), str(s)) for s in src_sum.index]
    ax.pie(src_sum.values, labels=pie_labels, autopct="%1.1f%%",
           colors=["#4C78A8", "#F58518"][:len(src_sum)], startangle=90,
           textprops={"fontsize": 8})
    ax.set_title(title, fontsize=8)

def plot_pca_explained_on_ax(ax, pca_obj, title="Variance Explained by PCA"):
    evr = pca_obj.explained_variance_ratio_
    cum = np.cumsum(evr)
    xs = np.arange(1, len(evr) + 1)
    ax.bar(xs, evr, alpha=0.45, color="#4C78A8", label="Individual")
    ax.plot(xs, cum, color="red", marker="o", markersize=3, lw=1.5, label="Cumulative")
    ax.set_xlabel("PC")
    ax.set_ylabel("Explained Variance")
    ax.set_title(title, fontsize=8)
    # v11：图例放右下角（后期柱子矮、无曲线经过），加半透明白底，不再与累计曲线/柱条视觉混杂
    ax.legend(fontsize=6, loc="lower right", frameon=True, framealpha=0.85, edgecolor="none")
    ax.grid(False)

def plot_shap_top_on_ax(ax, shap_results, top_n=50, title="Top 50 Positive SHAP Gene-Class Entries", display_classes=None):
    """
    Figure 2D：展示总计 top_n 个 SHAP 正贡献基因-蛇种条目。

    注意：旧版逻辑是每个蛇种取 top_n，再合并展示，所以 top_n=50 时可能变成 150 条，
    标签会严重重叠。新版按“整个D图总共50个条目”展示，更符合论文主图排版。
    """
    rows = []
    for cls, df in shap_results["snake_positive_genes"].items():
        if display_classes is not None and cls not in display_classes:
            continue
        if df is None or len(df) == 0:
            continue

        tmp = df.copy()
        if "正贡献值（促进作用）" not in tmp.columns:
            continue

        tmp = tmp.head(top_n).copy()
        for _, r in tmp.iterrows():
            rows.append({
                "类别": cls,
                "原始基因名": r["原始基因名"],
                "贡献值": float(r["正贡献值（促进作用）"]),
            })

    if len(rows) == 0:
        ax.text(0.5, 0.5, "No SHAP data", ha="center", va="center")
        ax.set_axis_off()
        return

    plot_df = pd.DataFrame(rows)
    plot_df["标签"] = plot_df["类别"].map(get_display_name) + " | " + plot_df["原始基因名"].astype(str)
    plot_df = plot_df.sort_values("贡献值", ascending=False).head(top_n)
    plot_df = plot_df.sort_values("贡献值", ascending=True)

    colors = [get_class_color(c) for c in plot_df["类别"]]
    ax.barh(plot_df["标签"], plot_df["贡献值"], color=colors, alpha=0.9, height=0.70)
    ax.set_title(title, fontsize=8)
    ax.set_xlabel("Positive contribution", fontsize=9)
    ax.tick_params(axis="x", labelsize=8)
    ax.tick_params(axis="y", labelsize=3.8, pad=1)
    for tick in ax.get_yticklabels():
        tick.set_clip_on(False)
        tick.set_horizontalalignment("right")
        tick.set_fontstyle("italic")
    ax.margins(y=0.01)
    ax.grid(False)
    ax.set_axisbelow(True)

def add_placeholder_panel(fig, figsize_in, cell_rect_in, label, note, pad_in=0.08):
    """
    在整页图中为外部来源的子图留出空白占位，并标注面板字母。

    v11：改为按英寸矩形（cell_rect_in = (x0, y0, w, h)）精确定位，
    与 A4 格子排版体系一致，占位框严格落在自己的格子内。

    用途：Paper Figure 1 的 A/B（免疫细胞比例箱线图）、
    Paper Figure 2 的 D（预测结果饼图）和 E（火山图）由其他代码绘制，
    这里只占住位置、标好字母，方便之后在 AI 中把外部图贴进来。
    """
    x0_in, y0_in, w_in, h_in = cell_rect_in
    ax = fig.add_axes(_norm_rect(
        figsize_in,
        x0_in + pad_in,
        y0_in + pad_in,
        max(0.3, w_in - 2 * pad_in),
        max(0.3, h_in - 2 * pad_in),
    ))
    ax.set_xticks([])
    ax.set_yticks([])
    for spine in ax.spines.values():
        spine.set_visible(True)
        spine.set_color("#BBBBBB")
        spine.set_linestyle("--")
    ax.text(
        0.5, 0.5, note,
        transform=ax.transAxes,
        ha="center", va="center",
        fontsize=9, color="#999999",
    )
    # v11：占位面板字母放在虚线框内左上角，保证即使是最左/最上的格子也不会与总标题重叠或漏出页面
    ax.text(
        0.012, 0.985, label,
        transform=ax.transAxes,
        fontsize=14, fontweight="bold",
        va="top", ha="left",
    )
    return ax


def build_paper_figure_1(
    out_path_png,
    out_path_pdf,
    y_trainval_enc,
    oof_prob,
    y_test_enc,
    test_prob,
    test_pred,
    class_names,
    known_df,
    unknown_df,
    pred_result,
    feature_freq_df,
    final_pipe,
):
    """
    Paper Figure 1：A4 纵向整页排版（8.27 × 11.69 inch）。

    排列顺序与最终大图一致：
    第一排：A / B 免疫细胞比例箱线图占位（外部绘制，AI 组图时贴入，各占半页宽）
    第二排：C PCA 方差解释曲线 | D PCA 投影图 | E 置信度-距离散点图
    第三排：F Train/Validation OOF ROC | G Independent Test ROC | H 特征来源饼图

    本版重点（v11）：
    1. 子图排列顺序严格对应最终大图的 A-H 字母位置；
    2. 混淆矩阵已从 Figure 1 移至 Figure 2C；
    3. 每张小图按 1/3 A4 宽 x 1/3 A4 高（约 1/9 A4）的格子精确定位，绘图区强制正方形；
    4. 每个格子预留文字安全边距，标签不再显示不全或漏出页面；
    5. D 图 Species 图注画在绘图区内部右下角；E 图图注画在绘图区内部右侧中部，
       三个蛇种的距离阈值标注竖排悬挂在对应虚线的正下方；
    6. 不改变任何数据、颜色、标题或统计逻辑。
    """
    A4_WIDTH_IN, A4_HEIGHT_IN = FIG_SIZES["figure1_fullpage"]
    figsize_in = (A4_WIDTH_IN, A4_HEIGHT_IN)

    # ===== v11：每张小图按 1/3 A4 宽 x 1/3 A4 高的“格子”精确定位 =====
    # 顶部预留一条总标题带；其余高度均分 3 排，每排格子高 = 11.24/3 ≈ 3.75 in ≈ 1/3 A4 高；
    # 横向均分 3 列，每列格子宽 = 8.27/3 ≈ 2.76 in = 1/3 A4 宽；
    # 即每张小图占约 1/9 A4。格子四周的 pad 是文字标签安全区，保证标签完整不裁切。
    TITLE_BAND_IN = 0.45
    content_h_in = A4_HEIGHT_IN - TITLE_BAND_IN
    cell_w_in = A4_WIDTH_IN / 3.0
    cell_h_in = content_h_in / 3.0

    def cell_rect(row, col, colspan=1, rowspan=1):
        """row=0 是最上面一排；返回 (x0, y0, w, h)，单位英寸。"""
        x0 = col * cell_w_in
        w = colspan * cell_w_in
        h = rowspan * cell_h_in
        y0 = A4_HEIGHT_IN - TITLE_BAND_IN - (row + rowspan) * cell_h_in
        return (x0, y0, w, h)

    print(f"📐 Paper_Figure_1 小图格子尺寸: {cell_w_in:.3f} x {cell_h_in:.3f} in "
          f"(目标 1/3 A4 宽 x 1/3 A4 高 ≈ {A4_WIDTH_IN/3:.3f} x {A4_HEIGHT_IN/3:.3f} in)")

    fig = plt.figure(figsize=figsize_in)

    # ===================== 第一排：A / B 箱线图占位（外部绘制，各占半页宽） =====================
    add_placeholder_panel(
        fig, figsize_in, (0.0, cell_rect(0, 0)[1], A4_WIDTH_IN / 2.0, cell_h_in), "A",
        "Immune cell proportion boxplots\n(Healthy and Deinagkistrodon acutus, TSS2K)\n— external panel —",
    )
    add_placeholder_panel(
        fig, figsize_in, (A4_WIDTH_IN / 2.0, cell_rect(0, 0)[1], A4_WIDTH_IN / 2.0, cell_h_in), "B",
        "Immune cell proportion boxplots\n(Healthy and Unknown, TSS2K)\n— external panel —",
    )

    # ===================== 第二排：C / D / E =====================
    axC = add_axes_in_cell(fig, figsize_in, *cell_rect(1, 0),
                           pad_left=0.55, pad_right=0.10, pad_top=0.34, pad_bottom=0.42)
    plot_pca_explained_on_ax(
        axC,
        final_pipe["pca"],
        title="Variance Explained by PCA",
    )
    axC.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axC, "C")

    axD = add_axes_in_cell(fig, figsize_in, *cell_rect(1, 1),
                           pad_left=0.55, pad_right=0.10, pad_top=0.34, pad_bottom=0.42)
    plot_pca_on_ax(
        axD,
        known_df,
        unknown_df,
        display_classes=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
    )
    axD.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axD, "D")

    axE = add_axes_in_cell(fig, figsize_in, *cell_rect(1, 2),
                           pad_left=0.55, pad_right=0.10, pad_top=0.34, pad_bottom=0.42)
    plot_confidence_distance_on_ax(
        axE,
        pred_result,
        display_classes=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
    )
    axE.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axE, "E")

    # ===================== 第三排：F / G / H =====================
    axF = add_axes_in_cell(fig, figsize_in, *cell_rect(2, 0),
                           pad_left=0.55, pad_right=0.10, pad_top=0.34, pad_bottom=0.42)
    plot_roc_on_ax(
        axF,
        y_trainval_enc,
        oof_prob,
        class_names,
        CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        "Validation OOF ROC",
    )
    axF.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axF, "F")

    axG = add_axes_in_cell(fig, figsize_in, *cell_rect(2, 1),
                           pad_left=0.55, pad_right=0.10, pad_top=0.34, pad_bottom=0.42)
    plot_roc_on_ax(
        axG,
        y_test_enc,
        test_prob,
        class_names,
        CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        "Independent Test ROC",
    )
    axG.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axG, "G")

    axH = add_axes_in_cell(fig, figsize_in, *cell_rect(2, 2),
                           pad_left=0.30, pad_right=0.30, pad_top=0.40, pad_bottom=0.15)
    plot_source_pie_on_ax(
        axH,
        feature_freq_df,
        title="Feature Source Composition",
    )
    axH.set_box_aspect(1.0)  # v12：正方形绘图区
    add_panel_label(axH, "H")

    fig.suptitle(
        "Figure 1. Snake-venom classification performance and sample-space structure",
        fontsize=12,
        fontweight="bold",
        y=0.981,
    )

    out_path_svg = Path(out_path_pdf).with_suffix(".svg")
    fig.savefig(out_path_png, dpi=300, format="png")
    fig.savefig(out_path_pdf, dpi=600, format="pdf")
    fig.savefig(out_path_svg, format="svg")
    plt.close(fig)

    print(f"已保存: {out_path_png}")
    print(f"已保存: {out_path_pdf}")
    print(f"已保存: {out_path_svg}")


def save_standalone_paper_figure_2_modules(
    out_path_pdf,
    oof_panel_df,
    test_panel_df,
    shap_results,
    heatmap_df,
    class_names,
    y_all_enc,
    all_prob,
):
    """
    额外单独导出 Figure 2 各模块。

    导出内容：
    - 两套四指标面板（Train OOF / Independent Test）：只单独导出备用，不进整页 Figure 2；
    - Figure 2A：SHAP 条形图；
    - Figure 2B：Top50 基因热图；
    - Figure 2C：总体混淆矩阵（1/2 A4 宽 × 1/4 A4 高，可直接拿到 AI 中组图）；
    - 不改变任何数值、顺序或颜色。
    """
    out_dir = Path(out_path_pdf).parent
    saved = []

    # ===================== 四指标面板：只单独导出，不进整页 Figure 2 =====================
    fig_tr = plt.figure(figsize=FIG_SIZES["figure2_train_metrics_standalone"])
    gs_tr = GridSpec(1, 1, figure=fig_tr, left=0.08, right=0.985, top=0.83, bottom=0.18)
    plot_metrics_panel_on_subgrid(
        fig_tr,
        gs_tr[0, 0],
        oof_panel_df,
        title_prefix="",
        block_title="Validation OOF metrics\n(OOF-calibrated OVR thresholds)",
    )
    tr_png = out_dir / "Paper_Figure_2_TrainOOF_Metrics_Standalone.png"
    tr_pdf = out_dir / "Paper_Figure_2_TrainOOF_Metrics_Standalone.pdf"
    tr_svg = out_dir / "Paper_Figure_2_TrainOOF_Metrics_Standalone.svg"
    fig_tr.savefig(tr_png, dpi=300, format="png")
    fig_tr.savefig(tr_pdf, dpi=600, format="pdf")
    fig_tr.savefig(tr_svg, format="svg")
    plt.close(fig_tr)
    saved += [tr_png, tr_pdf, tr_svg]

    fig_te = plt.figure(figsize=FIG_SIZES["figure2_test_metrics_standalone"])
    gs_te = GridSpec(1, 1, figure=fig_te, left=0.08, right=0.985, top=0.83, bottom=0.18)
    plot_metrics_panel_on_subgrid(
        fig_te,
        gs_te[0, 0],
        test_panel_df,
        title_prefix="",
        block_title="Independent Test metrics\n(thresholds fixed from OOF)",
    )
    te_png = out_dir / "Paper_Figure_2_Test_Metrics_Standalone.png"
    te_pdf = out_dir / "Paper_Figure_2_Test_Metrics_Standalone.pdf"
    te_svg = out_dir / "Paper_Figure_2_Test_Metrics_Standalone.svg"
    fig_te.savefig(te_png, dpi=300, format="png")
    fig_te.savefig(te_pdf, dpi=600, format="pdf")
    fig_te.savefig(te_svg, format="svg")
    plt.close(fig_te)
    saved += [te_png, te_pdf, te_svg]

    # ===================== Figure 2A：SHAP 条形图 =====================
    # v11：整图 = 1/2 A4 宽 x 1/2 A4 高；左边距 1.30 in 专门容纳“蛇种 | 基因”长标签，不再被裁切
    a_w_in, a_h_in = FIG_SIZES["figure2_a_standalone"]
    fig_a = plt.figure(figsize=(a_w_in, a_h_in))
    ax_a = fig_a.add_axes(_norm_rect((a_w_in, a_h_in), 1.30, 0.45, a_w_in - 1.30 - 0.12, a_h_in - 0.36 - 0.45))
    plot_shap_top_on_ax(
        ax_a,
        shap_results,
        top_n=CFG["paper_shap_show_n"],
        title="Top 50 Positive SHAP Gene-Class Entries",
        display_classes=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
    )
    add_panel_label(ax_a, "A")
    a_png = out_dir / "Paper_Figure_2_A_SHAP_Narrow.png"
    a_pdf = out_dir / "Paper_Figure_2_A_SHAP_Narrow.pdf"
    a_svg = out_dir / "Paper_Figure_2_A_SHAP_Narrow.svg"
    fig_a.savefig(a_png, dpi=300, format="png")
    fig_a.savefig(a_pdf, dpi=600, format="pdf")
    fig_a.savefig(a_svg, format="svg")
    plt.close(fig_a)
    saved += [a_png, a_pdf, a_svg]

    # ===================== Figure 2B：Top50 基因热图 =====================
    # v11：整图 = 1/2 A4 宽 x 1/2 A4 高；左边距 0.65 in 放基因名，右侧给 colorbar 专用轴，
    # colorbar 不再被挤出页面右边界。
    b_w_in, b_h_in = FIG_SIZES["figure2_b_standalone"]
    fig_b = plt.figure(figsize=(b_w_in, b_h_in))
    ax_b = fig_b.add_axes(_norm_rect((b_w_in, b_h_in), 0.65, 0.45, b_w_in - 0.65 - 0.50, b_h_in - 0.36 - 0.45))
    cbar_ax_b = fig_b.add_axes(_norm_rect((b_w_in, b_h_in), b_w_in - 0.33, 2.30, 0.07, 1.40))
    plot_heatmap_on_ax(
        ax_b,
        heatmap_df,
        "Heatmap of Final-Model Top 50 Genes",
        display_classes=CFG.get(
            "paper_display_classes_with_healthy",
            ["健康人"] + CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        ),
        cbar_ax=cbar_ax_b,
    )
    add_panel_label(ax_b, "B")
    b_png = out_dir / "Paper_Figure_2_B_Heatmap_Narrow.png"
    b_pdf = out_dir / "Paper_Figure_2_B_Heatmap_Narrow.pdf"
    b_svg = out_dir / "Paper_Figure_2_B_Heatmap_Narrow.svg"
    fig_b.savefig(b_png, dpi=300, format="png")
    fig_b.savefig(b_pdf, dpi=600, format="pdf")
    fig_b.savefig(b_svg, format="svg")
    plt.close(fig_b)
    saved += [b_png, b_pdf, b_svg]

    # ===================== Figure 2C：总体混淆矩阵（1/2 A4 宽 x 1/4 A4 高） =====================
    # v11：整图 = 1/2 A4 宽 x 1/4 A4 高（约 1/8 A4）；标题改两行、刻度标签用两行文拉丁名、
    # 底部预留 0.85 in 放两行刻度 + 坐标轴标题 + 单行说明，全部完整显示。
    c_width_in, c_height_in = FIG_SIZES["figure2_c_standalone"]
    fig_c = plt.figure(figsize=(c_width_in, c_height_in))
    ax_c = fig_c.add_axes(_norm_rect(
        (c_width_in, c_height_in),
        0.98, 0.85,
        c_width_in - 0.98 - 0.06,
        c_height_in - 0.38 - 0.85,
    ))
    plot_confusion_matrix_on_ax(
        ax_c,
        y_true_enc=y_all_enc,
        prob=all_prob,
        class_names=class_names,
        title="Overall Confusion Matrix\n(TrainVal OOF + Independent Test; full-class argmax)",
        display_class_names=CFG.get(
            "paper_display_classes_with_healthy",
            ["健康人"] + CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        ),
    )
    add_panel_label(ax_c, "C")
    c_png = out_dir / "Paper_Figure_2_C_Confusion_Matrix.png"
    c_pdf = out_dir / "Paper_Figure_2_C_Confusion_Matrix.pdf"
    c_svg = out_dir / "Paper_Figure_2_C_Confusion_Matrix.svg"
    fig_c.savefig(c_png, dpi=300, format="png")
    fig_c.savefig(c_pdf, dpi=600, format="pdf")
    fig_c.savefig(c_svg, format="svg")
    plt.close(fig_c)
    saved += [c_png, c_pdf, c_svg]

    for p in saved:
        print(f"已保存: {p}")


def build_paper_figure_2(
    out_path_png,
    out_path_pdf,
    oof_panel_df,
    test_panel_df,
    shap_results,
    heatmap_df,
    class_names,
    y_all_enc,
    all_prob,
):
    """
    Paper Figure 2：A4 纵向整页排版（8.27 × 11.69 inch）。

    排列顺序与最终大图一致：
    第一排：A Top50 Positive SHAP Gene-Class Entries | B Heatmap of Final-Model Top50 Genes
    第二排：C Overall Confusion Matrix | D 蛇毒样本预测结果饼图占位（外部绘制）
    第三排：E 火山图占位（外部绘制，整行通栏）

    本版重点（v11）：
    1. 子图排列顺序严格对应最终大图的 A-E 字母位置；
    2. A、B 各占 1/2 A4 宽 x 1/2 A4 高（约 1/4 A4）；
    3. C 混淆矩阵占 1/2 A4 宽 x 1/4 A4 高（约 1/8 A4）；
    4. 每个格子预留文字安全边距，SHAP 长标签、热图基因名、混淆矩阵刻度都完整显示；
    5. 四指标面板不再进整页图，只单独导出备用；
    6. 不改变数据、颜色、标题或统计逻辑。
    """
    A4_WIDTH_IN, A4_HEIGHT_IN = FIG_SIZES["figure2_fullpage"]
    figsize_in = (A4_WIDTH_IN, A4_HEIGHT_IN)

    # ===== v11：按用户要求的 A4 分数尺寸精确定位 =====
    # 第一排 A / B：各占 1/2 A4 宽 x 1/2 A4 高（约 1/4 A4）；
    # 第二排 C 混淆矩阵：占 1/2 A4 宽 x 1/4 A4 高（约 1/8 A4），D 为外部饼图占位；
    # 第三排 E 火山图占位：整行通栏、高 1/4 A4。
    # 顶部预留 0.45 in 总标题带，因此实际格子高度 = 对应 A4 分数的约 96%，视觉上与目标一致。
    TITLE_BAND_IN = 0.45
    content_h_in = A4_HEIGHT_IN - TITLE_BAND_IN
    col_w_in = A4_WIDTH_IN / 2.0                       # 4.135 in = 1/2 A4 宽
    row1_h_in = content_h_in / 2.0                     # ≈ 5.62 in ≈ 1/2 A4 高
    row2_h_in = content_h_in / 4.0                     # ≈ 2.81 in ≈ 1/4 A4 高
    row3_h_in = content_h_in / 4.0

    row1_y0 = A4_HEIGHT_IN - TITLE_BAND_IN - row1_h_in
    row2_y0 = row1_y0 - row2_h_in
    row3_y0 = row2_y0 - row3_h_in

    print(f"📐 Paper_Figure_2 小图格子尺寸: A/B {col_w_in:.3f} x {row1_h_in:.3f} in "
          f"(目标 1/2 A4 ≈ {A4_WIDTH_IN/2:.3f} x {A4_HEIGHT_IN/2:.3f} in); "
          f"C {col_w_in:.3f} x {row2_h_in:.3f} in (目标 1/2 x 1/4 A4)")

    fig = plt.figure(figsize=figsize_in)

    # ===================== 第一排：A SHAP | B 热图 =====================
    # A：左边距 1.30 in 专门容纳“蛇种 | 基因”长标签（斜体拉丁名较宽），不再被裁切
    axA = add_axes_in_cell(fig, figsize_in, 0.0, row1_y0, col_w_in, row1_h_in,
                           pad_left=1.30, pad_right=0.12, pad_top=0.36, pad_bottom=0.45)
    plot_shap_top_on_ax(
        axA,
        shap_results,
        top_n=CFG["paper_shap_show_n"],
        title="Top 50 Positive SHAP Gene-Class Entries",
        display_classes=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
    )
    add_panel_label(axA, "A")

    # B：左边距 0.65 in 放基因名；colorbar 用专用轴放在右侧安全区内，不会被挤出页面
    axB = add_axes_in_cell(fig, figsize_in, col_w_in, row1_y0, col_w_in, row1_h_in,
                           pad_left=0.65, pad_right=0.55, pad_top=0.36, pad_bottom=0.45)
    cbar_axB = fig.add_axes(_norm_rect(figsize_in, col_w_in + col_w_in - 0.37, row1_y0 + 2.30, 0.07, 1.40))
    plot_heatmap_on_ax(
        axB,
        heatmap_df,
        "Heatmap of Final-Model Top 50 Genes",
        display_classes=CFG.get(
            "paper_display_classes_with_healthy",
            ["健康人"] + CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        ),
        cbar_ax=cbar_axB,
    )
    add_panel_label(axB, "B")

    # ===================== 第二排：C 混淆矩阵 | D 预测饼图占位 =====================
    # C：1/2 A4 宽 x 1/4 A4 高；左边距 0.98 in 容纳两行文斜体拉丁名 + True class 轴标题；
    # 底部 0.85 in 放两行刻度标签 + 坐标轴标题 + 单行说明
    axC = add_axes_in_cell(fig, figsize_in, 0.0, row2_y0, col_w_in, row2_h_in,
                           pad_left=0.98, pad_right=0.06, pad_top=0.38, pad_bottom=0.85)
    plot_confusion_matrix_on_ax(
        axC,
        y_true_enc=y_all_enc,
        prob=all_prob,
        class_names=class_names,
        title="Overall Confusion Matrix\n(TrainVal OOF + Independent Test; full-class argmax)",
        display_class_names=CFG.get(
            "paper_display_classes_with_healthy",
            ["健康人"] + CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        ),
    )
    add_panel_label(axC, "C")

    add_placeholder_panel(
        fig, figsize_in, (col_w_in, row2_y0, col_w_in, row2_h_in), "D",
        "Snake venom sample prediction results (pie chart)\n— external panel —",
    )

    # ===================== 第三排：E 火山图占位（整行通栏，高 1/4 A4） =====================
    add_placeholder_panel(
        fig, figsize_in, (0.0, row3_y0, A4_WIDTH_IN, row3_h_in), "E",
        "Gene expression volcano plots (NDR pairwise comparisons)\n— external panel —",
    )

    fig.suptitle(
        "Figure 2. Interpretable and stable gene features underlying snake-type discrimination",
        fontsize=12,
        fontweight="bold",
        y=0.981,
    )

    out_path_svg = Path(out_path_pdf).with_suffix(".svg")
    fig.savefig(out_path_png, dpi=300, format="png")
    fig.savefig(out_path_pdf, dpi=600, format="pdf")
    fig.savefig(out_path_svg, format="svg")
    plt.close(fig)

    print(f"已保存: {out_path_png}")
    print(f"已保存: {out_path_pdf}")
    print(f"已保存: {out_path_svg}")

    # 单独输出各模块，方便在 AI 中继续组图。
    save_standalone_paper_figure_2_modules(
        out_path_pdf=out_path_pdf,
        oof_panel_df=oof_panel_df,
        test_panel_df=test_panel_df,
        shap_results=shap_results,
        heatmap_df=heatmap_df,
        class_names=class_names,
        y_all_enc=y_all_enc,
        all_prob=all_prob,
    )

def build_paper_figure_3(
    out_path_png,
    out_path_pdf,
    oof_panel_df,
    test_panel_df,
):
    """
    Paper Figure 3：A4 纵向整页排版（8.27 × 11.69 inch）。

    排列顺序：
    上半页：A Train/Validation OOF 四指标（Sensitivity / Specificity / PPV / NPV，2x2）
    下半页：B Independent Test 四指标（阈值固定自 TrainVal OOF，2x2）

    本版重点：
    1. A、B 两个四指标模块纵向排列，各自居中；
    2. 指标数值、类别顺序、颜色与 Paper_Figure_2 单独导出版完全一致；
    3. 不改变任何数据或统计逻辑。
    """
    A4_WIDTH_IN, A4_HEIGHT_IN = FIG_SIZES["figure2_fullpage"]

    fig = plt.figure(figsize=(A4_WIDTH_IN, A4_HEIGHT_IN))

    gs = GridSpec(
        2,
        1,
        figure=fig,
        left=0.130,
        right=0.885,
        top=0.900,
        bottom=0.075,
        height_ratios=[1.0, 1.0],
        hspace=0.62,
    )

    # ===================== 上半页：A Train/Validation OOF 四指标 =====================
    plot_metrics_panel_on_subgrid(
        fig,
        gs[0, 0],
        oof_panel_df,
        title_prefix="A",
        block_title="Validation OOF metrics\n(OOF-calibrated OVR thresholds)",
    )

    # ===================== 下半页：B Independent Test 四指标 =====================
    plot_metrics_panel_on_subgrid(
        fig,
        gs[1, 0],
        test_panel_df,
        title_prefix="B",
        block_title="Independent Test metrics\n(thresholds fixed from OOF)",
    )

    fig.suptitle(
        "Figure 3. Per-species classification metrics on OOF and the independent test set",
        fontsize=12,
        fontweight="bold",
        y=0.985,
    )

    out_path_svg = Path(out_path_pdf).with_suffix(".svg")
    fig.savefig(out_path_png, dpi=300, format="png")
    fig.savefig(out_path_pdf, dpi=600, format="pdf")
    fig.savefig(out_path_svg, format="svg")
    plt.close(fig)

    print(f"已保存: {out_path_png}")
    print(f"已保存: {out_path_pdf}")
    print(f"已保存: {out_path_svg}")


def main():
    section("0. 运行配置【严格无泄漏版 MLP + OOF校准OVR阈值四指标】")
    print("本版参数说明：E版 = B版主模型 + 7:3独立测试集 + D2强降噪 + OOF校准OVR阈值四指标；不启用D3。")
    print("重要说明：OVR阈值只用于OOF/Test四指标图和四指标表；不改变模型训练、不改变AUC、不改变未知样本预测、不改变SHAP。")
    print(f"DATA_DIR = {DATA_DIR}")
    print(f"OUTPUT_DIR = {OUTPUT_DIR}")
    print(f"SEED = {SEED}")
    print(json.dumps(CFG, ensure_ascii=False, indent=2))

    section("1. 加载并对齐数据")
    loaded = load_and_align_all(DATA_DIR)
    label_df = loaded["label_df"]
    X_all_raw = loaded["X_all_raw"]
    all_gene_names = loaded["all_gene_names"]
    all_gene_sources = loaded["all_gene_sources"]

    print(f"NDR方向识别: {loaded['ndr_orient']}")
    print(f"NDR2K方向识别: {loaded['ndr2k_orient']}")
    print(f"总样本数: {len(label_df)}")
    print(f"总特征数: {X_all_raw.shape[1]}")
    print("\n对齐后类别分布:")
    print(label_df["分类"].value_counts(dropna=False))

    save_csv(label_df, OUTPUT_DIR / "aligned_label_table.csv")

    section("2. 划分已知/未知样本")
    known_mask = label_df["分类"].isin(CFG["known_classes"]).values
    unknown_mask = label_df["分类"].eq("未知").values

    X_known_raw = X_all_raw[known_mask]
    X_unknown_raw = X_all_raw[unknown_mask]

    known_meta = label_df.loc[known_mask].reset_index(drop=True)
    unknown_meta = label_df.loc[unknown_mask].reset_index(drop=True)

    y_known_text = known_meta["分类"].values

    print(f"已知样本数: {len(known_meta)}")
    print(f"未知样本数: {len(unknown_meta)}")
    print("\n已知类别分布:")
    print(pd.Series(y_known_text).value_counts())

    section("3. 外层独立测试集划分（严格版）")
    le = LabelEncoder()
    y_known_enc = le.fit_transform(y_known_text)
    class_names = le.classes_
    class_indices = np.arange(len(class_names))

    X_trainval_raw, X_test_raw, y_trainval_text, y_test_text, meta_trainval, meta_test = train_test_split(
        X_known_raw,
        y_known_text,
        known_meta,
        test_size=CFG["outer_test_size"],
        stratify=y_known_text,
        random_state=SEED
    )

    y_trainval_enc = le.transform(y_trainval_text)
    y_test_enc = le.transform(y_test_text)

    print(f"Train/Validation: {len(X_trainval_raw)}")
    print(f"Test: {len(X_test_raw)}")
    print("\nTrain/Validation 类别分布:")
    print(pd.Series(y_trainval_text).value_counts())
    print("\nTest 类别分布:")
    print(pd.Series(y_test_text).value_counts())

    split_trainval = meta_trainval.copy().reset_index(drop=True)
    split_trainval["split"] = "TrainVal"
    split_trainval["用于"] = "训练/重复分层5折x10交叉验证"

    split_test = meta_test.copy().reset_index(drop=True)
    split_test["split"] = "Independent_Test"
    split_test["用于"] = "独立测试"

    split_membership_df = pd.concat([split_trainval, split_test], axis=0).reset_index(drop=True)
    save_csv(split_membership_df, OUTPUT_DIR / "outer_split_membership_7to3.csv")

    section("4. 内层重复分层 5 折 × 10 次 CV（折内无泄漏）")
    n_repeats = CFG.get("cv_repeats", 1)
    n_splits = CFG["cv_splits"]

    oof_prob_sum = np.zeros((len(X_trainval_raw), len(class_names)), dtype=float)
    oof_prob_cnt = np.zeros(len(X_trainval_raw), dtype=int)
    fold_records = []
    feature_record_rows = []
    fold_species_metric_rows = []

    global_fold = 0
    for rep in range(1, n_repeats + 1):
        skf = StratifiedKFold(n_splits=n_splits, shuffle=True, random_state=SEED + rep)
        for fold_in_rep, (tr_idx, va_idx) in enumerate(skf.split(X_trainval_raw, y_trainval_text), start=1):
            global_fold += 1
            fold = global_fold
            print(f"\n---------------- Fold {fold}（第{rep}轮 第{fold_in_rep}折）----------------")
            X_tr_raw, X_va_raw = X_trainval_raw[tr_idx], X_trainval_raw[va_idx]
            y_tr_text, y_va_text = y_trainval_text[tr_idx], y_trainval_text[va_idx]

            pipe, X_tr_trans = fit_feature_pipeline(X_tr_raw, y_tr_text, all_gene_names, all_gene_sources, CFG)
            X_va_trans = transform_feature_pipeline(pipe, X_va_raw)

            for rank_idx, (g, s, disc_s) in enumerate(zip(
                pipe["selected_gene_names"],
                pipe["selected_gene_sources"],
                pipe["selected_gene_disc_scores"]
            ), start=1):
                feature_record_rows.append({
                    "repeat": rep,
                    "fold": fold,
                    "原始基因名": g,
                    "来源": s,
                    "fold_rank": rank_idx,
                    "disc_score": float(disc_s),
                })

            print(f"Fold {fold} 特征流:")
            print(f"  原始特征: {pipe['n_input_genes']}")
            print(f"  低表达过滤后: {pipe['n_after_expr']}")
            print(f"  方差过滤后: {pipe['n_after_var']}")
            print(f"  判别筛选后: {pipe['n_after_disc']}")
            print(f"  PCA后: {pipe['n_after_pca']}")

            X_tr_real, y_tr_real_text = prepare_training_data_real_only(
                X_tr_trans,
                y_tr_text,
                stage_name=f"Fold {fold} 训练集"
            )

            y_tr_real_enc = le.transform(y_tr_real_text)
            y_va_enc = le.transform(y_va_text)

            model = fit_mlp(
                X_tr_real,
                y_tr_real_enc,
                seed=SEED + rep * 100 + fold_in_rep,
                n_classes=len(class_names),
                class_names=class_names,
                stage_name=f"Fold {fold} 训练集",
            )
            va_prob = model.predict_proba(X_va_trans)
            va_prob = align_prob_columns(va_prob, model.classes_, class_indices)

            oof_prob_sum[va_idx] += va_prob
            oof_prob_cnt[va_idx] += 1

            va_pred = va_prob.argmax(axis=1)
            va_acc = accuracy_score(y_va_enc, va_pred)
            va_f1 = f1_score(y_va_enc, va_pred, average="weighted")
            va_auc = safe_multiclass_auc(y_va_enc, va_prob, average="weighted")

            fold_species_df = compute_per_species_ovr_metrics(
                y_true_enc=y_va_enc,
                y_pred_enc=va_pred,
                prob=va_prob,
                class_names=class_names,
                target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
                dataset_name="CV_Validation_Fold_argmax",
                fold=fold,
            )
            fold_species_metric_rows.extend(fold_species_df.to_dict("records"))

            fold_records.append({
                "repeat": rep,
                "fold": fold,
                "fold_in_repeat": fold_in_rep,
                "val_acc": va_acc,
                "val_weighted_f1": va_f1,
                "val_weighted_auc_ovr": va_auc,
                "n_after_expr": pipe["n_after_expr"],
                "n_after_var": pipe["n_after_var"],
                "n_after_disc": pipe["n_after_disc"],
                "n_after_pca": pipe["n_after_pca"],
            })

            print(f"Fold {fold} 验证准确率: {va_acc:.4f}")
            print(f"Fold {fold} 验证加权F1: {va_f1:.4f}")
            print(f"Fold {fold} 验证加权AUC: {va_auc:.4f}")


    oof_prob = oof_prob_sum / np.maximum(oof_prob_cnt, 1)[:, None]
    print(f"\n✅ 重复分层CV完成：{n_repeats} 轮 × {n_splits} 折 = {global_fold} 次训练；OOF概率为各轮平均")

    fold_df = pd.DataFrame(fold_records)
    save_csv(fold_df, OUTPUT_DIR / "cv_fold_summary.csv")

    cv_species_fold_df = pd.DataFrame(fold_species_metric_rows)
    save_csv(cv_species_fold_df, OUTPUT_DIR / "cv_fold_per_species_metrics_main3_argmax.csv")
    # 兼容旧名：折级仍保存argmax版，因为阈值来自合并OOF，不建议逐fold单独调阈值
    save_csv(cv_species_fold_df, OUTPUT_DIR / "cv_fold_per_species_metrics_main3.csv")

    if not cv_species_fold_df.empty:
        cv_species_summary_df = (
            cv_species_fold_df
            .groupby("蛇种", as_index=False)
            .agg(
                AUC均值=("AUC_one_vs_rest", "mean"),
                AUC标准差=("AUC_one_vs_rest", "std"),
                Sensitivity均值=("Sensitivity", "mean"),
                Sensitivity标准差=("Sensitivity", "std"),
                Specificity均值=("Specificity", "mean"),
                Specificity标准差=("Specificity", "std"),
                PPV均值=("PPV", "mean"),
                PPV标准差=("PPV", "std"),
                NPV均值=("NPV", "mean"),
                NPV标准差=("NPV", "std"),
                平均真实该蛇种样本数=("真实该蛇种样本数", "mean"),
            )
        )
        save_csv(cv_species_summary_df, OUTPUT_DIR / "cv_fold_per_species_metrics_main3_summary.csv")
        print(f"\n📌 重复分层{n_splits}折×{n_repeats}次CV：每个主蛇种 one-vs-rest 指标均值（argmax参考）：")
        print(cv_species_summary_df.to_string(index=False))

    feature_freq_df = build_feature_frequency_df(feature_record_rows)
    save_csv(feature_freq_df, OUTPUT_DIR / "cv_feature_frequency.csv")

    section("5. Train/Validation OOF 汇总 + OOF阈值校准")
    oof_pred = oof_prob.argmax(axis=1)
    oof_acc = accuracy_score(y_trainval_enc, oof_pred)
    oof_f1 = f1_score(y_trainval_enc, oof_pred, average="weighted")
    oof_auc = safe_multiclass_auc(y_trainval_enc, oof_prob, average="weighted")
    print(f"OOF Accuracy(argmax): {oof_acc:.4f}")
    print(f"OOF Weighted F1(argmax): {oof_f1:.4f}")
    print(f"OOF Weighted AUC: {oof_auc:.4f}")

    oof_metric_df = summarize_eval(y_trainval_enc, oof_prob, class_names, "TrainVal_OOF")
    save_csv(oof_metric_df, OUTPUT_DIR / "trainval_oof_metrics.csv")

    # 原始argmax OOF指标：保留作为附图/参考
    oof_species_metric_df_argmax = compute_per_species_ovr_metrics(
        y_true_enc=y_trainval_enc,
        y_pred_enc=oof_pred,
        prob=oof_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        dataset_name="TrainVal_OOF_argmax",
        fold="OOF",
    )
    save_csv(oof_species_metric_df_argmax, OUTPUT_DIR / "trainval_oof_per_species_metrics_main3_argmax_reference.csv")

    # 新增：只用OOF自动寻找每个主蛇种阈值
    threshold_df, threshold_candidates_df = find_optimal_thresholds(
        y_true_enc=y_trainval_enc,
        prob=oof_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        cfg=CFG,
        dataset_name="TrainVal_OOF",
    )
    save_csv(threshold_df, OUTPUT_DIR / "ovr_thresholds_from_trainval_oof.csv")
    save_csv(threshold_candidates_df, OUTPUT_DIR / "ovr_threshold_candidates_from_trainval_oof.csv")
    print("\n📌 OOF自动校准OVR阈值：")
    print(threshold_df.to_string(index=False))

    # 新增：OOF阈值版四指标，作为主图默认
    oof_panel_df_threshold = compute_binary_panel_metrics_ovr_threshold(
        y_true_enc=y_trainval_enc,
        prob=oof_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        threshold_df=threshold_df,
        dataset_name="TrainVal_OOF_OVR_threshold",
    )
    save_csv(oof_panel_df_threshold, OUTPUT_DIR / "trainval_oof_target_metrics_panel_main3_ovr_threshold.csv")
    # 兼容旧名：默认主图使用阈值版
    save_csv(oof_panel_df_threshold, OUTPUT_DIR / "trainval_oof_target_metrics_panel_main3.csv")

    # 原始argmax四指标作为参考附图
    oof_panel_df_argmax = compute_binary_panel_metrics(
        y_true_enc=y_trainval_enc,
        y_pred_enc=oof_pred,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        dataset_name="TrainVal_OOF_argmax_reference",
    )
    save_csv(oof_panel_df_argmax, OUTPUT_DIR / "trainval_oof_target_metrics_panel_main3_argmax_reference.csv")

    print("\n📌 TrainVal OOF 每个主蛇种 one-vs-rest 指标（argmax参考）：")
    print(oof_species_metric_df_argmax[["蛇种", "AUC_one_vs_rest", "Sensitivity", "Specificity", "PPV", "NPV", "真实该蛇种样本数"]].to_string(index=False))
    print("\n📌 TrainVal OOF 每个主蛇种 one-vs-rest 指标（OOF阈值版，主图使用）：")
    print(oof_panel_df_threshold[["类别", "OVR阈值", "AUC_one_vs_rest", "Sensitivity", "Specificity", "PPV", "NPV", "真实阳性数", "预测阳性数"]].to_string(index=False))

    if "烙铁头" in class_names:
        luotietou_idx_oof = list(class_names).index("烙铁头")
        y_oof_luotietou_bin = (np.asarray(y_trainval_text) == "烙铁头").astype(int)
        oof_luotietou_score = oof_prob[:, luotietou_idx_oof]
        if len(np.unique(y_oof_luotietou_bin)) >= 2:
            oof_luotietou_auc = roc_auc_score(y_oof_luotietou_bin, oof_luotietou_score)
        else:
            oof_luotietou_auc = np.nan
        oof_luotietou_auc_df = pd.DataFrame([{
            "数据集": "TrainVal_OOF",
            "划分方式": "7:3外层划分后的训练/验证集内部三折OOF",
            "分数类型": "主模型烙铁头概率",
            "烙铁头AUC": oof_luotietou_auc,
            "烙铁头样本数": int(y_oof_luotietou_bin.sum()),
            "非烙铁头样本数": int((y_oof_luotietou_bin == 0).sum()),
            "TrainVal总样本数": int(len(y_oof_luotietou_bin)),
        }])
        save_csv(oof_luotietou_auc_df, OUTPUT_DIR / "trainval_oof_luotietou_auc_summary.csv")
        print("\n📌 TrainVal OOF烙铁头AUC专门汇总：")
        print(oof_luotietou_auc_df.to_string(index=False))

    oof_prob_df = pd.DataFrame(oof_prob, columns=[f"{c}概率" for c in class_names])
    oof_out = pd.concat([meta_trainval.reset_index(drop=True), oof_prob_df], axis=1)
    oof_out["预测类别_argmax"] = le.inverse_transform(oof_pred)
    oof_out["预测类别"] = oof_out["预测类别_argmax"]
    save_csv(oof_out, OUTPUT_DIR / "trainval_oof_predictions.csv")

    plot_roc_multiclass(
        y_true_enc=y_trainval_enc,
        prob=oof_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        title="Validation OOF ROC (strict, main species)",
        save_path_pdf=OUTPUT_DIR / "Figure_1A_Train_OOF_ROC.pdf",
        save_path_png=OUTPUT_DIR / "Figure_1A_Train_OOF_ROC.png",
    )

    plot_metric_panel(
        metric_df=oof_panel_df_threshold,
        title="Figure 1B Validation OOF Metrics (OOF-calibrated OVR thresholds)",
        save_path_pdf=OUTPUT_DIR / "Figure_1B_Train_OOF_Metrics.pdf",
        save_path_png=OUTPUT_DIR / "Figure_1B_Train_OOF_Metrics.png",
    )
    plot_metric_panel(
        metric_df=oof_panel_df_argmax,
        title="Supplementary Validation OOF Metrics (argmax reference)",
        save_path_pdf=OUTPUT_DIR / "Figure_1B_Train_OOF_Metrics_argmax_reference.pdf",
        save_path_png=OUTPUT_DIR / "Figure_1B_Train_OOF_Metrics_argmax_reference.png",
    )

    section("6. 用 Train/Validation 全量重训，严格评估 Test")
    trainval_pipe, X_trainval_trans = fit_feature_pipeline(X_trainval_raw, y_trainval_text, all_gene_names, all_gene_sources, CFG)
    X_test_trans = transform_feature_pipeline(trainval_pipe, X_test_raw)

    print("Train/Validation 全量特征流:")
    print(f"  原始特征: {trainval_pipe['n_input_genes']}")
    print(f"  低表达过滤后: {trainval_pipe['n_after_expr']}")
    print(f"  方差过滤后: {trainval_pipe['n_after_var']}")
    print(f"  判别筛选后: {trainval_pipe['n_after_disc']}")
    print(f"  PCA后: {trainval_pipe['n_after_pca']}")

    X_trainval_real, y_trainval_real_text = prepare_training_data_real_only(
        X_trainval_trans,
        y_trainval_text,
        stage_name="Train/Validation 全量训练集"
    )
    y_trainval_real_enc = le.transform(y_trainval_real_text)

    test_model = fit_mlp(
        X_trainval_real,
        y_trainval_real_enc,
        seed=SEED,
        n_classes=len(class_names),
        class_names=class_names,
        stage_name="Train_Validation_全量训练集",
    )
    test_prob = test_model.predict_proba(X_test_trans)
    test_prob = align_prob_columns(test_prob, test_model.classes_, class_indices)
    test_pred = test_prob.argmax(axis=1)

    test_acc = accuracy_score(y_test_enc, test_pred)
    test_f1 = f1_score(y_test_enc, test_pred, average="weighted")
    test_auc_w = safe_multiclass_auc(y_test_enc, test_prob, average="weighted")
    test_auc_m = safe_multiclass_auc(y_test_enc, test_prob, average="macro")

    print(f"Test Accuracy(argmax): {test_acc:.4f}")
    print(f"Test Weighted F1(argmax): {test_f1:.4f}")
    print(f"Test Weighted AUC: {test_auc_w:.4f}")
    print(f"Test Macro AUC: {test_auc_m:.4f}")

    test_metric_df = summarize_eval(y_test_enc, test_prob, class_names, "Test")
    save_csv(test_metric_df, OUTPUT_DIR / "test_metrics.csv")

    # Test argmax参考版
    test_species_metric_df_argmax = compute_per_species_ovr_metrics(
        y_true_enc=y_test_enc,
        y_pred_enc=test_pred,
        prob=test_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        dataset_name="Independent_Test_argmax",
        fold="Test",
    )
    save_csv(test_species_metric_df_argmax, OUTPUT_DIR / "test_per_species_metrics_main3_argmax_reference.csv")

    # Test 阈值版：严格使用 OOF 阈值，Test不参与阈值选择
    test_panel_df_threshold = compute_binary_panel_metrics_ovr_threshold(
        y_true_enc=y_test_enc,
        prob=test_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        threshold_df=threshold_df,
        dataset_name="Independent_Test_OVR_threshold",
    )
    save_csv(test_panel_df_threshold, OUTPUT_DIR / "test_target_metrics_panel_main3_ovr_threshold.csv")
    # 兼容旧名：默认主图使用阈值版
    save_csv(test_panel_df_threshold, OUTPUT_DIR / "test_target_metrics_panel_main3.csv")
    save_csv(test_panel_df_threshold.rename(columns={"类别": "蛇种", "真实阳性数": "真实该蛇种样本数", "真实阴性数": "真实非该蛇种样本数", "预测阳性数": "预测为该蛇种样本数"}), OUTPUT_DIR / "test_per_species_metrics_main3.csv")

    test_panel_df_argmax = compute_binary_panel_metrics(
        y_true_enc=y_test_enc,
        y_pred_enc=test_pred,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        dataset_name="Independent_Test_argmax_reference",
    )
    save_csv(test_panel_df_argmax, OUTPUT_DIR / "test_target_metrics_panel_main3_argmax_reference.csv")

    print("\n📌 独立测试集每个主蛇种 one-vs-rest 指标（argmax参考）：")
    print(test_species_metric_df_argmax[["蛇种", "AUC_one_vs_rest", "Sensitivity", "Specificity", "PPV", "NPV", "真实该蛇种样本数"]].to_string(index=False))
    print("\n📌 独立测试集每个主蛇种 one-vs-rest 指标（OOF阈值版，主图使用）：")
    print(test_panel_df_threshold[["类别", "OVR阈值", "AUC_one_vs_rest", "Sensitivity", "Specificity", "PPV", "NPV", "真实阳性数", "预测阳性数"]].to_string(index=False))

    if "烙铁头" in class_names:
        luotietou_idx_test = list(class_names).index("烙铁头")
        y_test_luotietou_bin = (np.asarray(y_test_text) == "烙铁头").astype(int)
        test_luotietou_score = test_prob[:, luotietou_idx_test]
        if len(np.unique(y_test_luotietou_bin)) >= 2:
            test_luotietou_auc = roc_auc_score(y_test_luotietou_bin, test_luotietou_score)
        else:
            test_luotietou_auc = np.nan
        test_luotietou_auc_df = pd.DataFrame([{
            "数据集": "Independent_Test",
            "划分方式": "7:3",
            "分数类型": "主模型烙铁头概率",
            "烙铁头AUC": test_luotietou_auc,
            "烙铁头样本数": int(y_test_luotietou_bin.sum()),
            "非烙铁头样本数": int((y_test_luotietou_bin == 0).sum()),
            "Test总样本数": int(len(y_test_luotietou_bin)),
        }])
        save_csv(test_luotietou_auc_df, OUTPUT_DIR / "test_luotietou_auc_summary.csv")
        print("\n📌 独立测试集烙铁头AUC专门汇总：")
        print(test_luotietou_auc_df.to_string(index=False))

    test_prob_df = pd.DataFrame(test_prob, columns=[f"{c}概率" for c in class_names])
    test_out = pd.concat([meta_test.reset_index(drop=True), test_prob_df], axis=1)
    test_out["预测类别_argmax"] = le.inverse_transform(test_pred)
    test_out["预测类别"] = test_out["预测类别_argmax"]
    save_csv(test_out, OUTPUT_DIR / "test_predictions.csv")

    with open(OUTPUT_DIR / "test_classification_report.txt", "w", encoding="utf-8") as f:
        f.write(classification_report(y_test_enc, test_pred, target_names=class_names))
    print(f"已保存: {OUTPUT_DIR / 'test_classification_report.txt'}")

    plot_roc_multiclass(
        y_true_enc=y_test_enc,
        prob=test_prob,
        class_names=class_names,
        target_class_names=CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]),
        title="Figure 2A Test ROC (strict, main species)",
        save_path_pdf=OUTPUT_DIR / "Figure_2A_Test_ROC.pdf",
        save_path_png=OUTPUT_DIR / "Figure_2A_Test_ROC.png",
    )

    plot_metric_panel(
        metric_df=test_panel_df_threshold,
        title="Figure 2B Independent Test Metrics (thresholds fixed from OOF)",
        save_path_pdf=OUTPUT_DIR / "Figure_2B_Test_Metrics.pdf",
        save_path_png=OUTPUT_DIR / "Figure_2B_Test_Metrics.png",
    )
    plot_metric_panel(
        metric_df=test_panel_df_argmax,
        title="Supplementary Independent Test Metrics (argmax reference)",
        save_path_pdf=OUTPUT_DIR / "Figure_2B_Test_Metrics_argmax_reference.pdf",
        save_path_png=OUTPUT_DIR / "Figure_2B_Test_Metrics_argmax_reference.png",
    )

    section("7. 用全部已知样本重训最终模型，未知样本仅输出蛇种")
    final_pipe, X_known_trans_all = fit_feature_pipeline(X_known_raw, y_known_text, all_gene_names, all_gene_sources, CFG)
    X_unknown_trans = transform_feature_pipeline(final_pipe, X_unknown_raw)

    print("最终模型特征流:")
    print(f"  原始特征: {final_pipe['n_input_genes']}")
    print(f"  低表达过滤后: {final_pipe['n_after_expr']}")
    print(f"  方差过滤后: {final_pipe['n_after_var']}")
    print(f"  判别筛选后: {final_pipe['n_after_disc']}")
    print(f"  PCA后: {final_pipe['n_after_pca']}")

    X_known_real_all, y_known_real_text = prepare_training_data_real_only(
        X_known_trans_all,
        y_known_text,
        stage_name="全部已知样本最终训练集"
    )
    y_known_real_enc = le.transform(y_known_real_text)

    final_model = fit_mlp(
        X_known_real_all,
        y_known_real_enc,
        seed=SEED,
        n_classes=len(class_names),
        class_names=class_names,
        stage_name="全部已知样本最终训练集",
    )

    # 关键：未知样本预测仍然使用原来的 argmax 蛇种概率，不应用 OOF阈值，不影响SHAP分组
    unknown_prob_full = final_model.predict_proba(X_unknown_trans)
    unknown_prob_full = align_prob_columns(unknown_prob_full, final_model.classes_, class_indices)

    snake_class_names = [c for c in CFG["target_snake_classes"] if c in class_names]
    snake_class_indices = [list(class_names).index(c) for c in snake_class_names]

    snake_prob = unknown_prob_full[:, snake_class_indices]
    snake_pred_local_idx = snake_prob.argmax(axis=1)
    unknown_pred_text = np.array([snake_class_names[i] for i in snake_pred_local_idx])
    unknown_conf = snake_prob.max(axis=1)

    snake_prob_sum = snake_prob.sum(axis=1, keepdims=True)
    snake_prob_norm = snake_prob / np.clip(snake_prob_sum, 1e-12, None)

    # ===== 旧版全局中心距离：保留到结果表，便于回溯，不再作为Figure1主展示距离 =====
    known_center = X_known_trans_all.mean(axis=0)
    known_dist = cdist(X_known_trans_all, known_center.reshape(1, -1), metric="euclidean").flatten()
    unknown_dist_global = cdist(X_unknown_trans, known_center.reshape(1, -1), metric="euclidean").flatten()
    novelty_threshold = np.percentile(known_dist, CFG["novelty_percentile"])
    is_outlier_global = unknown_dist_global > novelty_threshold

    # ===== 新版：按“预测蛇种”计算到对应类别中心的距离 =====
    class_center_info = compute_predicted_class_center_distance_info(
        X_known_trans_all=X_known_trans_all,
        y_known_text=y_known_text,
        X_unknown_trans=X_unknown_trans,
        unknown_pred_text=unknown_pred_text,
        snake_class_names=snake_class_names,
        percentile=CFG["novelty_percentile"],
    )
    pred_class_dist = class_center_info["predicted_class_distance"]
    pred_class_thr = class_center_info["predicted_class_threshold"]
    pred_class_outlier = class_center_info["predicted_class_is_outlier"]
    pred_center_label = class_center_info["predicted_center_label"]
    class_center_threshold_df = class_center_info["summary_df"]
    save_csv(class_center_threshold_df, OUTPUT_DIR / "unknown_predicted_class_center_distance_thresholds.csv")

    pred_result = unknown_meta[[
        "原始样本名", "标准化样本名", "分类", "病人", "病人名称来源"
    ]].copy()
    pred_result["预测蛇毒类型"] = unknown_pred_text
    pred_result["预测置信度"] = np.round(unknown_conf, 4)
    pred_result["是否疑似新蛇种"] = np.where(pred_class_outlier, "是", "否")
    pred_result["特征距离"] = np.round(pred_class_dist, 4)
    pred_result["疑似新蛇种阈值"] = np.round(pred_class_thr, 4)
    pred_result["距离对应类别"] = pred_center_label
    pred_result["距离度量说明"] = "到预测蛇种类别中心的欧氏距离"
    pred_result["全局已知中心距离"] = np.round(unknown_dist_global, 4)
    pred_result["全局新蛇种阈值"] = round(float(novelty_threshold), 4)
    pred_result["按全局中心是否疑似新蛇种"] = np.where(is_outlier_global, "是", "否")

    for i, cls in enumerate(class_names):
        pred_result[f"{cls}概率"] = np.round(unknown_prob_full[:, i], 4)

    for j, cls in enumerate(snake_class_names):
        pred_result[f"{cls}概率_蛇种归一化"] = np.round(snake_prob_norm[:, j], 4)

    if "健康人" in class_names:
        health_idx = list(class_names).index("健康人")
        health_prob = unknown_prob_full[:, health_idx]
        pred_result["健康人概率"] = np.round(health_prob, 4)
        pred_result["是否偏健康背景"] = np.where(
            health_prob > snake_prob.max(axis=1),
            "是",
            "否"
        )
    else:
        pred_result["健康人概率"] = 0.0
        pred_result["是否偏健康背景"] = "否"

    pred_result = unify_patient_prediction(pred_result)
    save_csv(pred_result, OUTPUT_DIR / "unknown_predictions_sample_level.csv")

    patient_level_cols = [f"{c}概率_蛇种归一化" for c in snake_class_names]
    raw_prob_cols = [f"{c}概率" for c in class_names if f"{c}概率" in pred_result.columns]

    patient_agg_dict = {col: "mean" for col in patient_level_cols}
    for col in raw_prob_cols:
        patient_agg_dict[col] = "mean"
    if "健康人概率" in pred_result.columns:
        patient_agg_dict["健康人概率"] = "mean"
    if "特征距离" in pred_result.columns:
        patient_agg_dict["特征距离"] = "mean"

    patient_level = (
        pred_result.groupby(["病人", "病人名称来源"], as_index=False)
        .agg(patient_agg_dict)
    )

    patient_info_agg = {
        "样本数": ("原始样本名", "count"),
        "病人级统一预测类型": ("病人级统一预测类型", "first"),
        "病人级统一预测置信度": ("病人级统一预测置信度", "first"),
        "是否偏健康背景": ("是否偏健康背景", "first"),
        "是否疑似新蛇种": ("是否疑似新蛇种", "first"),
        "疑似新蛇种阈值": ("疑似新蛇种阈值", "first"),
    }
    for extra_col in [
        "病人级健康加权概率",
        "病人级新蛇种加权占比",
        "病人级最大类加权占比",
        "病人级样本一致率",
        "病人级融合方式",
    ]:
        if extra_col in pred_result.columns:
            patient_info_agg[extra_col] = (extra_col, "first")

    patient_info_first = (
        pred_result.groupby(["病人", "病人名称来源"], as_index=False)
        .agg(**patient_info_agg)
    )

    patient_level = patient_level.merge(
        patient_info_first,
        on=["病人", "病人名称来源"],
        how="left"
    )
    save_csv(patient_level, OUTPUT_DIR / "unknown_predictions_patient_level.csv")

    print("\n未知样本预测预览:")
    print(pred_result.head(10))
    print("\n未知样本预测分布（统一后）：")
    print(pred_result["预测蛇毒类型"].value_counts())
    print("\n偏健康背景样本数:")
    print((pred_result["是否偏健康背景"] == "是").sum())
    print(f"\n按预测蛇种类别中心判断的疑似新蛇种数量: {int(pred_class_outlier.sum())}")
    print(f"按全局中心判断的疑似新蛇种数量: {int(is_outlier_global.sum())}")
    print(f"全局中心疑似新蛇种阈值(基于已知分布 {CFG['novelty_percentile']} 分位): {novelty_threshold:.4f}")
    if len(class_center_threshold_df) > 0:
        print("按预测蛇种计算的类别中心距离阈值：")
        print(class_center_threshold_df.to_string(index=False))

    section("8. SHAP 解释（输入空间与训练一致）")
    shap_results = calculate_shap_analysis_single_model(
        model=final_model,
        le=le,
        X_background_trans=X_known_trans_all,
        X_unknown_trans=X_unknown_trans,
        pred_classes_unknown=pred_result["预测蛇毒类型"].values,
        pca=final_pipe["pca"],
        selected_gene_names=final_pipe["selected_gene_names"],
        top_n=CFG["shap_top_n"],
        nsamples=CFG["shap_nsamples"],
        background_max=CFG["shap_background_max"],
    )

    for idx in range(min(len(shap_results["sample_gene_detail"]), len(pred_result))):
        shap_results["sample_gene_detail"][idx]["原始样本名"] = pred_result.iloc[idx]["原始样本名"]
        shap_results["sample_gene_detail"][idx]["标准化样本名"] = pred_result.iloc[idx]["标准化样本名"]
        shap_results["sample_gene_detail"][idx]["病人"] = pred_result.iloc[idx]["病人"]
        shap_results["sample_gene_detail"][idx]["预测蛇毒类型"] = pred_result.iloc[idx]["预测蛇毒类型"]

    gene_xlsx = OUTPUT_DIR / "各毒蛇类型正_负调控Top50原始基因.xlsx"
    with pd.ExcelWriter(gene_xlsx, engine="openpyxl") as writer:
        for snake_type, gene_df in shap_results["snake_positive_genes"].items():
            gene_df.to_excel(writer, sheet_name=f"{snake_type}_正调控基因", index=False)
        for snake_type, gene_df in shap_results["snake_negative_genes"].items():
            gene_df.to_excel(writer, sheet_name=f"{snake_type}_负调控基因", index=False)
    print(f"已保存: {gene_xlsx}")

    section("9. 生成论文总图所需数据")
    known_df_pca, unknown_df_pca = make_pca_vis_df(
        X_known_trans_all=X_known_trans_all,
        y_known_text=y_known_text,
        X_unknown_trans=X_unknown_trans,
        pred_result=pred_result
    )

    heatmap_df, final_ranked_gene_df = build_top_heatmap_df(
        pipe=final_pipe,
        X_known_raw=X_known_raw,
        y_known_text=y_known_text,
        shap_results=shap_results,
        top_n=CFG["paper_heatmap_top_n"]
    )
    save_csv(final_ranked_gene_df, OUTPUT_DIR / "final_model_ranked_genes_for_heatmap.csv")
    if not heatmap_df.empty:
        save_csv(heatmap_df.reset_index().rename(columns={"index": "原始基因名"}), OUTPUT_DIR / "paper_heatmap_matrix.csv")

        heatmap_display_cols = [
            c for c in CFG.get("paper_display_classes_with_healthy", ["健康人"] + CFG.get("paper_main_snake_classes", CFG["target_snake_classes"]))
            if c in heatmap_df.columns
        ]
        if len(heatmap_display_cols) > 0:
            heatmap_display_df = heatmap_df.loc[:, heatmap_display_cols].copy()
            save_csv(
                heatmap_display_df.reset_index().rename(columns={"index": "原始基因名"}),
                OUTPUT_DIR / "paper_heatmap_matrix_main3_with_healthy.csv"
            )

    section("10. 生成论文级排版总图")
    # ===== 新增：合并 OOF + Test 用于总混淆矩阵 =====
    y_all_enc = np.concatenate([y_trainval_enc, y_test_enc])
    all_prob = np.vstack([oof_prob, test_prob])
    print(f"📌 合并混淆矩阵数据：OOF({len(y_trainval_enc)}) + Test({len(y_test_enc)}) = 总样本({len(y_all_enc)})")


    build_paper_figure_1(
        out_path_png=OUTPUT_DIR / "Paper_Figure_1.png",
        out_path_pdf=OUTPUT_DIR / "Paper_Figure_1.pdf",
        y_trainval_enc=y_trainval_enc,
        oof_prob=oof_prob,
        y_test_enc=y_test_enc,
        test_prob=test_prob,
        test_pred=test_pred,
        class_names=class_names,
        known_df=known_df_pca,
        unknown_df=unknown_df_pca,
        pred_result=pred_result,
        feature_freq_df=feature_freq_df,
        final_pipe=final_pipe,
    )

    build_paper_figure_2(
        out_path_png=OUTPUT_DIR / "Paper_Figure_2.png",
        out_path_pdf=OUTPUT_DIR / "Paper_Figure_2.pdf",
        oof_panel_df=oof_panel_df_threshold,
        test_panel_df=test_panel_df_threshold,
        shap_results=shap_results,
        heatmap_df=heatmap_df,
        class_names=class_names,
        y_all_enc=y_all_enc,
        all_prob=all_prob,
    )

    # Paper Figure 3：两套四指标面板单独整页（A=Train OOF，B=Independent Test）
    build_paper_figure_3(
        out_path_png=OUTPUT_DIR / "Paper_Figure_3.png",
        out_path_pdf=OUTPUT_DIR / "Paper_Figure_3.pdf",
        oof_panel_df=oof_panel_df_threshold,
        test_panel_df=test_panel_df_threshold,
    )

    section("11. 保存最终模型信息")
    final_info = {
        "seed": SEED,
        "config": CFG,
        "classes": class_names.tolist(),
        "unknown_final_output_classes": snake_class_names,
        "final_selected_gene_count_before_pca": len(final_pipe["selected_gene_names"]),
        "final_pca_dim": int(final_pipe["n_after_pca"]),
        "test_accuracy_argmax": float(test_acc),
        "test_weighted_f1_argmax": float(test_f1),
        "test_weighted_auc_ovr": None if pd.isna(test_auc_w) else float(test_auc_w),
        "test_macro_auc_ovr": None if pd.isna(test_auc_m) else float(test_auc_m),
        "novelty_threshold": float(novelty_threshold),
        "unknown_distance_note": "Figure1中的Confidence vs Distance已改为：未知样本到其预测蛇种类别中心的距离；全局中心距离仅保留在结果表中。",
        "predicted_class_center_threshold_table": class_center_threshold_df.to_dict(orient="records"),
        "ovr_threshold_note": "OOF阈值只用于OOF/Test四指标图和表；不改变未知预测和SHAP。",
        "ovr_threshold_table": threshold_df.to_dict(orient="records"),
    }
    save_json(final_info, OUTPUT_DIR / "final_model_info.json")

    selected_gene_df = pd.DataFrame({
        "排序": np.arange(1, len(final_pipe["selected_gene_names"]) + 1),
        "基因": final_pipe["selected_gene_names"],
        "来源": final_pipe["selected_gene_sources"],
        "最终判别分数": final_pipe["selected_gene_disc_scores"],
    })
    save_csv(selected_gene_df, OUTPUT_DIR / "final_selected_genes_before_pca.csv")

    section("12. 已保存文件")
    print("aligned_label_table.csv")
    print("outer_split_membership_7to3.csv")
    print("cv_fold_summary.csv")
    print("cv_fold_per_species_metrics_main3.csv")
    print("cv_fold_per_species_metrics_main3_argmax.csv")
    print("cv_fold_per_species_metrics_main3_summary.csv")
    print("cv_feature_frequency.csv")
    print("trainval_oof_metrics.csv")
    print("trainval_oof_predictions.csv")
    print("ovr_thresholds_from_trainval_oof.csv")
    print("ovr_threshold_candidates_from_trainval_oof.csv")
    print("trainval_oof_target_metrics_panel_main3.csv  # 阈值版，主图使用")
    print("trainval_oof_target_metrics_panel_main3_ovr_threshold.csv")
    print("trainval_oof_target_metrics_panel_main3_argmax_reference.csv  # 附图参考")
    print("Figure_1A_Train_OOF_ROC.pdf/png/svg")
    print("Figure_1B_Train_OOF_Metrics.pdf/png/svg  # 阈值版，主图使用")
    print("Figure_1B_Train_OOF_Metrics_argmax_reference.pdf/png/svg  # 附图参考")
    print("test_metrics.csv")
    print("test_predictions.csv")
    print("test_classification_report.txt")
    print("test_target_metrics_panel_main3.csv  # 阈值版，主图使用")
    print("test_target_metrics_panel_main3_ovr_threshold.csv")
    print("test_target_metrics_panel_main3_argmax_reference.csv  # 附图参考")
    print("test_per_species_metrics_main3.csv  # 阈值版")
    print("test_per_species_metrics_main3_argmax_reference.csv")
    print("Figure_2A_Test_ROC.pdf/png/svg")
    print("Figure_2B_Test_Metrics.pdf/png/svg  # 阈值版，主图使用")
    print("Figure_2B_Test_Metrics_argmax_reference.pdf/png/svg  # 附图参考")
    print("unknown_predictions_sample_level.csv  # 未知预测不受阈值影响")
    print("unknown_predictions_patient_level.csv  # 未知预测不受阈值影响")
    print("各毒蛇类型正_负调控Top50原始基因.xlsx  # SHAP不受阈值影响")
    print("paper_heatmap_matrix.csv")
    print("paper_heatmap_matrix_main3_with_healthy.csv")
    print("final_model_ranked_genes_for_heatmap.csv")
    print("Paper_Figure_1.pdf/png/svg  # A/B为箱线图占位，C-H按最终大图顺序：PCA方差/PCA投影/置信度距离/OOF ROC/Test ROC/来源饼图")
    print("Paper_Figure_2.pdf/png/svg  # A=SHAP，B=热图，C=混淆矩阵，D=预测饼图占位，E=火山图占位")
    print("Paper_Figure_2_TrainOOF_Metrics_Standalone.pdf/png/svg  # 四指标单独导出，不进整页图")
    print("Paper_Figure_2_Test_Metrics_Standalone.pdf/png/svg  # 四指标单独导出，不进整页图")
    print("Paper_Figure_2_A_SHAP_Narrow.pdf/png/svg")
    print("Paper_Figure_2_B_Heatmap_Narrow.pdf/png/svg")
    print("Paper_Figure_2_C_Confusion_Matrix.pdf/png/svg  # 原Figure 1G移入Figure 2C")
    print("Paper_Figure_3.pdf/png/svg  # A=Train OOF四指标，B=Test四指标，整页单独成图")
    print("final_model_info.json")
    print("final_selected_genes_before_pca.csv")
    print(f"\n全部完成。输出目录: {OUTPUT_DIR}")

if __name__ == "__main__":
    main()


