"""使用同目录的教练头像绘制球队挑战散点图。"""

import argparse
import json
import sys
from pathlib import Path

from 绘图组件 import render_python

HERE = Path(__file__).resolve().parent
HEADING = {"axisPadding": 0.10, "title": 48, "subtitle": 22, "titleBold": True, "subtitleBold": True,
           "titleColor": "#2C3E50", "subtitleColor": "#566473"}


def render_challenges(source):
    data = json.loads(source.read_text(encoding="utf-8-sig")) if source else json.load(sys.stdin)
    date = data.get("asOf")
    credit = "制作：俗人罢了｜数据：NBA官网"
    chart = {
        "title": "NBA2026-27常规赛球队挑战次数VS成功率",
        "subtitle": f"截至{date}｜{credit}" if date else credit,
        "xAxis": {"label": "挑战次数（次）"},
        "yAxis": {"label": "挑战成功率（%）"},
        "reference": "mean", "logoSize": 84, "backgroundColor": "#F2F3F4",
        "quadrants": {"topLeft": "保守但有效", "topRight": "挑战之神",
                      "bottomLeft": "挑战之鬼", "bottomRight": "又菜又爱挑"},
        "quadrantColors": {"topRight": "#1A8044", "bottomLeft": "#C93A32"},
        **data,
    }
    for point in chart["points"]:
        attempts, wins = point["attempts"], point["wins"]
        if attempts <= 0 or not 0 <= wins <= attempts:
            raise ValueError(f"{point['team']} 的挑战次数或成功次数无效")
        # 头像中心使用真实坐标，允许重叠。
        point.update(x=attempts, y=100 * wins / attempts, logo=f"教练/{point['team']}.png")
    render_python(chart, HERE, HERE / f"{chart['title']}.png", heading=HEADING)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, nargs="?", help="挑战数据 JSON 路径，省略时读取标准输入")
    render_challenges(parser.parse_args().source)
