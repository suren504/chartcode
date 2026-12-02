"""Render the top ten qualifying NBA lineups using local site assets."""
import argparse
import json
import unicodedata
from pathlib import Path
from statistics import median

from PIL import Image, ImageColor, ImageDraw, ImageFont


def load_rankings(root):
    teams = {}
    for filename, opponent in [('lineup.json', False), ('lineupopponent.json', True)]:
        rows = json.loads((root / filename).read_text(encoding='utf-8-sig'))['multi_row_table_data']
        for row in rows:
            ids = row['EntityId'].split('-')
            if len(set(ids)) != 5 or len(ids) != 5:
                continue
            off, defense = row['OffPoss'], row['DefPoss']
            if min(off, defense) < 100:
                continue
            scored, allowed = row.get('Points', 0), row.get('OpponentPoints', 0)
            if opponent:
                scored, allowed, off, defense = allowed, scored, defense, off
            attack = 100 * scored / off
            stop = 100 * allowed / defense
            teams.setdefault((row['TeamId'], tuple(ids)), (row, (attack, stop, attack - stop)))
    return sorted(teams.values(), key=lambda entry: -entry[1][2])


def render(root, output, worst=False):
    rankings = load_rankings(root)
    top = rankings[-10:][::-1] if worst else rankings[:10]
    assets = root / 'nba_site/static/nba'
    palette = json.loads((root / 'nba_site/src/lib/data/teamcolor.json').read_text(encoding='utf-8-sig'))
    colors = {team['team_id']: team['team_color'] for team in palette}
    background = ImageColor.getrgb('#F2F3F4')
    image = Image.new('RGB', (1320, 216 + 116 * len(top)), background)
    draw = ImageDraw.Draw(image)
    ink = '#192526'
    def heading_font(size, bold=False):
        return ImageFont.truetype('msyhbd.ttc' if bold else 'msyh.ttc', size)

    def font(size, bold=False):
        return ImageFont.truetype('consolab.ttf' if bold else 'consola.ttf', size)

    def label(x, y, value, face, color=ink, anchor='mm'):
        draw.text((x, y), value, font=face, fill=color, anchor=anchor)

    def paste_asset(path, center, box):
        with Image.open(path) as source:
            art = source.convert('RGBA')
        bounds = art.getchannel('A').getbbox()
        if bounds:
            art = art.crop(bounds)
        art.thumbnail(box, Image.Resampling.LANCZOS)
        image.paste(art, (center[0] - art.width // 2, center[1] - art.height // 2), art)
        return art.width

    title = '最差五人组' if worst else '最佳五人组'
    label(image.width / 2, 55, 'NBA2026-27常规赛' + title, heading_font(53, True))
    subtitle = [('攻防回合至少100/制作：', heading_font(25), '#525e60'),
                ('俗人罢了', heading_font(33, True), ink),
                ('/2026/12/01', heading_font(25), '#525e60')]
    x = (image.width - sum(draw.textlength(t, font=f) for t, f, _ in subtitle)) / 2
    for part, face, color in subtitle:
        label(x, 119, part, face, color, 'lm')
        x += draw.textlength(part, font=face)
    centers = [70, 170, 474, 813, 1003, 1193]
    header_face = heading_font(24, True)
    for x, title in zip(centers, ['排名', '球队', '球员靓照', '进攻效率', '防守效率', '净效率']):
        label(x, 181, title, header_face)
    columns = [[values[c] for _, values in top] for c in range(3)]
    for pos, (row, values) in enumerate(top):
        y = 208 + 116 * pos
        label(70, y + 56, f'#{pos + 1}', font(33, True))
        paste_asset(assets / 'logo' / (row['TeamId'] + '.webp'), (175, y + 55), (82, 78))
        team_color = colors[row['TeamId']]
        rgb = [channel / 255 for channel in ImageColor.getrgb(team_color)]
        linear = [s / 12.92 if s <= 0.03928 else ((s + 0.055) / 1.055) ** 2.4 for s in rgb]
        light = sum(a*b for a, b in zip(linear, (0.2126, 0.7152, 0.0722))) > 0.5
        names = []
        for full in row['Name'].split(', '):
            first, surname = full.split(' ', 1)
            plain = ''.join(c for c in unicodedata.normalize('NFD', surname) if not unicodedata.combining(c))
            names.append(f'{first[0]}·{plain}')
        players = list(zip(row['EntityId'].split('-'), names, strict=True))
        for i, (pid, _) in enumerate(players):
            x = 282 + 96 * i
            width = paste_asset(assets / 'headshot' / (pid + '.webp'), (x, y + 55), (145, 100))
            left = x - width // 2
            draw.rectangle((left, y+96, left+width-1, y+113), fill=team_color)
        for i, (_, name) in enumerate(players):
            x = 282 + 96 * i
            size = 16
            while draw.textlength(name, font=font(size, True)) > 92:
                size -= 1
            label(x, y+105, name, font(size, True), '#1a1a2e' if light else '#fffaf0')
        for c, (x, value) in enumerate(zip(centers[3:], values)):
            column = columns[c]
            middle = median(column)
            span = max(column)-middle if value > middle else middle-min(column)
            strength = abs(value-middle)/span if span else 0
            good = value < middle if c == 1 else value > middle
            endpoint = ImageColor.getrgb('#DAEBE1' if good else '#F6DFDE')
            fill = tuple(round(base + strength*(v-base)) for base, v in zip(background, endpoint))
            draw.rectangle((x-95, y, x+94, y+115), fill=fill)
            label(x, y+55, format(value, '+.1f' if c == 2 else '.1f'), font(33, c == 2))
    image.save(output, 'PNG')
    print(f'{len(rankings)} eligible, {len(top)} displayed: {output}')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=Path('D:/nba'))
    parser.add_argument('--output', type=Path)
    parser.add_argument('--worst', action='store_true', help='Render the lowest net ratings first.')
    args = parser.parse_args()
    filename = 'nba_worst_lineups.png' if args.worst else 'nba_best_lineups.png'
    render(args.root, args.output or args.root / filename, args.worst)
