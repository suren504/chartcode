import AppKit
import CoreFoundation
import Foundation

// 队标始终以原始数据坐标为中心，重叠时按输入顺序叠放。
struct Axis: Decodable {
    let label: String
    let low: String?, high: String?
    let reverse: Bool?
    let limits: [Double]?
    let percent: Bool?
}

struct Point: Decodable {
    struct Label: Decodable {
        enum Side: String, Decodable { case above, below }

        let text: String, color: String
        let side: Side
        let offsetX: Double?
        let gap: Double?
    }

    let team: String
    let attempts: Int, wins: Int
    var x: Double { Double(attempts) }
    var y: Double { 100 * Double(wins) / Double(attempts) }
    var logo: String? { "教练/\(team).png" }
    let label: Label?
}

struct Chart: Decodable {
    enum Reference: String, Decodable { case median, mean, zero }

    struct Connection: Decodable {
        let pointIndices: [Int]
        let color: String
    }

    let title: String
    let subtitle: String?
    let subtitleEmphasis: String?
    let xAxis: Axis, yAxis: Axis
    let points: [Point]
    let connections: [Connection]?
    let quadrants: [String: String]?
    let quadrantColors: [String: String]?
    let quadrantOffsetsX: [String: Double]?
    let backgroundColor: String?
    let backgroundImage: String?
    let reference: Reference?
    let logoSize: Double?
    let dotSize: Double?
}

struct ChartError: LocalizedError {
    let message: String
    var errorDescription: String? { message }
}

func domain(_ axis: Axis, _ values: [Double], paddingRatio: Double) throws -> ClosedRange<Double> {
    let minimum = values.min()!, maximum = values.max()!
    if let limits = axis.limits {
        guard limits.count == 2, limits[0] < limits[1], limits[0] <= minimum, limits[1] >= maximum else {
            throw ChartError(message: "坐标范围须由两个递增的数值组成，并包含所有数据点")
        }
        return limits[0]...limits[1]
    }
    let padding = maximum > minimum ? (maximum - minimum) * paddingRatio : max(1, abs(minimum) * 0.05)
    return (minimum - padding)...(maximum + padding)
}

func fraction(_ value: Double, _ range: ClosedRange<Double>, _ reverse: Bool?) -> Double {
    let part = (value - range.lowerBound) / (range.upperBound - range.lowerBound)
    return reverse == true ? 1 - part : part
}

func ticks(_ range: ClosedRange<Double>) -> [Double] {
    let target = (range.upperBound - range.lowerBound) / 6
    let magnitude = pow(10, floor(log10(target)))
    let step = [1.0, 2, 2.5, 5, 10].map { $0 * magnitude }.first { $0 >= target } ?? magnitude * 10
    let first = ceil(range.lowerBound / step) * step
    return (0...6).map { first + Double($0) * step }.filter { $0 <= range.upperBound + step * 1e-9 }
}

func tickLabel(_ value: Double, axis: Axis) -> String {
    let tick = value == 0 ? 0 : value
    if axis.percent == true {
        return String(format: "%g%%", tick * 100)
    }
    return String(format: "%g", tick)
}

func median(_ values: [Double]) -> Double {
    let sorted = values.sorted(), mid = sorted.count / 2
    return sorted.count.isMultiple(of: 2) ? (sorted[mid - 1] + sorted[mid]) / 2 : sorted[mid]
}

func axisTitle(_ axis: Axis, name: String) throws -> String {
    let label = axis.label.trimmingCharacters(in: .whitespacesAndNewlines)
    let low = axis.low?.trimmingCharacters(in: .whitespacesAndNewlines) ?? ""
    let high = axis.high?.trimmingCharacters(in: .whitespacesAndNewlines) ?? ""
    if !label.isEmpty, axis.low == nil, axis.high == nil { return label }
    guard !label.isEmpty, !low.isEmpty, !high.isEmpty else {
        throw ChartError(message: "\(name) 须填写轴名称 label 和两端文案 low、high")
    }
    return "<——\(low)  \(label)  \(high)——>"
}

func render(_ chart: Chart, assets: URL, output: URL) throws {
    guard !chart.points.isEmpty else { throw ChartError(message: "至少需要一个数据点") }
    let xTitle = try axisTitle(chart.xAxis, name: "X 轴")
    let yTitle = try axisTitle(chart.yAxis, name: "Y 轴")
    guard let quadrants = chart.quadrants, ["topRight", "bottomLeft"].allSatisfy({ key in
        guard let label = quadrants[key] else { return false }
        return !label.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty
    }) else {
        throw ChartError(message: "quadrants 须填写右上角 topRight 和左下角 bottomLeft 的文案")
    }
    let logoSize = chart.logoSize ?? 80
    guard (1...200).contains(logoSize) else { throw ChartError(message: "logoSize 须在 1 到 200 之间") }
    let dotSize = chart.dotSize ?? 10
    guard (1...200).contains(dotSize) else { throw ChartError(message: "dotSize 须在 1 到 200 之间") }
    let heading = chartStyle
    guard let padding = heading["axisPadding"] as? Double, (0...1).contains(padding) else {
        throw ChartError(message: "样式.json 的 axisPadding 须在 0 到 1 之间")
    }
    let xs = chart.points.map(\.x), ys = chart.points.map(\.y)
    let xDomain = try domain(chart.xAxis, xs, paddingRatio: padding)
    let yDomain = try domain(chart.yAxis, ys, paddingRatio: padding)
    if chart.reference == .zero, !xDomain.contains(0) || !yDomain.contains(0) {
        throw ChartError(message: "使用零值参考线时，两轴范围须包含 0")
    }
    func loadImage(_ path: String) throws -> NSImage {
        let url = assets.appendingPathComponent(path)
        guard let image = NSImage(contentsOf: url), image.size.width > 0, image.size.height > 0 else {
            throw ChartError(message: "无法读取素材：\(path)")
        }
        return image
    }
    let logos = try chart.points.map { try $0.logo.map(loadImage) }
    let background = try chart.backgroundImage.map(loadImage)
    let width = 1600.0, height = 1200.0, scale = 1.0
    let plot = CGRect(x: 116, y: 143, width: 1436, height: 958)
    let bitmap = NSBitmapImageRep(bitmapDataPlanes: nil, pixelsWide: Int(width * scale),
                                 pixelsHigh: Int(height * scale), bitsPerSample: 8, samplesPerPixel: 4,
                                 hasAlpha: true, isPlanar: false, colorSpaceName: .deviceRGB,
                                 bytesPerRow: 0, bitsPerPixel: 0)!
    let context = NSGraphicsContext(bitmapImageRep: bitmap)!.cgContext
    context.translateBy(x: 0, y: height * scale)
    context.scaleBy(x: scale, y: -scale)
    NSGraphicsContext.current = NSGraphicsContext(cgContext: context, flipped: true)
    func color(_ r: Double, _ g: Double, _ b: Double, _ alpha: Double = 1) -> NSColor {
        NSColor(srgbRed: r / 255, green: g / 255, blue: b / 255, alpha: alpha)
    }
    let ink = color(44, 62, 80), soft = color(86, 100, 115)
    func hexColor(_ value: String?) -> NSColor? {
        guard let value, value.count == 7, value.hasPrefix("#"),
              let rgb = UInt32(value.dropFirst(), radix: 16) else { return nil }
        return color(Double((rgb >> 16) & 255), Double((rgb >> 8) & 255), Double(rgb & 255))
    }
    guard let paper = hexColor(chart.backgroundColor ?? "#FFFAF0") else {
        throw ChartError(message: "背景颜色须为 #RRGGBB")
    }
    guard let titleSize = heading["title"] as? Double, let subtitleSize = heading["subtitle"] as? Double,
          let titleBold = heading["titleBold"] as? Bool, let subtitleBold = heading["subtitleBold"] as? Bool,
          let titleColor = hexColor(heading["titleColor"] as? String),
          let subtitleColor = hexColor(heading["subtitleColor"] as? String) else {
        throw ChartError(message: "样式.json 缺少有效的标题样式")
    }
    let quadrantColors = try (chart.quadrantColors ?? [:]).mapValues { value in
        guard let tint = hexColor(value) else { throw ChartError(message: "象限颜色须为 #RRGGBB") }
        return tint
    }
    let grid = background == nil ? color(230, 226, 217) : color(44, 62, 80, 0.14)
    let guide = color(114, 120, 119)
    context.setFillColor(paper.cgColor)
    context.fill(CGRect(x: 0, y: 0, width: width, height: height))
    if let background {
        let tile = background.size
        for tileY in stride(from: 0.0, to: height, by: tile.height) {
            for tileX in stride(from: 0.0, to: width, by: tile.width) {
                background.draw(in: CGRect(x: tileX, y: tileY, width: tile.width, height: tile.height),
                                from: .zero, operation: .sourceOver, fraction: 1, respectFlipped: true,
                                hints: [.interpolation: NSImageInterpolation.high])
            }
        }
    }

    func font(_ size: Double, _ bold: Bool) -> NSFont {
        let primary = NSFont(name: bold ? "Menlo-Bold" : "Menlo-Regular", size: size)!
        let names = bold ? ["PingFangSC-Semibold", "MicrosoftYaHei-Bold"] : ["PingFangSC-Regular", "MicrosoftYaHei"]
        let cjk = names.compactMap { NSFont(name: $0, size: size)?.fontDescriptor }
        return NSFont(descriptor: primary.fontDescriptor.addingAttributes([.cascadeList: cjk]), size: size)!
    }
    func text(_ label: String, _ x: Double, _ y: Double, _ size: Double,
              _ fill: NSColor, bold: Bool = false, align: Double = 0, maxWidth: Double? = nil,
              verticalAlign: Double = 0, emphasis: String? = nil) {
        guard !label.isEmpty else { return }
        let emphasisRange = emphasis.map { (label as NSString).range(of: $0) }
        func styledText(_ pointSize: Double) -> NSAttributedString {
            let attributes: [NSAttributedString.Key: Any] = [.font: font(pointSize, bold), .foregroundColor: fill]
            guard let range = emphasisRange, range.location != NSNotFound, range.length > 0 else {
                return NSAttributedString(string: label, attributes: attributes)
            }
            let string = NSMutableAttributedString(string: label, attributes: attributes)
            string.addAttributes([.font: font(pointSize * 1.3, true), .strokeWidth: -2, .strokeColor: fill], range: range)
            return string
        }
        var string = styledText(size)
        var bounds = string.size()
        if let maxWidth, bounds.width > maxWidth {
            string = styledText(max(1, size * maxWidth / bounds.width))
            bounds = string.size()
        }
        string.draw(at: CGPoint(x: x - align * bounds.width, y: y - verticalAlign * bounds.height))
    }
    func line(_ start: CGPoint, _ end: CGPoint, _ fill: NSColor, dashed: Bool = false) {
        context.saveGState()
        context.setStrokeColor(fill.cgColor)
        context.setLineWidth(dashed ? 1.45 : 0.85)
        if dashed { context.setLineDash(phase: 0, lengths: [6, 7]) }
        context.move(to: start)
        context.addLine(to: end)
        context.strokePath()
        context.restoreGState()
    }
    func x(_ value: Double) -> Double { plot.minX + plot.width * fraction(value, xDomain, chart.xAxis.reverse) }
    func y(_ value: Double) -> Double { plot.maxY - plot.height * fraction(value, yDomain, chart.yAxis.reverse) }
    func position(_ point: Point) -> CGPoint { CGPoint(x: x(point.x), y: y(point.y)) }
    func referenceValue(_ values: [Double]) -> Double {
        switch chart.reference {
        case .zero: return 0
        case .mean: return values.reduce(0, +) / Double(values.count)
        case .median, nil: return median(values)
        }
    }
    let midX = x(referenceValue(xs)), midY = y(referenceValue(ys))
    for tick in ticks(xDomain) {
        let value = x(tick)
        line(CGPoint(x: value, y: plot.minY), CGPoint(x: value, y: plot.maxY), grid)
        text(tickLabel(tick, axis: chart.xAxis), value, plot.maxY + 6, 17, soft, align: 0.5)
    }
    for tick in ticks(yDomain) {
        let value = y(tick)
        line(CGPoint(x: plot.minX, y: value), CGPoint(x: plot.maxX, y: value), grid)
        text(tickLabel(tick, axis: chart.yAxis), plot.minX - 10, value - 10, 17, soft, align: 1)
    }
    line(CGPoint(x: midX, y: plot.minY), CGPoint(x: midX, y: plot.maxY), guide, dashed: true)
    line(CGPoint(x: plot.minX, y: midY), CGPoint(x: plot.maxX, y: midY), guide, dashed: true)
    for connection in chart.connections ?? [] {
        guard connection.pointIndices.count >= 2,
              connection.pointIndices.allSatisfy(chart.points.indices.contains) else {
            throw ChartError(message: "折线须引用至少两个有效的点位索引（从 0 开始）")
        }
        guard let tint = hexColor(connection.color) else { throw ChartError(message: "折线颜色须为 #RRGGBB") }
        let vertices = connection.pointIndices.map { position(chart.points[$0]) }
        // 先画折线，再按原顺序绘制头像和队标。
        context.saveGState()
        context.setStrokeColor(tint.cgColor)
        context.setLineWidth(1.6)
        context.setLineCap(.round)
        context.setLineJoin(.round)
        context.addLines(between: vertices)
        context.strokePath()
        context.restoreGState()
    }
    for (point, logo) in zip(chart.points, logos) {
        let p = position(point)
        let halfHeight: Double
        if let logo {
            let factor = logoSize / max(logo.size.width, logo.size.height)
            let w = logo.size.width * factor, h = logo.size.height * factor
            halfHeight = h / 2
            logo.draw(in: CGRect(x: p.x - w / 2, y: p.y - halfHeight, width: w, height: h),
                      from: .zero, operation: .sourceOver, fraction: 1, respectFlipped: true,
                      hints: [.interpolation: NSImageInterpolation.high])
        } else {
            halfHeight = dotSize / 2
            context.setFillColor(ink.cgColor)
            context.fillEllipse(in: CGRect(x: p.x - halfHeight, y: p.y - halfHeight,
                                           width: dotSize, height: dotSize))
        }
        if let label = point.label {
            guard let tint = hexColor(label.color) else { throw ChartError(message: "点位标注颜色须为 #RRGGBB") }
            let gap = halfHeight + (label.gap ?? 7)
            let above = label.side == .above
            text(label.text, p.x + (label.offsetX ?? 0), p.y + (above ? -gap : gap), 17, tint,
                 bold: true, align: 0.5, verticalAlign: above ? 1 : 0)
        }
    }
    let neutral = color(100, 100, 100)
    let corners: [(String, Double, Double, Double, NSColor, Bool)] = [
        ("topLeft", plot.minX + 23, plot.minY + 25, 0, neutral, false),
        ("topRight", plot.maxX - 23, plot.minY + 25, 1, color(37, 92, 81), true),
        ("bottomLeft", plot.minX + 23, plot.maxY - 54, 0, color(133, 70, 83), true),
        ("bottomRight", plot.maxX - 23, plot.maxY - 54, 1, neutral, false)
    ]
    for (key, x, y, alignment, fill, bold) in corners {
        if let label = quadrants[key] {
            let offset = chart.quadrantOffsetsX?[key] ?? 0
            text(label, x + offset, y, 28, quadrantColors[key] ?? fill, bold: bold, align: alignment)
        }
    }
    text(chart.title, 40, 25, titleSize, titleColor, bold: titleBold, maxWidth: width - 80)
    if let subtitle = chart.subtitle {
        text(subtitle, 40, 91, subtitleSize, subtitleColor, bold: subtitleBold, maxWidth: width - 80,
             emphasis: chart.subtitleEmphasis)
    }
    text(xTitle, plot.midX, plot.maxY + 44, 20, ink, bold: true, align: 0.5, maxWidth: plot.width)
    context.saveGState()
    context.translateBy(x: 35, y: plot.midY)
    context.rotate(by: -.pi / 2)
    text(yTitle, 0, 0, 20, ink, bold: true, align: 0.5, maxWidth: plot.height)
    context.restoreGState()

    try FileManager.default.createDirectory(at: output.deletingLastPathComponent(), withIntermediateDirectories: true)
    guard let png = bitmap.representation(using: .png, properties: [:]) else {
        throw ChartError(message: "无法编码 PNG")
    }
    try png.write(to: output, options: .atomic)
    print("已保存 \(output.path)（\(bitmap.pixelsWide)×\(bitmap.pixelsHigh)）")
}

let chartPadding = 0.10
let chartStyle: [String: Any] = ["axisPadding": chartPadding, "title": 48.0, "subtitle": 22.0,
                               "titleBold": true, "subtitleBold": true,
                               "titleColor": "#2C3E50", "subtitleColor": "#566473"]

do {
    let root = URL(fileURLWithPath: #filePath).standardizedFileURL.deletingLastPathComponent()
    guard CommandLine.arguments.count <= 2 else {
        throw ChartError(message: "用法：swift 生图.swift [挑战数据.json]，省略路径时读取标准输入")
    }
    let input: Data
    if let path = CommandLine.arguments.dropFirst().first {
        input = try Data(contentsOf: URL(fileURLWithPath: path))
    } else {
        input = FileHandle.standardInput.readDataToEndOfFile()
    }
    guard let data = try JSONSerialization.jsonObject(with: input) as? [String: Any] else {
        throw ChartError(message: "请提供包含 points 的挑战数据")
    }
    let credit = "制作：俗人罢了｜数据：NBA官网"
    let subtitle = (data["asOf"] as? String).map { "截至\($0)｜\(credit)" } ?? credit
    let defaults: [String: Any] = [
        "title": "NBA2026-27常规赛球队挑战次数VS成功率", "subtitle": subtitle,
        "xAxis": ["label": "挑战次数（次）"], "yAxis": ["label": "挑战成功率（%）"],
        "reference": "mean", "logoSize": 84, "backgroundColor": "#F2F3F4",
        "quadrants": ["topLeft": "保守但有效", "topRight": "挑战之神",
                      "bottomLeft": "挑战之鬼", "bottomRight": "又菜又爱挑"],
        "quadrantColors": ["topRight": "#1A8044", "bottomLeft": "#C93A32"]
    ]
    let configured = defaults.merging(data) { _, provided in provided }
    let chart = try JSONDecoder().decode(Chart.self, from: JSONSerialization.data(withJSONObject: configured))
    for point in chart.points {
        guard point.attempts > 0, point.wins >= 0, point.wins <= point.attempts else {
            throw ChartError(message: "\(point.team) 的挑战次数或成功次数无效")
        }
    }
    try render(chart, assets: root, output: root.appendingPathComponent(chart.title + ".png"))
} catch {
    FileHandle.standardError.write(Data("绘图失败：\(error.localizedDescription)\n".utf8))
    exit(1)
}
