import SwiftUI

struct LightGBMFields: View {
    @Bindable var model: AppModel
    @State private var more = false
    private var L: Language { model.language }

    var body: some View {
        VStack(alignment: .leading, spacing: 12) {
            StepperRow(label: L.text("Search trials", "搜索次数"), value: $model.lightgbm.trials, range: 1...500,
                       help: L.text("Hyperparameter sets tried by random search, each cross-validated. More is slower.", "随机搜索尝试的超参数组数，每组都做交叉验证。次数越多耗时越长。"))
            StepperRow(label: L.text("CV folds", "交叉验证折数"), value: $model.lightgbm.folds, range: 2...20)
            StepperRow(label: L.text("Boosting rounds", "提升轮数"), value: $model.lightgbm.rounds, range: 50...20_000, step: 50,
                       help: L.text("The most trees a model may grow.", "模型最多生长的树数。"))
            StepperRow(label: L.text("Early stopping", "早停轮数"), value: $model.lightgbm.earlyStopping, range: 0...500, step: 5,
                       help: L.text("Stop after this many rounds without improvement; 0 turns it off.", "连续这么多轮没有改进即停止；0 表示关闭。"))
            DisclosureGroup(L.text("More parameters", "更多参数"), isExpanded: $more) {
                VStack(alignment: .leading, spacing: 12) {
                    FormRow(L.text("Learning rate", "学习率"), help: L.text("Each trial draws one from this range.", "每次试验在此范围内抽取一个值。")) {
                        HStack(spacing: 8) {
                            DecimalField(label: L.text("Lowest learning rate", "学习率下限"), value: $model.lightgbm.learningRateMin)
                            Text("–").foregroundStyle(.secondary)
                            DecimalField(label: L.text("Highest learning rate", "学习率上限"), value: $model.lightgbm.learningRateMax)
                        }
                    }
                    FormRow(L.text("Leaves per tree", "每棵树叶子数"), help: L.text("Left empty, the engine sets the range from the number of rows.", "留空时由引擎根据行数确定范围。")) {
                        HStack(spacing: 8) {
                            OptionalNumberField(label: L.text("Fewest leaves", "叶子数下限"), prompt: L.text("auto", "自动"), value: $model.lightgbm.leavesMin)
                            Text("–").foregroundStyle(.secondary)
                            OptionalNumberField(label: L.text("Most leaves", "叶子数上限"), prompt: L.text("auto", "自动"), value: $model.lightgbm.leavesMax)
                        }
                    }
                    SegmentRow(label: L.text("Folds", "折划分"),
                               help: L.text("Blocked folds are contiguous in time, so neighbouring hours do not sit on both sides.", "时间分块的各折在时间上连续，相邻时刻不会同时出现在训练与验证两侧。"),
                               selection: $model.lightgbm.folding,
                               options: [("random", L.text("Random", "随机")), ("blocked", L.text("Blocked in time", "时间分块"))])
                }.padding(.top, 10)
            }
        }
    }
}

struct H2OFields: View {
    @Bindable var model: AppModel
    @State private var more = false
    private var L: Language { model.language }

    var body: some View {
        VStack(alignment: .leading, spacing: 12) {
            StepperRow(label: L.text("Search models", "搜索模型数"), value: $model.h2o.maxModels, range: 1...100,
                       help: L.text("H2O AutoML models to train (max_models; Stacked Ensembles not counted). Needs Java and the h2o R package.", "要训练的 H2O AutoML 模型数（max_models；不计 Stacked Ensemble）。需要 Java 与 h2o R 包。"))
            FormRow(L.text("Algorithms", "算法"),
                    help: L.text("H2O AutoML algorithms to search over (include_algos). GBM is the fastest and usually sufficient.", "H2O AutoML 搜索的算法（include_algos）。GBM 最快且通常已足够。")) {
                Flow(spacing: 6) {
                    ForEach(H2OSettings.algos, id: \.self) { name in
                        ToggleChip(text: name, on: model.h2o.includeAlgos.contains(name), help: meaning(of: name)) {
                            if model.h2o.includeAlgos.contains(name) { model.h2o.includeAlgos.remove(name) }
                            else { model.h2o.includeAlgos.insert(name) }
                        }
                    }
                }
            }
            DisclosureGroup(L.text("More parameters", "更多参数"), isExpanded: $more) {
                StepperRow(label: L.text("Runtime cap", "运行时间上限"), value: $model.h2o.maxRuntimeSecs, range: 30...3600, step: 30, unit: "s",
                           help: L.text("Safety cap in seconds (max_runtime_secs) if a single model takes unusually long.", "单个模型耗时过长时的安全时间上限（max_runtime_secs，单位秒）。"))
                    .padding(.top, 10)
            }
        }
    }

    private func meaning(of name: String) -> String {
        switch name {
        case "GBM": L.text("Gradient boosting machine (default, fast)", "梯度提升机（默认，较快）")
        case "DRF": L.text("Distributed random forest (+ extremely randomised trees)", "分布式随机森林（含极端随机树）")
        case "GLM": L.text("Generalised linear model (elastic net)", "广义线性模型（弹性网）")
        case "DeepLearning": L.text("Feed-forward neural network", "前馈神经网络")
        case "XGBoost": L.text("XGBoost (not available on Apple-Silicon H2O builds)", "XGBoost（Apple Silicon 的 H2O 构建不可用）")
        case "StackedEnsemble": L.text("Ensemble of the other models (needs ≥ 2 base models)", "其他基模型的堆叠集成（至少需要 2 个基模型）")
        default: ""
        }
    }
}

struct SplitFields: View {
    @Bindable var model: AppModel
    private var L: Language { model.language }
    private var percent: Binding<Int> {
        Binding(get: { Int((model.split.trainFraction * 100).rounded()) }, set: { model.split.trainFraction = Double($0) / 100 })
    }

    var body: some View {
        VStack(alignment: .leading, spacing: 12) {
            SegmentRow(label: L.text("Data split", "数据划分"), help: splitHelp, selection: $model.split.method,
                       options: [("random", L.text("Random", "随机")), ("ts", L.text("Time order", "时间顺序")),
                                 ("month_ts", L.text("By month", "按月")), ("season_ts", L.text("By season", "按季节"))])
            StepperRow(label: L.text("Training share", "训练占比"), value: percent, range: 10...95, step: 5, unit: "%")
            let seed = L.text("Random seed", "随机种子")
            FormRow(seed) {
                TextField(seed, value: $model.split.seed, format: .number.grouping(.never))
                    .textFieldStyle(.roundedBorder).labelsHidden().monospacedDigit().frame(width: 112)
            }
            if !model.usesWorldModel {
                let avail = max(1, ProcessInfo.processInfo.processorCount)
                StepperRow(
                    label: L.text("CPU cores", "CPU 核数"),
                    value: $model.split.cores,
                    range: 0...max(64, avail),
                    unit: model.split.cores == 0
                        ? L.text("auto (\(avail) detected)", "自动（本机 \(avail) 核）")
                        : L.text("cores", "核"),
                    help: L.text(
                        "CPU threads used for model training and walk-forward CV. 0 = auto (LightGBM up to 8 cores; H2O uses the R cluster's cores).",
                        "模型训练与前向交叉验证使用的 CPU 线程数。0 = 自动（LightGBM 最多 8 核；H2O 使用 R 集群核数）。"
                    )
                )
            }
        }
    }

    private var splitHelp: String {
        switch model.split.method {
        case "ts": L.text("The earliest rows train the model and the latest test it.", "较早的数据用于训练，较晚的用于检验。")
        case "month_ts": L.text("Each month's earlier rows train the model and its later rows test it.", "每个月内较早的数据用于训练，较晚的用于检验。")
        case "season_ts": L.text("Each season's earlier rows train the model and its later rows test it.", "每个季节内较早的数据用于训练，较晚的用于检验。")
        default: L.text("Rows are drawn at random.", "随机抽取数据行。")
        }
    }
}

// MARK: - Number fields

struct NumberStepper: View {
    let label: String
    @Binding var value: Int
    let range: ClosedRange<Int>
    var step = 1
    var body: some View {
        HStack(spacing: 8) {
            TextField(label, value: $value, format: .number.grouping(.never))
                .textFieldStyle(.roundedBorder).labelsHidden().multilineTextAlignment(.trailing)
                .monospacedDigit().frame(width: 72)
                .onSubmit { value = min(max(value, range.lowerBound), range.upperBound) }
            Stepper(label, value: $value, in: range, step: step).labelsHidden()
        }
    }
}

struct DecimalField: View {
    let label: String
    @Binding var value: Double
    var body: some View {
        TextField(label, value: $value, format: .number.precision(.significantDigits(1...6)))
            .textFieldStyle(.roundedBorder).labelsHidden().multilineTextAlignment(.trailing)
            .monospacedDigit().frame(width: 72).accessibilityLabel(label)
    }
}

struct OptionalNumberField: View {
    let label, prompt: String
    @Binding var value: Int?
    var body: some View {
        TextField(label, value: $value, format: .number.grouping(.never), prompt: Text(prompt))
            .textFieldStyle(.roundedBorder).labelsHidden().multilineTextAlignment(.trailing)
            .monospacedDigit().frame(width: 72).accessibilityLabel(label)
    }
}
