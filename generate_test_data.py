#!/usr/bin/env python3
"""
テストデータ生成スクリプト
様々なパターンのCSVデータを生成してアプリケーションを検証
"""

import math
import random
import csv
import os

# ディレクトリ作成
os.makedirs("test_data", exist_ok=True)

def save_csv(filename, time, data, columns):
    """CSVファイルに保存"""
    with open(f'test_data/{filename}', 'w', newline='') as f:
        writer = csv.writer(f)
        writer.writerow(['time'] + columns)
        for i, t in enumerate(time):
            row = [t] + [data[j][i] for j in range(len(columns))]
            writer.writerow(row)
    print(f"✓ {filename} を生成しました")

# シード設定
random.seed(42)

# ========================================
# パターン1: 正弦波ベース（標準）
# ========================================
print("\n=== パターン1: 正弦波ベース（標準） ===")
n_time = 100
n_cycles = 50
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(42 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = random.uniform(0.9, 1.1)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = (amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase) +
                 0.3 * math.sin(4 * math.pi * t / 10))
        # ノイズ
        random.seed(42 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)
        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern1_sinusoidal.csv', time, data, columns)

# ========================================
# パターン2: トレンドありデータ
# ========================================
print("\n=== パターン2: トレンドありデータ ===")
n_time = 100
n_cycles = 40
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(100 + cycle)
    # トレンド係数（線形）
    trend_slope = random.uniform(-0.05, 0.15)
    intercept = random.uniform(0, 1)

    # 周期成分
    frequency = random.uniform(0.8, 1.2)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        trend = intercept + trend_slope * t
        periodic = 0.5 * math.sin(2 * math.pi * frequency * t / 10 + phase)

        # ノイズ
        random.seed(100 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.08 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(trend + periodic + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern2_trend.csv', time, data, columns)

# ========================================
# パターン3: ノイズが多いデータ
# ========================================
print("\n=== パターン3: ノイズが多いデータ ===")
n_time = 100
n_cycles = 50
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(200 + cycle)
    amplitude = random.uniform(0.7, 1.3)
    frequency = random.uniform(0.9, 1.1)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase)

        # 大きなノイズ（S/N比が低い）
        random.seed(200 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.5 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern3_noisy.csv', time, data, columns)

# ========================================
# パターン4: 異常値を含むデータ
# ========================================
print("\n=== パターン4: 異常値を含むデータ ===")
n_time = 100
n_cycles = 50
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

# 異常サイクルの番号
outlier_cycles = [5, 15, 35]

for cycle in range(n_cycles):
    random.seed(300 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = random.uniform(0.9, 1.1)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = (amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase) +
                 0.3 * math.sin(4 * math.pi * t / 10))

        # ノイズ
        random.seed(300 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        # 異常サイクルには大きな変動を追加
        if cycle in outlier_cycles:
            signal = signal * 2.5 + 0.5

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern4_outliers.csv', time, data, columns)

# ========================================
# パターン5: 小規模データ（10サイクル × 20時間点）
# ========================================
print("\n=== パターン5: 小規模データ ===")
n_time = 20
n_cycles = 10
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(400 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = 1.0
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase)

        # ノイズ
        random.seed(400 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern5_small.csv', time, data, columns)

# ========================================
# パターン6: 大規模データ（100サイクル × 200時間点）
# ========================================
print("\n=== パターン6: 大規模データ ===")
n_time = 200
n_cycles = 100
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(500 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = random.uniform(0.9, 1.1)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = (amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase) +
                 0.3 * math.sin(4 * math.pi * t / 10))

        # ノイズ
        random.seed(500 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern6_large.csv', time, data, columns)

# ========================================
# パターン7: ステップ関数的なデータ
# ========================================
print("\n=== パターン7: ステップ関数的なデータ ===")
n_time = 100
n_cycles = 30
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(600 + cycle)

    # ステップの数とタイミング
    n_steps = random.randint(3, 6)
    step_times = sorted([random.uniform(0, 10) for _ in range(n_steps)])
    step_values = [random.uniform(-1, 1) for _ in range(n_steps + 1)]

    cycle_data = []
    for t in time:
        # どのステップ区間に属するか判定
        step_idx = 0
        for i, step_t in enumerate(step_times):
            if t >= step_t:
                step_idx = i + 1

        signal = step_values[step_idx]

        # 小さなノイズ
        random.seed(600 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.05 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern7_step.csv', time, data, columns)

# ========================================
# パターン8: 不規則な時間間隔
# ========================================
print("\n=== パターン8: 不規則な時間間隔 ===")
n_time = 80
n_cycles = 40

# 不規則な時間点を生成
random.seed(700)
time = sorted([random.uniform(0, 10) for _ in range(n_time)])

data = []

for cycle in range(n_cycles):
    random.seed(700 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = random.uniform(0.9, 1.1)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase)

        # ノイズ
        random.seed(700 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern8_irregular_time.csv', time, data, columns)

# ========================================
# パターン9: 欠損値を含むデータ（エラーテスト用）
# ========================================
print("\n=== パターン9: 欠損値を含むデータ（エラーテスト用） ===")
n_time = 100
n_cycles = 30
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(800 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    frequency = 1.0
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for i, t in enumerate(time):
        signal = amplitude * math.sin(2 * math.pi * frequency * t / 10 + phase)

        # ノイズ
        random.seed(800 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        # ランダムに欠損値を入れる（5%の確率）
        if random.random() < 0.05:
            cycle_data.append('')  # 欠損値
        else:
            cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]

# 特別な保存処理（欠損値を含む）
with open('test_data/pattern9_missing_values.csv', 'w', newline='') as f:
    writer = csv.writer(f)
    writer.writerow(['time'] + columns)
    for i, t in enumerate(time):
        row = [t] + [data[j][i] for j in range(len(columns))]
        writer.writerow(row)

print(f"✓ pattern9_missing_values.csv を生成しました（欠損値含む）")

# ========================================
# パターン10: 極端に短い時間点（エッジケース）
# ========================================
print("\n=== パターン10: 極端に短い時間点（エッジケース） ===")
n_time = 10
n_cycles = 20
time = [i * 10.0 / (n_time - 1) for i in range(n_time)]
data = []

for cycle in range(n_cycles):
    random.seed(900 + cycle)
    amplitude = random.uniform(0.8, 1.2)
    phase = random.uniform(0, 2 * math.pi)

    cycle_data = []
    for t in time:
        signal = amplitude * math.sin(2 * math.pi * t / 10 + phase)

        # ノイズ
        random.seed(900 + cycle * n_time + len(cycle_data))
        u1, u2 = random.random(), random.random()
        noise = 0.1 * math.sqrt(-2 * math.log(u1)) * math.cos(2 * math.pi * u2)

        cycle_data.append(signal + noise)

    data.append(cycle_data)

columns = [f'cycle{i+1}' for i in range(n_cycles)]
save_csv('pattern10_very_short.csv', time, data, columns)

# ========================================
# サマリー出力
# ========================================
print("\n" + "="*60)
print("テストデータ生成完了！")
print("="*60)
print("\n生成されたファイル:")
print("  1. pattern1_sinusoidal.csv      - 正弦波ベース（50サイクル × 100時間点）")
print("  2. pattern2_trend.csv           - トレンドあり（40サイクル × 100時間点）")
print("  3. pattern3_noisy.csv           - 高ノイズ（50サイクル × 100時間点）")
print("  4. pattern4_outliers.csv        - 異常値含む（50サイクル × 100時間点）")
print("  5. pattern5_small.csv           - 小規模（10サイクル × 20時間点）")
print("  6. pattern6_large.csv           - 大規模（100サイクル × 200時間点）")
print("  7. pattern7_step.csv            - ステップ関数（30サイクル × 100時間点）")
print("  8. pattern8_irregular_time.csv  - 不規則時間間隔（40サイクル × 80時間点）")
print("  9. pattern9_missing_values.csv  - 欠損値含む（30サイクル × 100時間点）")
print(" 10. pattern10_very_short.csv     - 極短（20サイクル × 10時間点）")
print("\n保存先: test_data/")
