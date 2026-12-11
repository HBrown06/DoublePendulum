import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.animation import FuncAnimation
from matplotlib.patches import Rectangle

# Load simulation data
df = pd.read_csv("data/simulation.csv")

# Detect theta columns automatically
theta_cols = [col for col in df.columns if col.startswith("theta")]
n = len(theta_cols)
lengths = np.ones(n)

# Split data by run
runs = [
    group.reset_index(drop=True)
    for _, group in df.groupby("run")
]

# Simulation timestep
dt = runs[0]["time"].iloc[1] - runs[0]["time"].iloc[0]

# Animation framerate
target_fps = 60

# Skip simulation steps so animation runs at approximately target_fps
stride = max(1, round(1.0 / (target_fps * dt)))

frames = range(0, len(runs[0]), stride)

# Create figure
fig, ax = plt.subplots()

total_length = np.sum(lengths)

cart_width = 0.6
cart_height = 0.25
ax.set_xlim(df["x"].min() - total_length - 0.5, df["x"].max() + total_length + 0.5)
ax.set_ylim(-total_length - 0.5, total_length + 0.5)
ax.set_aspect("equal")
ax.invert_yaxis()
ax.axis("off")
ax.set_xlabel("x")
ax.set_ylabel("y")
ax.set_title(f"{n}-Pendulum Simulation")
ax.axhline(0, color="gray", linewidth=1.5, alpha=0.6)

difference_text = ax.text(
    0.5,
    0.98,
    "",
    transform=ax.transAxes,
    ha="center",
    va="top"
)

trail_length = 300

lines = []
trail_lines = []
carts = []

for _ in runs:
    line = ax.plot([], [], linewidth=2.5)[0]
    color = line.get_color()

    trail = ax.plot(
        [], [],
        linewidth=1.0,
        alpha=0.5,
        color=color
    )[0]

    cart = Rectangle(
        (-cart_width / 2, -cart_height),
        cart_width,
        cart_height,
        facecolor=color,
        edgecolor=color,
        alpha=0.5
    )

    ax.add_patch(cart)

    lines.append(line)
    trail_lines.append(trail)
    carts.append(cart)

trails_x = [[] for _ in runs]
trails_y = [[] for _ in runs]

def angle_difference(a, b):
    return np.abs((a - b + np.pi) % (2 * np.pi) - np.pi)

def get_max_angle_difference(frame):
    if len(runs) < 2:
        return 0.0

    theta_values = [
        run.loc[frame, theta_cols].to_numpy(dtype=float)
        for run in runs
    ]

    max_difference = 0.0

    for i in range(len(theta_values)):
        for j in range(i + 1, len(theta_values)):
            differences = angle_difference(
                theta_values[i],
                theta_values[j]
            )

            max_difference = max(
                max_difference,
                np.max(differences)
            )

    return max_difference

def init():
    for line in lines:
        line.set_data([], [])

    for trail in trail_lines:
        trail.set_data([], [])

    for j, cart in enumerate(carts):
        cart.set_x(
            runs[j]["x"].iloc[0] - cart_width / 2
        )

        trails_x[j].clear()
        trails_y[j].clear()

    difference_text.set_text("")

    return lines + trail_lines + carts + [difference_text]

def update(frame):
    max_difference = get_max_angle_difference(frame)

    difference_text.set_text(
        f"Max Difference: {max_difference:.3f} rad"
    )

    for j, (line, trail, cart, run) in enumerate(
        zip(lines, trail_lines, carts, runs)
    ):
        thetas = run.loc[frame, theta_cols].to_numpy(
            dtype=float
        )

        cart_x = run.loc[frame, "x"]

        x = np.zeros(n + 1)
        y = np.zeros(n + 1)

        # Moving pivot
        x[0] = cart_x

        # Pendulum coordinates
        for i in range(n):
            x[i + 1] = (
                x[i] + lengths[i] * np.sin(thetas[i])
            )

            y[i + 1] = (
                y[i] + lengths[i] * np.cos(thetas[i])
            )

        line.set_data(x, y)

        # Move cart
        cart.set_x(cart_x - cart_width / 2)

        # Update endpoint trail
        trails_x[j].append(x[-1])
        trails_y[j].append(y[-1])

        if len(trails_x[j]) > trail_length:
            trails_x[j].pop(0)
            trails_y[j].pop(0)

        trail.set_data(trails_x[j], trails_y[j])

    return lines + trail_lines + carts + [difference_text]

ani = FuncAnimation(
    fig,
    update,
    frames=frames,
    init_func=init,
    interval=1000 * stride * dt,
    blit=False,
    repeat=True
)

plt.show()