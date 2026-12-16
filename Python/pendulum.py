import subprocess
from pathlib import Path

import numpy as np


class Pendulum:

    def __init__(self, n=2, dt=0.001):
        self.n = n
        self.dt = dt

        root = Path(__file__).resolve().parent.parent

        self.process = subprocess.Popen(
            ["dune", "exec", "bin/main.exe", "--", str(n), "--server"],
            cwd=root,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            text=True,
            bufsize=1
        )

    def _send(self, command):
        self.process.stdin.write(command + "\n")
        self.process.stdin.flush()

        response = self.process.stdout.readline().strip()

        if not response:
            raise RuntimeError("OCaml process terminated unexpectedly.")

        if response == "ERROR":
            raise RuntimeError(f"Invalid command: {command}")

        return response

    def _parse_state(self, response):
        values = np.array(
            [float(value) for value in response.split(",")]
        )

        if len(values) != 2 + 2 * self.n:
            raise RuntimeError("Invalid state dimensions.")

        return {
            "x": values[0],
            "v": values[1],
            "theta": values[2:2 + self.n],
            "omega": values[2 + self.n:]
        }

    def state(self):
        return self._parse_state(self._send("STATE"))

    def reset(self):
        return self._parse_state(self._send("RESET"))

    def step(self, force=0.0, steps=1):
        response = self._send(f"STEP {force} {steps}")
        return self._parse_state(response)

    def energy(self):
        return float(self._send("ENERGY"))

    def close(self):
        if self.process.poll() is None:
            self.process.stdin.write("QUIT\n")
            self.process.stdin.flush()
            self.process.wait()

    def __enter__(self):
        return self

    def __exit__(self, exc_type, exc_value, traceback):
        self.close()