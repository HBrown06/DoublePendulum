from pendulum import Pendulum

with Pendulum(n=2) as sim:

    state = sim.reset()

    print("Initial state:", state)
    print("Initial energy:", sim.energy())

    for i in range(1000):
        state = sim.step(force=0.0, steps=10)

        if i % 100 == 0:
            print(state)

    print("Final energy:", sim.energy())