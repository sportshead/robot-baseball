function run(p, alphas) {
	let b = 0;
	let s = 0;

	while (!(b === 3 && s === 2) && b < 4 && s < 3) {
		const alpha = alphas[b * 4 + s];
		const waits = Math.random() < alpha;
		const ball = Math.random() < alpha;
		const homeRun = Math.random() < p;

		if (waits) {
			if (ball) {
				b++;
			} else {
				s++;
			}
		} else {
			if (ball) {
				s++;
			} else {
				if (homeRun) {
					return false;
				} else {
					s++;
				}
			}
		}
	}

	return b === 3 && s === 2;
}

const ITERS = 10_000_000;
const p = 0.25;
const alphas = [
	0.6881573607, 0.4452495111, 0.2, 0.0, 0.7795263163, 0.5305950677, 0.25, 0.0,
	0.8797280694, 0.6504504504, 0.3333333333, 0.0, 0.9661733615, 0.8181818181,
	0.5, 0.0, 1.0, 1.0, 1.0, 1.0,
];

let sum = 0;
for (let i = 0; i < ITERS; i++) {
	if (run(p, alphas)) {
		sum++;
	}
}

console.log(`${sum}/${ITERS}`);
console.log(sum / ITERS);
