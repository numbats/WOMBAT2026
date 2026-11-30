// Adapted from pretalx's src/pretalx/frontend/vite.config.js (Apache-2.0),
// keeping only the `--mode wc` web-component build. The output goes straight
// into the Quarto extension so `quarto render` never needs Node.
import path from 'path'
import { defineConfig } from 'vite'
import vue from '@vitejs/plugin-vue'
import BuntpapierStylus from 'buntpapier/stylus.js'

const SRC = path.resolve(import.meta.dirname, 'src')
const SHARED_STYLES = path.resolve(import.meta.dirname, 'shared/styles')

const stylusOptions = {
	paths: [SHARED_STYLES, path.join(SRC, 'styles'), 'node_modules'],
	use: [BuntpapierStylus({ implicit: false })],
	imports: ['buntpapier/buntpapier/index.styl'],
}

export default defineConfig({
	define: {
		'process.env.NODE_ENV': JSON.stringify(process.env.NODE_ENV || 'production'),
		__VUE_OPTIONS_API__: 'true',
		__VUE_PROD_DEVTOOLS__: 'false',
		__VUE_PROD_HYDRATION_MISMATCH_DETAILS__: 'false',
	},
	plugins: [
		vue({
			template: {
				compilerOptions: { isCustomElement: (tag) => tag === 'pretalx-schedule' },
			},
			features: { customElement: true },
		}),
	],
	css: {
		preprocessorOptions: { stylus: stylusOptions, styl: stylusOptions },
		preprocessorMaxWorkers: 0,
	},
	resolve: {
		mainFields: ['browser', 'module', 'jsnext:main', 'jsnext'],
		extensions: ['.js', '.json', '.vue'],
		alias: [
			{ find: /^~(?=\/|$)/, replacement: SRC },
			{ find: /^buntpapier$/, replacement: 'buntpapier/src/index.js' },
		],
	},
	build: {
		outDir: path.resolve(import.meta.dirname, '../_extensions/pretalx-schedule'),
		emptyOutDir: false,
		assetsDir: '',
		lib: {
			entry: path.join(SRC, 'main-wc.js'),
			name: 'PretalxSchedule',
			formats: ['umd'],
			fileName: () => 'pretalx-schedule.min.js',
		},
		target: 'es2022',
	},
})
