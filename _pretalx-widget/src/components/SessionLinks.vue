<!--
WOMBAT fork addition: optional slide link buttons (PDF / HTML) for a session.
Rendered at the end of each session card and under the title in the modal.
Links come from the `slides` attribute on <pretalx-schedule>, via App's
provided `sessionLinks(session)` helper.
-->

<template lang="pug">
.c-session-links(v-if="links.length", :class="{compact}")
	a.session-link(
		v-for="link of links",
		:key="link.kind",
		:class="`session-link-${link.kind}`",
		:href="link.url",
		target="_blank",
		rel="noopener noreferrer",
		:title="link.label",
		@click.stop=""
	)
		svg(v-if="link.kind === 'pdf'", viewBox="0 0 384 512", width="14", height="14", aria-hidden="true")
			path(fill="currentColor", d="M64 0C28.7 0 0 28.7 0 64V448c0 35.3 28.7 64 64 64H320c35.3 0 64-28.7 64-64V160H256c-17.7 0-32-14.3-32-32V0H64zM256 0V128H384L256 0z")
		svg(v-else, viewBox="0 0 576 512", width="14", height="14", aria-hidden="true")
			path(fill="currentColor", d="M64 0C28.7 0 0 28.7 0 64V352c0 35.3 28.7 64 64 64H240l-10.7 32H160c-17.7 0-32 14.3-32 32s14.3 32 32 32H416c17.7 0 32-14.3 32-32s-14.3-32-32-32H346.7L336 416H512c35.3 0 64-28.7 64-64V64c0-35.3-28.7-64-64-64H64zM512 64V352H64V64H512z")
		span {{ link.label }}
</template>
<script>
export default {
	inject: {
		sessionLinks: { default: () => () => [] }
	},
	props: {
		session: Object,
		// smaller buttons for use inside session cards
		compact: {
			type: Boolean,
			default: false
		}
	},
	computed: {
		links () {
			return this.sessionLinks(this.session) || []
		}
	}
}
</script>
<style lang="stylus">
.c-session-links
	display: flex
	flex-wrap: wrap
	gap: 6px
	margin: 8px 0
	.session-link
		display: inline-flex
		align-items: center
		gap: 6px
		padding: 4px 12px
		border: 1px solid var(--pretalx-clr-primary)
		border-radius: 999px
		background-color: $clr-white
		color: rgb(13 15 16)
		font-size: 14px
		font-weight: 500
		line-height: 1.4
		text-decoration: none
		cursor: pointer
		svg
			flex: none
			color: var(--pretalx-clr-primary)
		&:hover, &:focus-visible
			background-color: var(--pretalx-clr-primary)
			color: rgb(13 15 16)
			text-decoration: none
			svg
				color: rgb(13 15 16)
	&.compact
		margin: 6px 0 2px 0
		.session-link
			padding: 2px 10px
			font-size: 12px
@media print
	.c-session-links
		display: none
</style>
