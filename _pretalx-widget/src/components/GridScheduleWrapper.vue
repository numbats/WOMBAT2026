<!--
SPDX-FileCopyrightText: 2020-present Tobias Kunze
SPDX-License-Identifier: Apache-2.0
-->

<template lang="pug">
.c-grid-schedule-wrapper
	grid-schedule(
		v-for="(block, index) in gridBlocks",
		:key="block.key",
		:ref="'gridSchedule' + index",
		:sessions="block.sessions",
		:rooms="block.rooms",
		:sequential="block.sequential",
		:currentDay="currentDay",
		:now="now",
		:hasAmPm="hasAmPm",
		:timezone="timezone",
		:locale="locale",
		:scrollParent="scrollParent",
		:stickyHeaderHeight="stickyHeaderHeight",
		:stickyTopOffset="stickyTopOffset",
		:favs="favs",
		:signups="signups",
		:onHomeServer="onHomeServer",
		@changeDay="$emit('changeDay', $event)",
		@fav="$emit('fav', $event)",
		@unfav="$emit('unfav', $event)"
	)
</template>
<script>
import { DateTime } from 'luxon'
import GridSchedule from '~/components/GridSchedule'
import { splitGroupIntoBlocks } from '~/layout'
import localize from '~/mixins/localize'

export default {
	components: { GridSchedule },
	mixins: [localize],
	props: {
		sessions: Array,
		rooms: Array,
		favs: {
			type: Array,
			default () {
				return []
			}
		},
		signups: {
			type: Array,
			default () {
				return []
			}
		},
		days: Array,
		currentDay: String,
		now: Object,
		timezone: String,
		locale: String,
		hasAmPm: Boolean,
		scrollParent: Element,
		stickyHeaderHeight: {
			type: Number,
			default: 0
		},
		stickyTopOffset: {
			type: Number,
			default: 0
		},
		onHomeServer: Boolean
	},
	emits: ['changeDay', 'fav', 'unfav'],
	computed: {
		gridGroups () {
			/*
				Life was fine and we only had a single big grid for the grid schedule, and then ~~the Fire Nation attacked~~
				we had some conferences that e.g. had only workshops on the first day, but had the workshop rooms all the way to the
				right to keep the main program front and center. The first day would look near-empty and require side-scrolling to
				see the workshop rooms.
				So now we’re grouping days in order to avoid this problem. gridGroups contain one or multiple consecutive days and
				will show the same rooms across those days.
			*/

			// First pass: create groups of one day and put all sessions into their day(s)
			const dayToSessions = new Map();
			for (const session of this.sessions) {
				const startDay = session.start.setZone(this.timezone).startOf('day');
				const endDay = session.end.setZone(this.timezone).startOf('day');
				for (let day = startDay; day <= endDay; day = day.plus({days: 1})) {
					const dayKey = day.toISODate();
					if (!dayToSessions.has(dayKey)) {
						dayToSessions.set(dayKey, []);
					}
					dayToSessions.get(dayKey).push(session);
				}
			}

			const initialGroups = Array.from(dayToSessions.keys()).map((day) => ({
				days: [day],
				sessions: new Set(dayToSessions.get(day)),
				rooms: new Set(dayToSessions.get(day).map((session) => session.room)),
			}));

			// Second pass: merge consecutive groups if they share sessions or their set of rooms is exactly the same
			const mergedGroups = [];
			for (const group of initialGroups) {
				const lastGroup = mergedGroups[mergedGroups.length - 1];
				if (!lastGroup) {
					mergedGroups.push(group);
					continue;
				}
				const hasSharedSessions = group.sessions.intersection(lastGroup.sessions).size > 0;
				const hasSameRooms = group.rooms.symmetricDifference(lastGroup.rooms).size === 0;
				if (hasSharedSessions || hasSameRooms) {
					lastGroup.days.push(...group.days);
					lastGroup.sessions = new Set([...lastGroup.sessions, ...group.sessions]);
					lastGroup.rooms = new Set([...lastGroup.rooms, ...group.rooms]);
				} else {
					mergedGroups.push(group);
				}
			}

			// Final pass: sort rooms by original order
			for (const group of mergedGroups) {
				group.rooms = this.rooms.filter((room) => group.rooms.has(room));
				group.sessions = Array.from(group.sessions);
			}
			return mergedGroups
		},
		gridBlocks () {
			// WOMBAT fork: render parallel stretches as a per-room grid and
			// sequential stretches as single-column, run-length room chunks.
			return this.gridGroups.flatMap(group => splitGroupIntoBlocks(group, this.getLocalizedString))
		}
	},
	methods: {
		changeDay (day) {
			// Several blocks can cover the same day; only scroll the first one
			// that has a datebreak for it, or later blocks would win the scroll.
			for (let i = 0; i < this.gridBlocks.length; i++) {
				const child = this.$refs['gridSchedule' + i]?.[0]
				if (child?.changeDay && child.changeDay(day)) return
			}
		},
		scrollToNow () {
			const index = this.gridBlocks.findIndex(block => block.sessions.some(session => session.end >= this.now))
			if (index < 0) return
			this.$refs['gridSchedule' + index]?.[0]?.scrollToNow()
		}
	}
}
</script>
