// Layout helpers added for the WOMBAT fork of the pretalx schedule widget.
//
// Upstream pretalx draws every grid group with one column per room. This
// module splits a grid group into "blocks": stretches of time where sessions
// run in parallel stay a multi-column grid, while stretches where only one
// session happens at a time collapse into a single column. Single-column
// stretches are further split into run-length chunks of consecutive sessions
// in the same room, so each chunk can show its room above it.

import { isProperSession } from '~/utils'

const roomKey = (session) => session.room?.id ?? null

const overlaps = (a, b) => a.start < b.end && b.start < a.end

// Group proper sessions into clusters of transitively overlapping sessions.
// A cluster spanning more than one room necessarily contains two sessions in
// different rooms that overlap, i.e. it is a parallel stretch.
function overlapClusters (sessions) {
	const clusters = []
	let current = null
	for (const session of sessions) {
		if (current && session.start < current.end) {
			current.sessions.push(session)
			if (session.end > current.end) current.end = session.end
		} else {
			current = { sessions: [session], start: session.start, end: session.end }
			clusters.push(current)
		}
	}
	for (const cluster of clusters) {
		cluster.parallel = new Set(cluster.sessions.map(roomKey)).size > 1
	}
	return clusters
}

// Merge consecutive clusters with the same parallel-ness into segments.
function segmentsFromClusters (clusters) {
	const segments = []
	for (const cluster of clusters) {
		const last = segments[segments.length - 1]
		if (last && last.parallel === cluster.parallel) {
			last.sessions.push(...cluster.sessions)
			if (cluster.end > last.end) last.end = cluster.end
		} else {
			segments.push({ parallel: cluster.parallel, sessions: [...cluster.sessions], start: cluster.start, end: cluster.end })
		}
	}
	return segments
}

// Breaks (sessions without an id) are attached to the latest segment that
// started at or before them, or to the first segment if they come first.
function attachBreaks (segments, breaks) {
	for (const brk of breaks) {
		let target = segments[0]
		for (const segment of segments) {
			if (segment.start <= brk.start) target = segment
			else break
		}
		target.sessions.push(brk)
	}
}

function dedupeBreaks (sessions, getTitle) {
	const seen = new Set()
	return sessions.filter(session => {
		if (isProperSession(session)) return true
		const key = `${session.start.toMillis()}-${session.end.toMillis()}-${getTitle(session.title)}`
		if (seen.has(key)) return false
		seen.add(key)
		return true
	})
}

// Split a single-column segment into run-length chunks by room. Breaks never
// start a new chunk; leading breaks join the first chunk.
function roomChunks (sessions) {
	const chunks = []
	let pending = []
	let current = null
	for (const session of sessions) {
		if (!isProperSession(session)) {
			if (current) current.sessions.push(session)
			else pending.push(session)
			continue
		}
		if (!current || current.roomKey !== roomKey(session)) {
			current = { roomKey: roomKey(session), room: session.room || null, sessions: [...pending] }
			pending = []
			chunks.push(current)
		}
		current.sessions.push(session)
	}
	if (pending.length) {
		if (current) current.sessions.push(...pending)
		else chunks.push({ roomKey: null, room: null, sessions: pending })
	}
	return chunks
}

const byStart = (a, b) => a.start.diff(b.start) || a.end.diff(b.end)

/**
 * @param {Object} group      a grid group: { days, sessions, rooms }
 * @param {Function} getTitle localises a session title (used to dedupe breaks)
 * @returns {Array} blocks: { key, sequential, rooms, sessions }
 */
export function splitGroupIntoBlocks (group, getTitle) {
	const sessions = [...group.sessions].sort(byStart)
	const proper = sessions.filter(isProperSession)
	const breaks = sessions.filter(s => !isProperSession(s))

	if (!proper.length) {
		return [{ key: `${group.days.join('-')}-grid`, sequential: false, rooms: group.rooms, sessions }]
	}

	const segments = segmentsFromClusters(overlapClusters(proper))
	attachBreaks(segments, breaks)

	const blocks = []
	for (const segment of segments) {
		segment.sessions.sort(byStart)
		const segmentKey = `${group.days.join('-')}-${segment.start.toMillis()}`
		if (segment.parallel) {
			const roomSet = new Set(segment.sessions.map(s => s.room))
			blocks.push({
				key: `${segmentKey}-grid`,
				sequential: false,
				rooms: group.rooms.filter(room => roomSet.has(room)),
				sessions: segment.sessions
			})
			continue
		}
		for (const chunk of roomChunks(dedupeBreaks(segment.sessions, getTitle))) {
			blocks.push({
				key: `${segmentKey}-${chunk.sessions[0].start.toMillis()}-${chunk.roomKey}`,
				sequential: true,
				rooms: chunk.room ? [chunk.room] : [],
				sessions: chunk.sessions
			})
		}
	}
	return blocks
}
