package com.bencodez.votingplugin.tests.proxy;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.bencodez.votingplugin.proxy.TotalsRevisionSequence;

class TotalsRevisionSequenceTest {

	@TempDir
	Path directory;
	private Path file;
	private final AtomicLong clock = new AtomicLong(1_000_000L);
	private final List<String> warnings = new ArrayList<>();

	@BeforeEach
	void setUp() {
		file = directory.resolve("ProxyTotalsRevision.dat");
	}

	private TotalsRevisionSequence start() {
		return new TotalsRevisionSequence(file, clock::get, warnings::add);
	}

	@Test
	void restartWithAnEarlierClockContinuesAboveEveryEarlierRevision() {
		TotalsRevisionSequence before = start();
		long highest = 0;
		for (int vote = 0; vote < 5; vote++) {
			clock.addAndGet(50_000L);
			long next = before.next();
			assertTrue(next > highest);
			highest = next;
		}
		clock.set(10L);
		for (int restart = 0; restart < 3; restart++) {
			long next = start().next();
			assertTrue(next > highest);
			highest = next;
		}
		assertTrue(warnings.isEmpty());
	}

	@Test
	void votesWithinTheReservationDoNotWriteAgain() throws Exception {
		TotalsRevisionSequence sequence = start();
		sequence.next();
		String reserved = Files.readString(file);
		clock.addAndGet(30_000L);
		sequence.next();
		assertEquals(reserved, Files.readString(file));
		clock.addAndGet(40_000L);
		assertTrue(sequence.next() < Long.parseLong(Files.readString(file)));
		assertTrue(Long.parseLong(Files.readString(file)) > Long.parseLong(reserved));
	}

	@Test
	void damagedFileIsReplacedAndReportedOnce() throws Exception {
		Files.writeString(file, "not a number");
		TotalsRevisionSequence sequence = start();
		assertEquals(1_000_000L, sequence.next());
		assertEquals(1_000_001L, sequence.next());
		assertEquals(1_060_000L, Long.parseLong(Files.readString(file)));
		assertEquals(1, warnings.size());
	}

	@Test
	void unusableFileStillNumbersVotesInOrder() throws Exception {
		Files.createDirectory(file);
		TotalsRevisionSequence sequence = start();
		long first = sequence.next();
		clock.set(5L);
		assertTrue(sequence.next() > first);
		assertTrue(Files.isDirectory(file));
		assertEquals(1, warnings.size());
	}
}
