package com.bencodez.votingplugin.proxy;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.function.Consumer;
import java.util.function.LongSupplier;

import com.bencodez.votingplugin.util.DurableFiles;

/**
 * Numbers managed totals in the order they are committed. A ceiling is saved ahead of the numbers in use, so a restart
 * continues above every number already sent even when the system clock moved backward.
 */
public final class TotalsRevisionSequence {

	/** Numbers reserved per save; with a normal clock this is at most one small write per minute. */
	static final long RESERVED = 60_000L;

	private final Path file;
	private final LongSupplier clock;
	private final Consumer<String> warning;
	private boolean loaded;
	private boolean warned;
	private long last;
	private long ceiling;

	public TotalsRevisionSequence(Path file, LongSupplier clock, Consumer<String> warning) {
		this.file = file;
		this.clock = clock;
		this.warning = warning;
	}

	/** Never fails: a vote must still count when only its ordering floor cannot be saved. */
	public synchronized long next() {
		// The first use reads the file, after any predecessor runtime stopped counting votes.
		if (!loaded) load();
		last = Math.max(last + 1, clock.getAsLong());
		// An unreadable ceiling is left in place, since replacing it could lower it.
		if (loaded && last > ceiling) reserve();
		return last;
	}

	private void load() {
		try {
			long saved = Long.parseLong(Files.readString(file).trim());
			if (saved > 0 && saved < Long.MAX_VALUE / 2) {
				ceiling = saved;
				last = Math.max(last, saved);
			}
			loaded = true;
		} catch (NoSuchFileException firstUse) {
			loaded = true;
		} catch (NumberFormatException damaged) {
			loaded = true;
			warn("is damaged and will be replaced");
		} catch (IOException | RuntimeException failure) {
			warn("could not be read: " + failure.getClass().getSimpleName());
		}
	}

	private void reserve() {
		long reserved = last + RESERVED;
		Path staged = file.resolveSibling(file.getFileName() + ".tmp");
		try {
			Files.writeString(staged, Long.toString(reserved));
			DurableFiles.publishStagedFile(staged, file);
			ceiling = reserved;
		} catch (IOException | RuntimeException failure) {
			warn("could not be saved: " + failure.getClass().getSimpleName());
		}
	}

	private void warn(String problem) {
		if (warned) return;
		warned = true;
		warning.accept("Vote totals order file " + file.getFileName() + " " + problem
				+ ". Totals may be ordered incorrectly if the system clock moves backward across a restart.");
	}
}
