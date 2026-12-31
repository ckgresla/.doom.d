package dev.ckg.orgphone;

import java.nio.file.Files;
import java.nio.file.Path;
import org.eclipse.jgit.api.Git;

public final class NotesGitTest {
  public static void main(String[] args) throws Exception {
    Path notes = Path.of(args[0]);
    Path page = notes.resolve("info.org");
    Files.writeString(page, "* Sample\n");
    Files.writeString(notes.resolve("personal.org.gpg"), "opaque fixture");
    Files.writeString(notes.resolve(".#info.org"), "lock");
    Files.writeString(notes.resolve("info.org~"), "backup");
    Files.writeString(notes.resolve("private.txt"), "excluded fixture");
    String first = NotesGit.save(notes.toFile());
    if (!first.equals(NotesGit.save(notes.toFile()))) throw new AssertionError("empty commit");
    Files.writeString(page, "* Sample\n** Second\n");
    if (first.equals(NotesGit.save(notes.toFile()))) throw new AssertionError("missed update");
    String[] edits = {"* Sample\n** Second\n", "* Sample\nNew\n** Second\n", "* Edit\n** Second\n", "** Second\n"};
    String[] expected = {"","/A,1,1","/M,0,1","/D,0,1"};
    for (int i=0;i<edits.length;i++) {
      String actual = NotesGit.changes(notes,"info.org",edits[i].getBytes());
      if (!actual.equals(expected[i])) throw new AssertionError("Gutter mismatch " + actual);
    }
    try {
      NotesGit.changes(notes,"../outside.org",new byte[0]);
      throw new AssertionError("Outside notes accepted");
    } catch (java.io.IOException expectedError) {}
    try (Git git = Git.open(notes.toFile())) {
      if (git.getRepository().readDirCache().getEntryCount() != 1
          || git.getRepository().readDirCache().getEntry("info.org") == null)
        throw new AssertionError("unexpected files");
      if (!git.remoteList().call().isEmpty()) throw new AssertionError("unexpected remote");
    }
    System.out.println("Local Git checkpoint tests passed");
  }
}
