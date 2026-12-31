package dev.ckg.orgphone;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import org.eclipse.jgit.api.Git;
import org.eclipse.jgit.diff.*;
import org.eclipse.jgit.treewalk.TreeWalk;
import org.eclipse.jgit.lib.FileMode;
import java.nio.file.Path;
import org.eclipse.jgit.lib.PersonIdent;

final class NotesGit {
  static final ExecutorService worker = Executors.newSingleThreadExecutor();

  static String changes(Path notes, String name, byte[] current) throws Exception {
    if (!name.matches("[^.#/][^/]*\\.org") || name.indexOf('/') >= 0)
      throw new IOException("Invalid Org path");
    byte[] base = null;
    if (Files.isDirectory(notes.resolve(".git"))) {
      try (Git git = Git.open(notes.toFile())) {
        var repo = git.getRepository();
        var tree = repo.resolve("HEAD^{tree}");
        if (tree != null) {
          try (TreeWalk entry = TreeWalk.forPath(repo, name, tree)) {
            if (entry != null && entry.getFileMode(0).equals(FileMode.REGULAR_FILE))
              base = repo.open(entry.getObjectId(0)).getBytes(2 * 1024 * 1024);
          }
        }
      }
    }
    if (base == null) {
      Path file = notes.resolve(name);
      base = Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) && Files.size(file)<2097152
          ? Files.readAllBytes(file) : new byte[0];
    }
    StringBuilder out = new StringBuilder();
    for (Edit edit : new HistogramDiff().diff(RawTextComparator.DEFAULT,
        new RawText(base), new RawText(current))) {
      String kind = edit.getLengthA()==0 ? "A" : edit.getLengthB()==0 ? "D" : "M";
      out.append("/").append(kind).append(",").append(edit.getBeginB())
          .append(",").append(Math.max(1,edit.getLengthB()));
      if (out.length()>32000) break;
    }
    return out.toString();
  }

  static String save(File notes) throws Exception {
    try (Git git = Git.init().setDirectory(notes).setInitialBranch("main").call()) {
      var status = git.status().call();
      if (!status.getAdded().isEmpty() || !status.getChanged().isEmpty()
          || !status.getRemoved().isEmpty() || !status.getConflicting().isEmpty()) {
        throw new IOException("Existing staged changes");
      }
      File[] files = notes.listFiles();
      if (files == null) throw new IOException("Missing notes directory");
      for (File f : files) {
        if (Files.isRegularFile(f.toPath(), LinkOption.NOFOLLOW_LINKS)
            && f.getName().matches("[^.#].*\\.org")) {
          git.add().addFilepattern(f.getName()).call();
        }
      }
      status = git.status().call();
      if (!status.getAdded().isEmpty() || !status.getChanged().isEmpty()) {
        PersonIdent who = new PersonIdent("Phonemacs", "phone@localhost");
        git.commit().setAuthor(who).setCommitter(who).setMessage("Save Org notes").call();
      }
      return git.getRepository().resolve("HEAD").abbreviate(8).name();
    }
  }
}
