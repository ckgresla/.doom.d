package dev.ckg.orgphone;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import org.eclipse.jgit.api.Git;
import org.eclipse.jgit.lib.PersonIdent;

final class NotesGit {
  static final ExecutorService worker = Executors.newSingleThreadExecutor();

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
        PersonIdent who = new PersonIdent("Org Phone", "phone@localhost");
        git.commit().setAuthor(who).setCommitter(who).setMessage("Save Org notes").call();
      }
      return git.getRepository().resolve("HEAD").abbreviate(8).name();
    }
  }
}
