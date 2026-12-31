package dev.ckg.orgphone;

import java.nio.file.*;
import org.eclipse.jgit.api.Git;
import org.eclipse.jgit.lib.RepositoryState;

public final class LifeGitTest {
  static final String message="test";
  static void check(boolean condition){if(!condition)throw new AssertionError();}
  static void commit(Git g,String name,String contents)throws Exception{
    Files.writeString(g.getRepository().getWorkTree().toPath().resolve(name),contents);
    g.add().addFilepattern(name).call();
    g.commit().setMessage(message).setAuthor("Fixture","fixture@localhost")
        .setCommitter("Fixture","fixture@localhost").call();
  }
  public static void main(String[] args)throws Exception{
    Path root=Path.of(args[0]), remote=root.resolve("origin"), local=root.resolve("galaxy");
    String url=remote.toUri().toString();
    try(Git server=Git.init().setDirectory(remote.toFile()).setInitialBranch("main").call()){
      commit(server,"info.org","baseline\n");
      server.getRepository().getConfig().setString("receive",null,"denyCurrentBranch","ignore");
      server.getRepository().getConfig().save();
      try(Git g=Git.cloneRepository().setURI(url).setDirectory(local.toFile()).call()){
        var repo=g.getRepository();
        repo.getConfig().setString("user",null,"name","Fixture");
        repo.getConfig().setString("user",null,"email","fixture@localhost");
        repo.getConfig().save();
        String base=repo.resolve("HEAD").name();
        Files.writeString(local.resolve("extra.org"),"untracked\n");
        LifeGit.sync(local,url,null,true,false,System.out::println);
        check(repo.resolve("HEAD").name().equals(base));
        commit(server,"remote.org","other\n");
        Files.writeString(local.resolve("info.org"),"phone\n");
        LifeGit.sync(local,url,null,false,false,System.out::println);
        check(Files.exists(local.resolve("remote.org")));
        check(g.status().call().getUntracked().contains("extra.org"));
        check(!repo.resolve("HEAD").equals(server.getRepository().resolve("HEAD")));
        LifeGit.sync(local,url,null,true,false,System.out::println);
        check(repo.resolve("HEAD").equals(server.getRepository().resolve("HEAD")));
        check(repo.resolve("HEAD").equals(repo.resolve(LifeGit.UPSTREAM)));
        g.add().addFilepattern("extra.org").call();
        try {LifeGit.sync(local,url,null,true,false,s->{});throw new AssertionError();}
        catch(LifeGit.Stopped expected){check(g.status().call().getAdded().contains("extra.org"));}
        g.reset().addPath("extra.org").call();
        // Simulate a second writer from the same parent.
        server.reset().setMode(org.eclipse.jgit.api.ResetCommand.ResetType.HARD).call();
        commit(server,"info.org","desktop\n");
        var upstream=server.getRepository().resolve("HEAD");
        Files.writeString(local.resolve("info.org"),"android\n");
        try {LifeGit.sync(local,url,null,true,false,System.out::println);throw new AssertionError();}
        catch(LifeGit.Stopped expected){
          check(repo.getRepositoryState()==RepositoryState.SAFE);
          check(Files.readString(local.resolve("info.org")).equals("android\n"));
          check(server.getRepository().resolve("HEAD").equals(upstream));
          check(g.log().setMaxCount(1).call().iterator().next().getShortMessage().startsWith("org: sync galaxy @"));
        }
        System.out.println("Life fetch, tracked edits, no-push, rebase, push, staged refusal and conflict recovery passed");
      }
    }
  }
}
