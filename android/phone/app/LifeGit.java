package dev.ckg.orgphone;

import java.io.*;
import java.nio.file.*;
import java.text.SimpleDateFormat;
import java.util.*;
import java.util.function.Consumer;
import org.eclipse.jgit.api.*;
import org.eclipse.jgit.lib.*;
import org.eclipse.jgit.revwalk.RevWalk;
import org.eclipse.jgit.transport.*;

/** Explicit Life sync only. All callers run on the single Git worker. */
final class LifeGit {
  static final String ORIGIN="git@github.com:ckgresla/life.git";
  static final String MAIN="refs/heads/main", UPSTREAM="refs/remotes/origin/main";
  static final class Stopped extends IOException {
    Stopped(String reason){super(reason);}
  }
  static void require(boolean ok,String message) throws Stopped {
    if(!ok)throw new Stopped(message);
  }
  static void cloneBundle(File bundle,Path home,String head) throws Exception {
    Path dest=home.resolve("life");
    require(!Files.exists(dest,LinkOption.NOFOLLOW_LINKS),"Life already exists");
    Path stage=Files.createTempDirectory(home,".life-import-");
    try {
      try(Git git=Git.cloneRepository().setURI(bundle.toURI().toString())
            .setDirectory(stage.toFile()).setBranch(MAIN)
            .setBranchesToClone(Collections.singleton(MAIN)).call()){
        Repository repo=git.getRepository();
        require(MAIN.equals(repo.getFullBranch()) && head.equals(repo.resolve("HEAD").name())
            && head.equals(repo.resolve(UPSTREAM).name()),"Unexpected Life revision");
        require(Files.isRegularFile(stage.resolve("org/info.org"),LinkOption.NOFOLLOW_LINKS)
            && git.status().call().isClean(),"Invalid checkout");
        StoredConfig c=repo.getConfig();
        c.setString("remote","origin","url",ORIGIN);
        c.setString("branch","main","remote","origin");
        c.setString("branch","main","merge",MAIN);
        c.setString("user",null,"name","ckgresla");
        c.setString("user",null,"email","ckgresla@users.noreply.github.com");
        c.save();
      }
      Files.move(stage,dest,StandardCopyOption.ATOMIC_MOVE);
    }finally{
      if(Files.exists(stage))org.eclipse.jgit.util.FileUtils.delete(stage.toFile(),
        org.eclipse.jgit.util.FileUtils.RECURSIVE|org.eclipse.jgit.util.FileUtils.RETRY);
    }
  }

  static void sync(Path root,String origin,TransportConfigCallback ssh,boolean push,
                   boolean includeNew,Consumer<String> log) throws Exception {
    require(!Files.isSymbolicLink(root) && Files.isDirectory(root.resolve(".git"),LinkOption.NOFOLLOW_LINKS),
            "Open the Life checkout first");
    try(Git git=Git.open(root.toFile())){
      Repository repo=git.getRepository();
      require(MAIN.equals(repo.getFullBranch()),"Expected main. Check the current branch.");
      require(repo.getRepositoryState()==RepositoryState.SAFE,"Finish the pending Git operation first.");
      StoredConfig c=repo.getConfig();
      require(origin.equals(c.getString("remote","origin","url"))
              && c.getStringList("remote","origin","url").length==1
              && c.getStringList("remote","origin","pushurl").length==0
              && "origin".equals(c.getString("branch","main","remote"))
              && MAIN.equals(c.getString("branch","main","merge")),"Unexpected Life remote or upstream.");
      Status status=git.status().call();
      require(status.getAdded().isEmpty() && status.getChanged().isEmpty()
          && status.getRemoved().isEmpty() && status.getConflicting().isEmpty(),
          "Index already staged or conflicted. No sync attempted.");
      log.accept("Fetching origin/main…");
      FetchCommand fetch=git.fetch().setRemote("origin").setTimeout(60)
          .setTagOpt(TagOpt.NO_TAGS).setRefSpecs(new RefSpec("+"+MAIN+":"+UPSTREAM));
      if(ssh!=null)fetch.setTransportConfigCallback(ssh);
      FetchResult fetched=fetch.call();
      ObjectId remote=repo.resolve(UPSTREAM);
      require(remote!=null && fetched.getAdvertisedRef(MAIN)!=null
          && remote.equals(fetched.getAdvertisedRef(MAIN).getObjectId()),"Fetch did not update origin/main.");
      log.accept("Fetched "+remote.abbreviate(8).name());
      git.add().addFilepattern(".").setUpdate(!includeNew).call();
      status=git.status().call();
      if(!status.getChanged().isEmpty() || !status.getRemoved().isEmpty() || !status.getAdded().isEmpty()){
        String date=new SimpleDateFormat("yyyy-MM-dd HH:mm:ss Z",Locale.ROOT).format(new Date());
        String msg="org: sync galaxy @ "+date;
        ObjectId commit=git.commit().setMessage(msg).call();
        log.accept(commit.abbreviate(8).name()+"  "+msg);
      }else log.accept("No tracked changes to commit.");
      ObjectId before=repo.resolve("HEAD");
      if(!before.equals(remote)){
        log.accept("Rebasing onto origin/main…");
        try{
          RebaseResult result=git.rebase().setUpstream(remote).setPreserveMerges(true).call();
          require(result.getStatus().isSuccessful(),"Rebase stopped. Local commit retained.");
        }catch(Exception problem){
          if(repo.getRepositoryState().isRebasing()){
            git.rebase().setOperation(RebaseCommand.Operation.ABORT).call();
          }
          require(repo.getRepositoryState()==RepositoryState.SAFE && before.equals(repo.resolve("HEAD")),
                  "Rebase needs manual attention. No push attempted.");
          throw new Stopped("Rebase canceled. Local commit retained. No push attempted.");
        }
      }else log.accept("Already up to date.");
      if(push && !repo.resolve("HEAD").equals(remote)){
        try(RevWalk walk=new RevWalk(repo)){
          require(walk.isMergedInto(walk.parseCommit(remote),walk.parseCommit(repo.resolve("HEAD"))),
              "Refusing a non-fast-forward push.");
        }
        log.accept("Pushing main…");
        PushCommand send=git.push().setRemote("origin").setTimeout(60).setForce(false)
            .setRefSpecs(new RefSpec(MAIN+":"+MAIN));
        if(ssh!=null)send.setTransportConfigCallback(ssh);
        boolean updated=false;
        for(PushResult result:send.call()){
          RemoteRefUpdate update=result.getRemoteUpdate(MAIN);
          require(update!=null && (update.getStatus()==RemoteRefUpdate.Status.OK ||
               update.getStatus()==RemoteRefUpdate.Status.UP_TO_DATE),"Push declined. Local commit retained.");
          updated=true;
        }
        require(updated,"Push unconfirmed. Check origin/main.");
        log.accept("Pushed main.");
      }else if(!push)log.accept("Push disabled.");
      log.accept("Life sync complete.");
    }
  }
}
