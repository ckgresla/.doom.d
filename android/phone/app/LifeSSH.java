package dev.ckg.orgphone;

import android.security.keystore.KeyGenParameterSpec;
import android.security.keystore.KeyProperties;
import com.jcraft.jsch.*;
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.security.KeyStore;
import java.util.Arrays;
import javax.crypto.Cipher;
import javax.crypto.KeyGenerator;
import javax.crypto.spec.GCMParameterSpec;
import org.eclipse.jgit.api.TransportConfigCallback;
import org.eclipse.jgit.transport.SshTransport;
import org.eclipse.jgit.transport.ssh.jsch.JschConfigSessionFactory;
import org.eclipse.jgit.transport.ssh.jsch.OpenSshConfig;
import org.eclipse.jgit.util.FS;

final class LifeSSH extends JschConfigSessionFactory implements AutoCloseable {
  // Pinned GitHub host key from docs.github.com/en/authentication/keeping-your-account-and-data-secure/githubs-ssh-key-fingerprints
  static final String HOST="github.com ecdsa-sha2-nistp256 AAAAE2VjZHNhLXNoYTItbmlzdHAyNTYAAAAIbmlzdHAyNTYAAABBBEmKSENjQEezOmxkZMy7opKgwFB9nkt5YRrYMjNuG5N87uRgg6CLrbo5wAdT/y6v0mKV0U2w0WZ2YB/++Tpockg=\n";
  static final String ALIAS="dev.ckg.orgphone.life.v1";
  private final JSch client=new JSch();

  static void importIdentity(Path target,byte[] bytes) throws Exception {
    try{
      if(Files.exists(target))throw new IOException("Already configured");
      JSch test=new JSch();
      try{
        test.addIdentity("Life",bytes.clone(),null,null);
        Identity identity=test.getIdentityRepository().getIdentities().firstElement();
        if(identity.isEncrypted() || !"ssh-ed25519".equals(identity.getAlgName()))
          throw new IOException("Expected unlocked Ed25519 identity");
      }finally{test.removeAllIdentity();}
      KeyGenerator generator=KeyGenerator.getInstance(KeyProperties.KEY_ALGORITHM_AES,"AndroidKeyStore");
      generator.init(new KeyGenParameterSpec.Builder(ALIAS,KeyProperties.PURPOSE_ENCRYPT|KeyProperties.PURPOSE_DECRYPT)
        .setKeySize(256).setBlockModes(KeyProperties.BLOCK_MODE_GCM)
        .setEncryptionPaddings(KeyProperties.ENCRYPTION_PADDING_NONE).build());
      Cipher cipher=Cipher.getInstance("AES/GCM/NoPadding");
      cipher.init(Cipher.ENCRYPT_MODE,generator.generateKey());
      byte[] ciphertext=cipher.doFinal(bytes);
      if(cipher.getIV().length!=12)throw new IOException("Unexpected IV length");
      Path temp=Files.createTempFile(target.getParent(),"identity-",null);
      try(OutputStream out=Files.newOutputStream(temp)){
        out.write(cipher.getIV());out.write(ciphertext);
      }
      Files.move(temp,target,StandardCopyOption.ATOMIC_MOVE);
    }finally{Arrays.fill(bytes,(byte)0);}
  }

  LifeSSH(Path identity) throws Exception {
    if(!Files.isRegularFile(identity,LinkOption.NOFOLLOW_LINKS))
      throw new LifeGit.Stopped("Life SSH key is not configured.");
    KeyStore store=KeyStore.getInstance("AndroidKeyStore");
    store.load(null);
    byte[] blob=Files.readAllBytes(identity);
    Cipher cipher=Cipher.getInstance("AES/GCM/NoPadding");
    cipher.init(Cipher.DECRYPT_MODE,store.getKey(ALIAS,null),new GCMParameterSpec(128,blob,0,12));
    client.setKnownHosts(new ByteArrayInputStream(HOST.getBytes(StandardCharsets.US_ASCII)));
    byte[] raw=cipher.doFinal(blob,12,blob.length-12);
    try{client.addIdentity("Life",raw,null,null);}finally{Arrays.fill(raw,(byte)0);}
  }

  @Override protected Session createSession(OpenSshConfig.Host hc,String user,String host,int port,FS fs)
      throws JSchException {
    if(!"git".equals(user)||!"github.com".equals(host)||port!=22)throw new JSchException("Unexpected destination");
    return client.getSession("git","github.com",22);
  }
  @Override protected void configure(OpenSshConfig.Host hc,Session session){
    session.setConfig("StrictHostKeyChecking","yes");
    session.setConfig("server_host_key","ecdsa-sha2-nistp256");
    session.setConfig("PreferredAuthentications","publickey");
    session.setConfig("PubkeyAcceptedAlgorithms","ssh-ed25519");
    session.setConfig("kex","ecdh-sha2-nistp256,ecdh-sha2-nistp384");
    session.setConfig("cipher.c2s","aes256-ctr,aes128-ctr");
    session.setConfig("cipher.s2c","aes256-ctr,aes128-ctr");
    session.setConfig("mac.c2s","hmac-sha2-256-etm@openssh.com,hmac-sha2-256");
    session.setConfig("mac.s2c","hmac-sha2-256-etm@openssh.com,hmac-sha2-256");
  }
  TransportConfigCallback transport(){
    return t->{
      if(!(t instanceof SshTransport)||!"github.com".equals(t.getURI().getHost())
          ||!"git".equals(t.getURI().getUser())||!"ckgresla/life.git".equals(t.getURI().getPath()))
        throw new IllegalArgumentException("Unexpected remote");
      ((SshTransport)t).setSshSessionFactory(this);
    };
  }
  @Override public void close() throws JSchException {client.removeAllIdentity();}
}
