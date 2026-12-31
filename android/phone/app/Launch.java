package dev.ckg.orgphone;
import android.app.Activity;
import android.content.Intent;
import android.os.Bundle;

public final class Launch extends Activity {
  @Override public void onCreate(Bundle state) {
    super.onCreate(state);
    // Never forward startup arguments or paths from other apps.
    startActivity(new Intent().setClassName(this, "org.gnu.emacs.EmacsActivity"));
    finish();
  }
}
