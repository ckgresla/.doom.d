package dev.ckg.orgphone;

import android.app.*;
import android.content.*;
import android.content.res.Configuration;
import android.graphics.*;
import android.graphics.drawable.*;
import android.os.*;
import android.text.TextUtils;
import android.view.*;
import android.widget.*;
import org.json.JSONArray;
import java.io.*;
import java.nio.file.*;
import java.nio.file.Path;
import java.util.*;
import java.util.concurrent.*;

final class Chrome {
  static final String EDITOR = "org.gnu.emacs.EmacsActivity";
  static final ExecutorService IO=Executors.newSingleThreadExecutor();
  static final class Lifecycle implements Application.ActivityLifecycleCallbacks {
    private final Map<Activity,Chrome> views=new HashMap<>();
    Lifecycle(Application app) {
      appearance(app, night(app));
      app.registerComponentCallbacks(new ComponentCallbacks(){
        public void onLowMemory(){}
        public void onConfigurationChanged(Configuration c){
          boolean dark = (c.uiMode & Configuration.UI_MODE_NIGHT_MASK) == Configuration.UI_MODE_NIGHT_YES;
          appearance(app, dark);
          for(Chrome v:views.values()) {v.theme(dark);v.send(dark?"dark":"light");}
        }
      });
    }
    void appearance(Context app, boolean dark){
      try { Files.write(new File(app.getFilesDir(),"appearance").toPath(),
            (dark?"dark":"light").getBytes("UTF-8")); }
      catch(IOException ex){android.util.Log.w("Phonemacs","Theme storage unavailable");}
    }
    // Android draws the starting window from the manifest before Java runs.
    // Keep its day/night choice when switching to the title-free editor.
    @Override public void onActivityPreCreated(Activity a,Bundle b){
      a.setTheme(night(a)?android.R.style.Theme_Material_NoActionBar:
                         android.R.style.Theme_Material_Light_NoActionBar);
    }
    public void onActivityCreated(Activity a,Bundle b){
      if(a.getClass().getName().equals(EDITOR)) views.put(a,new Chrome(a));
    }
    public void onActivityDestroyed(Activity a){Chrome v=views.remove(a); if(v!=null)v.watch.stopWatching();}
    public void onActivityPaused(Activity a){}
    public void onActivityResumed(Activity a){}
    public void onActivitySaveInstanceState(Activity a,Bundle b){}
    public void onActivityStopped(Activity a){}
    public void onActivityStarted(Activity a){}
  }
  static boolean night(Context c){
    return (c.getResources().getConfiguration().uiMode & Configuration.UI_MODE_NIGHT_MASK)==Configuration.UI_MODE_NIGHT_YES;
  }
  private final Activity a;
  private final LinearLayout root,top,mode,keys;
  private final View startup;
  private final TextView file,heading,separator,context,zoom;
  private final Icon left,more,cursor,star;
  private final FileObserver watch;
  private final Typeface mono,inter;
  private final Path home;
  private final float density;
  private int fg,bg,muted,key;
  private boolean dark,ime,collapsed,ready,reading,prompt;
  private int echoPixels;
  private JSONArray state=new JSONArray();
  private static final String[] MOD={"escape","tab","hide","alt","meta","shift","control"};
  private static final String[] LABEL={"Esc","Tab","⌄","Alt","Meta","Shift","Ctrl"};
  private int dp(float v){return Math.round(v*density);}
  private LinearLayout row(){LinearLayout l=new LinearLayout(a);l.setGravity(Gravity.CENTER_VERTICAL);return l;}
  private TextView text(String label,int size){
    TextView t=new TextView(a);
    t.setSingleLine();t.setText(label);t.setTextSize(size);t.setGravity(Gravity.CENTER_VERTICAL);
    t.setIncludeFontPadding(false);t.setEllipsize(TextUtils.TruncateAt.END);
    t.setTypeface(inter);t.setTextColor(fg);
    return t;
  }
  private static final int F=-1, W=-2;
  Chrome(Activity activity) {
    a=activity; density=a.getResources().getDisplayMetrics().density;home=a.getFilesDir().toPath();
    mono=Typeface.createFromFile(home.resolve("fonts/JetBrainsMonoNL-Regular.ttf").toFile());
    inter=Typeface.createFromFile(home.resolve("fonts/Inter-Regular.ttf").toFile());
    root=new LinearLayout(a){
      @Override public boolean dispatchKeyEvent(KeyEvent event){
        return cursorEvent(event)||super.dispatchKeyEvent(event);
      }
    };
    root.setOrientation(LinearLayout.VERTICAL);
    top=row();mode=row();keys=row();
    ViewGroup content=a.findViewById(android.R.id.content);
    View editor=content.getChildAt(0);
    content.removeView(editor);
    editor.setFitsSystemWindows(false);
    content.addView(root,new FrameLayout.LayoutParams(F,F));
    root.addView(top,F,dp(46));
    FrameLayout stage=new FrameLayout(a);
    stage.addView(editor,F,F);
    // Emacs paints its initial backing store before Doom sets the frame face.
    // Keep it laid out and drawing beneath a solid surface until state arrives.
    startup=new View(a);
    startup.setClickable(true);
    stage.addView(startup,F,F);
    // Allow startup errors or the minimal benchmark profile to remain visible.
    root.postDelayed(()->startup.setVisibility(View.GONE),8000);
    zoom=text("",14);zoom.setVisibility(View.GONE);
    zoom.setPadding(dp(14),dp(6),dp(14),dp(6));
    FrameLayout.LayoutParams badge=new FrameLayout.LayoutParams(W,W,Gravity.TOP|Gravity.CENTER_HORIZONTAL);
    badge.topMargin=dp(8);stage.addView(zoom,badge);
    root.addView(stage,new LinearLayout.LayoutParams(F,0,1));
    root.addView(mode,F,dp(42));
    root.addView(keys,F,dp(48));
    top.setPadding(dp(6),0,dp(6),0);
    left=new Icon("Files",v->menu(false));
    more=new Icon("Settings",v->menu(true));
    top.addView(left,dp(48),F);
    context=text("",15);context.setGravity(Gravity.CENTER);
    context.setEllipsize(TextUtils.TruncateAt.START);
    context.setOnClickListener(v->send("sync".equals(state.optString(11))?"life-quit":"dired".equals(state.optString(11))?"up":"back"));
    top.addView(context,new LinearLayout.LayoutParams(0,F,1));
    top.addView(more,dp(48),F);
    mode.setPadding(dp(6),0,dp(6),0);
    cursor=new Icon("Normal",v->send("mode"));
    star=new Icon("M-x",v->send("mx"));
    file=text("",14);separator=text("  ›  ",15);heading=text("",14);
    file.setMaxWidth(dp(148));
    file.setOnClickListener(v->send("buffers"));
    heading.setOnClickListener(v->send("headings"));
    file.setContentDescription("Switch buffer");heading.setContentDescription("Find a heading");
    mode.addView(cursor,dp(48),F);mode.addView(file,W,F);mode.addView(separator,W,F);
    mode.addView(heading,new LinearLayout.LayoutParams(0,F,1));mode.addView(star,dp(48),F);
    keys.setPadding(dp(6),dp(3),dp(6),dp(4));
    for(int i=0;i<LABEL.length;i++){
      final String cmd=MOD[i];TextView t=text(LABEL[i],13);t.setGravity(Gravity.CENTER);
      t.setTypeface(cmd.equals("hide")?inter:mono);t.setContentDescription(cmd);
      LinearLayout.LayoutParams par=new LinearLayout.LayoutParams(0,F,1);
      par.setMargins(dp(2),0,dp(2),0);keys.addView(t,par);
      t.setOnClickListener(v->{
        if(cmd.equals("hide")){collapsed=true;update();return;}
        if(cmd.equals("escape")) escape(false);
        else send(cmd);
      });
      // Press feedback survives an asynchronous state refresh and covers quick taps.
      t.setOnTouchListener((v,e)->{
        switch(e.getActionMasked()){
          case MotionEvent.ACTION_DOWN:
            v.setTag(Boolean.TRUE); v.animate().scaleX(.94f).scaleY(.94f).setDuration(55).start();
            update(); break;
          case MotionEvent.ACTION_UP:
          case MotionEvent.ACTION_CANCEL:
            v.animate().scaleX(1).scaleY(1).setDuration(110).start();
            v.postDelayed(()->{if(!v.isPressed()){v.setTag(null);update();}},225); break;
        }
        return false;
      });
    }
    root.setOnApplyWindowInsetsListener((v,in)->{
      int bottom=in.getSystemWindowInsetBottom();
      boolean open=bottom>dp(110);
      if(!open)collapsed=false;
      ime=open;
      v.setPadding(in.getSystemWindowInsetLeft(),in.getSystemWindowInsetTop(),in.getSystemWindowInsetRight(),bottom);
      keys.setVisibility(ime&&!collapsed&&ready?View.VISIBLE:View.GONE);
      return in.consumeSystemWindowInsets();
    });
    theme(night(a));
    watch=new FileObserver(home.toFile(),FileObserver.MOVED_TO){
      public void onEvent(int event,String name){if("editor-state".equals(name)) read();
        if("git-request".equals(name)) checkpoint();
        if("life-request".equals(name)) syncLife();
        if("book-request".equals(name)) IO.execute(()->{
          try{
            Path file=home.resolve(name);
            JSONArray args=new JSONArray(new String(Files.readAllBytes(file),"UTF-8"));
            if(Files.deleteIfExists(file)) root.post(()->a.startActivity(
              new Intent(a,Books.class).putExtra("book",args.isNull(0)?"":args.optString(0))
                .putExtra("position",args.optDouble(1,-1))));
          }catch(Exception ignored){}
        });
        if("echo-layout".equals(name)) echo();
        if(name!=null && name.matches("diff-[0-9]+")) diff(name);}
    };
    watch.startWatching();
    root.post(()->{root.requestApplyInsets();read();echo();});
  }
  // IMEs send individual virtual d-pad events during a spacebar drag.
  // Combine bursts once per frame. Never accelerate a hardware keyboard.
  private int lastArrow,run,dx,dy;
  private long lastMotion;
  private boolean cursorPending;
  private boolean cursorEvent(KeyEvent e){
    int k=e.getKeyCode();
    if(k<KeyEvent.KEYCODE_DPAD_UP||k>KeyEvent.KEYCODE_DPAD_RIGHT||!ready||!ime||prompt||
       (e.getDeviceId()>=0&&(e.getFlags()&KeyEvent.FLAG_SOFT_KEYBOARD)==0)||
       !e.hasNoModifiers()||!state.optString(7).isEmpty()||!state.optString(8).isEmpty()||
       state.optInt(12)==0||!Arrays.asList("normal","insert").contains(state.optString(1)))return false;
    if(e.getAction()!=KeyEvent.ACTION_DOWN)return true;
    long now=e.getEventTime(),dt=now-lastMotion;
    run=(lastArrow==k&&dt>=0&&dt<105)?run+1:1;
    int step=run<3?1:dt<36?4:dt<65?3:2;
    lastArrow=k;lastMotion=now;
    if(k==KeyEvent.KEYCODE_DPAD_LEFT)dx-=step;
    if(k==KeyEvent.KEYCODE_DPAD_RIGHT)dx+=step;
    if(k==KeyEvent.KEYCODE_DPAD_UP)dy-=Math.min(step,2);
    if(k==KeyEvent.KEYCODE_DPAD_DOWN)dy+=Math.min(step,2);
    if(!cursorPending){
      cursorPending=true;
      root.postOnAnimation(()->{
        cursorPending=false;
        if(dx!=0||dy!=0)send("cursor/"+dx+"/"+dy);
        dx=dy=0;
      });
    }
    return true;
  }
  private void diff(String name) {
    NotesGit.worker.execute(()->{
      Path file=home.resolve(name);
      try {
        byte[] input=Files.readAllBytes(file);
        Files.deleteIfExists(file);
        int offset=0;
        while(offset<input.length && input[offset]!=10) offset++;
        String page=new String(input,0,offset,"UTF-8");
        String edits=NotesGit.changes(home.resolve(page.startsWith("org/")?"life":"notes"),page,
            Arrays.copyOfRange(input,offset+1,input.length));
        send("diff/"+name.substring(5)+edits);
      }catch(Exception|LinkageError e){
        android.util.Log.w("Phonemacs","Gutter unavailable: "+e.getClass().getSimpleName());
      }finally{try{Files.deleteIfExists(file);}catch(IOException ignored){}}
    });
  }
  private void syncLife(){
    NotesGit.worker.execute(()->{
      Path request=home.resolve("life-request");
      try{
        String options=new String(Files.readAllBytes(request),"UTF-8");
        if(!Files.deleteIfExists(request) || !options.matches("[01]{2}"))return;
        try(LifeSSH ssh=new LifeSSH(a.getNoBackupFilesDir().toPath().resolve("life.key"))){
          LifeGit.sync(home.resolve("life"),LifeGit.ORIGIN,ssh.transport(),
              options.charAt(0)=='1',options.charAt(1)=='1',line->send("life/log/"+line));
        }
        send("life/ok");
      }catch(NoSuchFileException missing){
        if(missing.getFile()==null || !missing.getFile().equals(request.toString()))
          send("life/error/Missing Life file. Check the checkout.");
      }catch(LifeGit.Stopped e){
        send("life/error/"+e.getMessage());
      }catch(Exception|LinkageError e){
        // Never copy transport output, credentials or note contents into UI logs.
        String problem=e.getClass().getSimpleName();
        for(Throwable t=e;t!=null;t=t.getCause()){
          if(t instanceof java.net.UnknownHostException)problem="Cannot reach GitHub. Check your network";
          if(t instanceof com.jcraft.jsch.JSchException)problem="SSH connection or authentication failed";
        }
        send("life/error/"+problem+". Check Git status before retrying.");
      }
    });
  }
  private void checkpoint(){
    NotesGit.worker.execute(()->{
      try {
        String hash=NotesGit.save(home.resolve("notes").toFile());
        send("git-saved/"+hash);
      }catch(Exception|LinkageError e){
        android.util.Log.w("Phonemacs","Local Git failed: "+e.getClass().getName());
        if ((a.getApplicationInfo().flags & 2)!=0) android.util.Log.w("Phonemacs","Debug Git",e);
        send("git-failed");
      }
    });
  }
  private void echo(){
    IO.execute(()->{
      try{
        String layout=new String(Files.readAllBytes(home.resolve("echo-layout")),"UTF-8");
        int overlap=layout.matches("[0-9]+") ? Integer.parseInt(layout) : 0;
        root.post(()->{
          prompt=layout.equals("prompt");
          reading=prompt||layout.equals("echo");
          echoPixels=Math.min(dp(40),overlap);
          update();
        });
      }catch(IOException ignored){}
    });
  }
  private void read(){
    IO.execute(()->{
      try{
        JSONArray next=new JSONArray(new String(Files.readAllBytes(home.resolve("editor-state")),"UTF-8"));
        root.post(()->{
          boolean changed=ready && state.optInt(16)!=next.optInt(16)
              && state.optString(0).equals(next.optString(0));
          if(!ready)root.postOnAnimation(()->startup.setVisibility(View.GONE));
          state=next;ready=true;update();
          if(changed)showZoom();
        });
      }catch(Exception e){ /* No state until the first buffer is ready. */ }
    });
  }
  private void send(String cmd){
    if(!ready)return;
    IO.execute(()->{
      try {
        Path dir=Files.createDirectories(home.resolve("incoming"));
        Path temp=Files.createTempFile(home,"tap",null);
        Files.write(temp,cmd.getBytes("UTF-8"));
        Files.move(temp,dir.resolve(String.format(Locale.ROOT,"%019d",System.nanoTime())),StandardCopyOption.ATOMIC_MOVE);
      } catch(IOException ex){root.post(()->Toast.makeText(a,"Editor action unavailable",Toast.LENGTH_SHORT).show());}
    });
  }
  void theme(boolean nightMode){
    if(dark!=nightMode && active!=null)active.dismiss();
    dark=nightMode;bg=dark?0xff18181b:Color.WHITE;fg=dark?Color.WHITE:Color.BLACK;
    muted=dark?0xffb7bdc5:0xff68717c;key=dark?0xff28282e:0xfff2f2f5;
    startup.setBackgroundColor(bg);
    root.setBackgroundColor(bg);
    a.getWindow().setBackgroundDrawable(new ColorDrawable(bg));
    Window w=a.getWindow();w.setStatusBarColor(bg);w.setNavigationBarColor(bg);
    w.getDecorView().setSystemUiVisibility(dark?0:View.SYSTEM_UI_FLAG_LIGHT_STATUS_BAR|View.SYSTEM_UI_FLAG_LIGHT_NAVIGATION_BAR);
    update();
  }
  private GradientDrawable rounded(int color,int radius){
    GradientDrawable d=new GradientDrawable();d.setColor(color);d.setCornerRadius(dp(radius));return d;
  }
  private final Runnable hideZoom=()->fadeZoom();
  private void fadeZoom(){
    zoom.animate().alpha(0).setDuration(160).withEndAction(()->zoom.setVisibility(View.GONE)).start();
  }
  private void showZoom(){
    zoom.animate().cancel();zoom.removeCallbacks(hideZoom);
    zoom.setText(state.optInt(16)+"%");zoom.setBackground(rounded(fg,18));zoom.setTextColor(bg);
    zoom.setAlpha(1);zoom.setVisibility(View.VISIBLE);zoom.postDelayed(hideZoom,1100);
  }
  private void update(){
    mode.setBackgroundColor(bg);
    LinearLayout.LayoutParams bar=(LinearLayout.LayoutParams)mode.getLayoutParams();
    if(bar.topMargin!=-echoPixels){bar.topMargin=-echoPixels;mode.setLayoutParams(bar);}
    mode.setVisibility(ready&&!reading&&state.optInt(4)==0?View.VISIBLE:View.GONE);
    keys.setVisibility(ime&&!collapsed&&ready?View.VISIBLE:View.GONE);
    top.setVisibility(ready?View.VISIBLE:View.GONE);
    file.setText(state.optString(0)+(state.optInt(3)>0?" •":""));
    heading.setText(state.optString(2));separator.setVisibility(heading.length()>0?View.VISIBLE:View.GONE);
    Typeface face=state.optInt(5)==1?inter:mono;
    file.setTypeface(face,Typeface.BOLD);heading.setTypeface(face);
    file.setTextColor(fg);heading.setTextColor(muted);separator.setTextColor(muted);
    String kind=state.optString(11);
    boolean sync="sync".equals(kind);
    boolean directory="dired".equals(kind),reader="help".equals(kind)||"info".equals(kind);
    // Consult can preview another buffer while the command still belongs
    // to its original window. Do not offer a stale Up/Back target.
    context.setVisibility(prompt?View.INVISIBLE:View.VISIBLE);
    context.setTextColor(fg);context.setEnabled(directory||reader||sync);
    context.setText(sync?"‹  Life sync":directory?"↑  "+state.optString(17):reader?"‹  "+("info".equals(kind)?"Info":"Help"):"");
    heading.setContentDescription(directory?"Parent directory":"org".equals(kind)?"Find a heading":
        "code".equals(kind)?"Find a symbol":"Search buffer");
    cursor.setContentDescription(state.optString(1)+" mode");
    for(Icon i:new Icon[]{left,more,cursor,star}) i.invalidate();
    for(int i=0;i<keys.getChildCount();i++){
      TextView t=(TextView)keys.getChildAt(i);
      boolean armed=state.optString(7).contains(MOD[i]),locked=state.optString(8).contains(MOD[i]);
      boolean tap=Boolean.TRUE.equals(t.getTag());
      t.setTextColor(tap||locked?bg:armed?(dark?0xff18181b:Color.WHITE):fg);
      t.setBackground(rounded(tap||locked?fg:armed?(dark?0xffc9cbff:0xff675a9f):key,8));
      t.setPaintFlags(locked?t.getPaintFlags()|Paint.UNDERLINE_TEXT_FLAG:t.getPaintFlags()&~Paint.UNDERLINE_TEXT_FLAG);
      if(Build.VERSION.SDK_INT>=30)t.setStateDescription(locked?"Locked":armed?"Next key":null);
    }
  }
  private void escape(boolean recover){
    // read-event, partial prefixes, and recursive edits can consume ordinary Lisp events.
    // Deliver the real keyboard interrupt first, then reset the UI once Emacs unwinds.
    long now=SystemClock.uptimeMillis();
    for(int action:new int[]{KeyEvent.ACTION_DOWN,KeyEvent.ACTION_UP})
      a.dispatchKeyEvent(new KeyEvent(now,now,action,KeyEvent.KEYCODE_G,0,
        KeyEvent.META_CTRL_ON|KeyEvent.META_CTRL_LEFT_ON, KeyCharacterMap.VIRTUAL_KEYBOARD,0,
        KeyEvent.FLAG_SOFT_KEYBOARD, InputDevice.SOURCE_KEYBOARD));
    root.postDelayed(()->send(recover?"recover":"escape"),95);
  }
  private Dialog active;
  private void menu(boolean right){
    if(!ready || active!=null)return;
    LinearLayout list=new LinearLayout(a);list.setOrientation(LinearLayout.VERTICAL);
    ScrollView scroll=new ScrollView(a);scroll.addView(list);
    list.setPadding(dp(12),dp(right?10:0),dp(12),dp(12));
    Dialog win=new Dialog(a,right?android.R.style.Theme_Material_Dialog_NoActionBar:
                            android.R.style.Theme_Material_NoActionBar);
    active=win;
    win.setOnDismissListener(d->active=null);
    win.setCanceledOnTouchOutside(true);
    if(right) win.setContentView(scroll);
    else{
      LinearLayout panel=new LinearLayout(a);panel.setOrientation(LinearLayout.VERTICAL);
      panel.setOnApplyWindowInsetsListener((v,in)->{
        v.setPadding(in.getSystemWindowInsetLeft(),in.getSystemWindowInsetTop(),
                     in.getSystemWindowInsetRight(),in.getSystemWindowInsetBottom());
        return in.consumeSystemWindowInsets();
      });
      LinearLayout header=row();header.setPadding(dp(25),0,dp(8),0);
      TextView title=text("Commands",19);title.setTypeface(inter,Typeface.BOLD);title.setAccessibilityHeading(true);
      header.addView(title,new LinearLayout.LayoutParams(0,F,1));
      header.addView(new Icon("Close",v->win.dismiss()),dp(48),F);
      panel.addView(header,F,dp(58));
      panel.addView(scroll,new LinearLayout.LayoutParams(F,0,1));
      win.setContentView(panel);
    }
    Window window=win.getWindow();
    window.setBackgroundDrawable(rounded(bg,right?22:0));
    if(!right){
      window.setStatusBarColor(bg);window.setNavigationBarColor(bg);
      window.getDecorView().setSystemUiVisibility(dark?0:View.SYSTEM_UI_FLAG_LIGHT_STATUS_BAR|View.SYSTEM_UI_FLAG_LIGHT_NAVIGATION_BAR);
    }
    window.setDimAmount(dark?.50f:.24f);
    window.setGravity(Gravity.CENTER);
    window.setSoftInputMode(WindowManager.LayoutParams.SOFT_INPUT_ADJUST_RESIZE);
    window.getDecorView().setClipToOutline(true);
    if(right){
      item(win,list,"Escape","C-g","recover");
      item(win,list,"Open keyboard","","keyboard");
      section(list,"Display");
      LinearLayout sizes=row();
      for(String option:new String[]{"−",state.optInt(16)+"%","+"}){
        TextView button=text(option,option.endsWith("%")?15:21);
        button.setGravity(Gravity.CENTER);button.setBackground(rounded(key,12));
        String action=option.equals("−")?"zoom-out":option.equals("+")?"zoom-in":"zoom-reset";
        button.setContentDescription(action);
        button.setOnClickListener(v->{win.dismiss();send(action);});
        LinearLayout.LayoutParams par=new LinearLayout.LayoutParams(0,dp(44),1);
        par.setMargins(dp(4),0,dp(4),0);sizes.addView(button,par);
      }
      list.addView(sizes,F,dp(56));
      item(win,list,state.optInt(5)>0?"JetBrains Mono NL":"Inter",state.optInt(5)>0?"SPC t x":"SPC t n","font");
      item(win,list,state.optInt(4)>0?"Show mode line":"Hide mode line","SPC t m","bar");
      if(state.optInt(12)>0){
        item(win,list,state.optInt(6)>0?"Turn off Auto Fill":"Turn on Auto Fill","SPC t a","fill");
        item(win,list,state.optInt(14)>0?"Hide column guide":"Show column guide","","guide");
      }
    }else{
      item(win,list,"Dashboard","","dashboard");
      item(win,list,"Browse directory","Dired","directory");
      item(win,list,"Find file","SPC .","files");
      item(win,list,"Find in project","SPC SPC","project-files");
      item(win,list,"Open from Android","PDF · EPUB","import");
      item(win,list,"Switch buffer","SPC b b","buffers");
      item(win,list,"Bookmarks","C-x r b","bookmarks");
      item(win,list,"Capture","SPC n n","capture");
      item(win,list,"Agenda","SPC n a","agenda");
      if(state.optInt(18)>0)item(win,list,"Life directory","~/life","life-dir");
      if(state.optInt(19)>0)item(win,list,"Sync Life","SPC g S","life-sync");
      item(win,list,"All commands","M-x","mx");
      section(list,"Recent files");
      recentItems(win,list);
      item(win,list,"All recent files","SPC f r","recent");
    }
    win.show();
    if(!right){window.setLayout(F,F);return;}
    int width=Math.min(dp(356),root.getWidth()-dp(40));
    int height=Math.max(dp(140),root.getHeight()-root.getPaddingBottom()-root.getPaddingTop()-dp(48));
    list.measure(View.MeasureSpec.makeMeasureSpec(width,View.MeasureSpec.EXACTLY),
                 View.MeasureSpec.makeMeasureSpec(0,View.MeasureSpec.UNSPECIFIED));
    window.setLayout(width,Math.min(height,list.getMeasuredHeight()));
  }
  private void bookmarkMenu(){
    JSONArray saved=state.optJSONArray(10);
    ArrayList<String> names=new ArrayList<>();
    names.add("Set bookmark");
    names.add("All bookmarks");
    if(saved!=null)for(int i=0;i<saved.length();i++)names.add(saved.optString(i));
    new AlertDialog.Builder(a,dark?android.R.style.Theme_Material_Dialog_Alert:android.R.style.Theme_Material_Light_Dialog_Alert)
      .setTitle("Bookmarks").setItems(names.toArray(new String[0]),(d,i)->
        send(i==0?"set-bookmark":i==1?"bookmark":"jump/"+names.get(i))).show();
  }
  private void recentItems(Dialog win,LinearLayout list){
    // Emacs owns ordering. Include documents read before recentf integration, too.
    SharedPreferences prefs=a.getSharedPreferences("books",Context.MODE_PRIVATE);
    JSONArray files=state.optJSONArray(9);
    LinkedHashSet<String> paths=new LinkedHashSet<>();
    if(files!=null)for(int i=0;i<files.length();i++)paths.add(files.optString(i));
    ArrayList<String> older=new ArrayList<>();
    for(String k:prefs.getAll().keySet())if(k.startsWith("read:")&&!paths.contains(k.substring(5)))
      older.add(k.substring(5));
    older.sort((x,y)->Long.compare(prefs.getLong("read:"+y,0),prefs.getLong("read:"+x,0)));
    for(String path:older)if(paths.size()<10&&new File(path).isFile())paths.add(path);
    for(String path:paths){
      File f=new File(path);
      String title=prefs.getString("title:"+path,f.getName());
      item(win,list,title,"","recent/"+path);
      if(home.resolve("books").equals(f.toPath().getParent())){
        View entry=list.getChildAt(list.getChildCount()-1);
        entry.setOnLongClickListener(v->{
          new AlertDialog.Builder(a,dark?android.R.style.Theme_Material_Dialog_Alert:android.R.style.Theme_Material_Light_Dialog_Alert)
            .setTitle(title).setMessage("Remove this private copy? The original file is unaffected.")
            .setNegativeButton("Cancel",null).setPositiveButton("Remove",(d,i)->{
              if(f.delete()){
                prefs.edit().remove("read:"+path).remove("title:"+path).remove("place:"+path).apply();
                list.removeView(entry);send("forget/"+path);
              }else Toast.makeText(a,"Could not remove file",Toast.LENGTH_SHORT).show();
            }).show();
          return true;
        });
      }
    }
  }
  private void section(LinearLayout list,String label){
    if("Recent files".equals(label)){
      View divider=new View(a);divider.setBackgroundColor(key);
      LinearLayout.LayoutParams line=new LinearLayout.LayoutParams(F,dp(1));
      line.setMargins(dp(13),dp(14),dp(13),dp(6));list.addView(divider,line);
      TextView heading=text(label,19);heading.setTypeface(inter,Typeface.BOLD);heading.setAccessibilityHeading(true);
      heading.setPadding(dp(13),0,0,0);list.addView(heading,F,dp(58));return;
    }
    TextView title=text(label,13);title.setTextColor(muted);
    title.setPadding(dp(13),dp(6),0,0);title.setAccessibilityHeading(true);
    list.addView(title,F,dp(39));
  }
  private void item(Dialog win,LinearLayout list,String title,String shortcut,String action){
    LinearLayout v=row();v.setPadding(dp(13),0,dp(13),0);
    v.addView(text(title,15),new LinearLayout.LayoutParams(0,F,1));
    TextView binding=text(shortcut,12);binding.setTextColor(muted);binding.setTypeface(mono);v.addView(binding,W,F);
    v.setBackground(new RippleDrawable(android.content.res.ColorStateList.valueOf(key),null,rounded(fg,10)));
    v.setOnClickListener(x->{
      win.dismiss();
      if(action.equals("recover"))root.post(()->escape(true));
      else if(action.equals("bookmarks"))bookmarkMenu();
      else if(action.equals("keyboard")){
        collapsed=false;
        update();
        // The menu still owns the input window until dismissal completes.
        root.postDelayed(()->{
          if(a.isFinishing()||!root.isAttachedToWindow())return;
          send(action);
          if(Build.VERSION.SDK_INT>=30 && root.getWindowInsetsController()!=null)
            root.getWindowInsetsController().show(WindowInsets.Type.ime());
          else if(a.getCurrentFocus()!=null)
            a.getSystemService(android.view.inputmethod.InputMethodManager.class)
              .showSoftInput(a.getCurrentFocus(),0);
        },220);
      }else send(action);
    });
    list.addView(v,F,dp(49));
  }
  private final class Icon extends View {
    private final String type;
    Icon(String name,OnClickListener click){super(a);type=name;setContentDescription(name);setOnClickListener(click);}
    @Override protected void drawableStateChanged(){super.drawableStateChanged();invalidate();}
    protected void onDraw(Canvas c){
      c.translate(getWidth()/2f,getHeight()/2f);c.scale(density,density);
      Paint p=new Paint(Paint.ANTI_ALIAS_FLAG);p.setColor(fg);p.setStrokeWidth(1.7f);p.setStrokeCap(Paint.Cap.ROUND);
      if(isPressed()){p.setColor(key);c.drawCircle(0,0,18,p);p.setColor(fg);}
      switch(type){
        case "Close": c.drawLine(-6,-6,6,6,p);c.drawLine(6,-6,-6,6,p);break;
        case "Files": p.setStrokeWidth(1.95f);p.setStyle(Paint.Style.STROKE);c.drawRoundRect(-10,-8,10,8,3,3,p);c.drawLine(-3,-8,-3,8,p);break;
        case "Settings": for(int i=-6;i<=6;i+=6)c.drawCircle(i,0,1.85f,p);break;
        case "M-x":
          android.graphics.Path starPath=new android.graphics.Path();
          for(int k=0;k<10;k++){
            double angle=k*Math.PI/5-Math.PI/2;
            float r=k%2==0?12.3f:6.2f;
            float x=r*(float)Math.cos(angle),y=r*(float)Math.sin(angle)+.8f;
            if(k==0)starPath.moveTo(x,y);else starPath.lineTo(x,y);
          }
          starPath.close();p.setPathEffect(new CornerPathEffect(2.6f));
          c.drawPath(starPath,p);p.setPathEffect(null);p.setColor(bg);
          for(int i:new int[]{-1,1})c.drawLine(i*2.0f,-1.3f,i*2.0f,1.3f,p);
          break;
        default:
          switch(state.optString(1)){
            case "insert":
              c.drawRoundRect(-9,-7,5,8,4,4,p);
              c.drawLine(8,-7,8,8,p);
              p.setColor(bg);for(int i:new int[]{-1,1})c.drawLine(i*2.45f-1,-1,i*2.45f-1,1,p);
              break;
            case "visual": p.setColor(muted);c.drawRect(-7,-5,7,5,p);p.setColor(fg);
              for(int i:new int[]{-1,1}){c.drawLine(i*7,-6,i*7,6,p);c.drawCircle(i*7,i*7,2,p);c.drawLine(i*2,-1,i*2,1,p);}break;
            default:c.drawRoundRect(-7,-8,7,8,4,4,p);p.setColor(bg);for(int i:new int[]{-1,1})c.drawLine(i*2.5f,-1,i*2.5f,1,p);
          }
      }
    }
  }
}
