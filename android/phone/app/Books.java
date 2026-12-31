package dev.ckg.orgphone;

import android.app.*;
import android.content.*;
import android.content.res.Configuration;
import android.database.Cursor;
import android.graphics.*;
import android.net.Uri;
import android.os.*;
import android.provider.OpenableColumns;
import android.text.*;
import android.view.*;
import android.view.inputmethod.*;
import android.widget.*;
import java.io.*;
import java.nio.file.*;
import java.util.*;
import java.util.concurrent.*;
import org.json.JSONArray;

/** A local library and two reading surfaces, separate from Emacs text input. */
public final class Books extends Activity {
  interface Document {
    void page(int direction);
    void zoom(int delta);
    void find(String text);
    void next(boolean forward);
    double position();
    void jump(double fraction);
    void close();
  }
  final ExecutorService worker=Executors.newSingleThreadExecutor();
  final Handler ui=new Handler(Looper.getMainLooper());
  SharedPreferences prefs;
  Document doc;
  boolean dark;
  int ink,paper,soft;
  LinearLayout root,tool,search;
  TextView status,count;
  EditText query;
  Typeface font;
  File book;
  String name;
  boolean loading;
  static final int F=-1,W=-2;
  int dp(int n){return Math.round(n*getResources().getDisplayMetrics().density);}
  LinearLayout row(){
    LinearLayout r=new LinearLayout(this); r.setGravity(Gravity.CENTER_VERTICAL);return r;
  }
  TextView label(String s,int size){
    TextView v=new TextView(this);v.setText(s);v.setTextColor(ink);v.setTypeface(font);
    v.setTextSize(size);v.setSingleLine();v.setEllipsize(TextUtils.TruncateAt.END);
    v.setPadding(dp(9),0,dp(9),0);v.setGravity(Gravity.CENTER_VERTICAL);return v;
  }
  TextView button(LinearLayout r,String title,String desc,Runnable action){
    TextView v=label(title,title.length()>3?15:21);
    v.setContentDescription(desc);v.setGravity(Gravity.CENTER);v.setMinWidth(dp(46));
    v.setBackgroundResource(android.R.drawable.list_selector_background);
    v.setOnClickListener(b->action.run());r.addView(v,W,dp(50));return v;
  }
  void bar(LinearLayout r){root.addView(r,F,dp(52));}
  void canvas(){
    String mode=prefs.getString("mode","System");
    dark=mode.equals("Dark")||(mode.equals("System")&&
        (getResources().getConfiguration().uiMode&Configuration.UI_MODE_NIGHT_MASK)==Configuration.UI_MODE_NIGHT_YES);
    ink=dark?0xfff1f1f3:0xff17171a;paper=dark?0xff18181b:0xfffcfcfd;soft=dark?0xffb7bdc5:0xff68717c;
    getWindow().setStatusBarColor(paper);getWindow().setNavigationBarColor(paper);
    getWindow().getDecorView().setSystemUiVisibility(dark?0:View.SYSTEM_UI_FLAG_LIGHT_STATUS_BAR|View.SYSTEM_UI_FLAG_LIGHT_NAVIGATION_BAR);
    root=row();root.setOrientation(LinearLayout.VERTICAL);root.setBackgroundColor(paper);
    root.setOnApplyWindowInsetsListener((v,i)->{
      v.setPadding(i.getSystemWindowInsetLeft(),i.getSystemWindowInsetTop(),i.getSystemWindowInsetRight(),i.getSystemWindowInsetBottom());return i;
    });
    setContentView(root);
  }
  @Override public void onCreate(Bundle state){
    super.onCreate(state);prefs=getSharedPreferences("books",MODE_PRIVATE);
    font=Typeface.createFromFile(new File(getFilesDir(),"fonts/Inter-Regular.ttf"));
    String path=state==null?getIntent().getStringExtra("book"):state.getString("book");
    if(path==null||path.isEmpty()){canvas();if(state==null)pick();}
    else open(new File(path),state==null?getIntent().getDoubleExtra("position",-1):state.getDouble("position",-1));
  }
  String title(File f){return prefs.getString("title:"+f,f.getName());}
  void pick(){
    if(loading)return;
    startActivityForResult(new Intent(Intent.ACTION_OPEN_DOCUMENT).addCategory(Intent.CATEGORY_OPENABLE)
      .setType("*/*").putExtra(Intent.EXTRA_MIME_TYPES,new String[]{"application/pdf","application/epub+zip"}),42);
  }
  @Override protected void onActivityResult(int code,int result,Intent data){
    super.onActivityResult(code,result,data);
    if(code!=42)return;
    if(result!=RESULT_OK||data==null||data.getData()==null){finish();return;}
    Uri uri=data.getData();if(!"content".equals(uri.getScheme())){finish();return;}
    loading=true;toast("Opening file…");
    worker.execute(()->{
      File tmp=null;
      try{
        String display="Book";
        try(Cursor c=getContentResolver().query(uri,new String[]{OpenableColumns.DISPLAY_NAME},null,null,null)){
          if(c!=null&&c.moveToFirst()&&!c.isNull(0))display=c.getString(0);
        }
        File dir=new File(getFilesDir(),"books");dir.mkdirs();
        tmp=File.createTempFile("import-",".tmp",dir);
        java.security.MessageDigest sum=java.security.MessageDigest.getInstance("SHA-256");
        boolean pdf;
        try(InputStream in=new BufferedInputStream(getContentResolver().openInputStream(uri));
            OutputStream out=new FileOutputStream(tmp)){
          in.mark(8);int b=in.read();pdf=b=='%';if(!pdf&&b!='P')throw new IOException();in.reset();
          byte[] chunk=new byte[65536];int n;
          while((n=in.read(chunk))!=-1){if(isFinishing())throw new IOException();sum.update(chunk,0,n);out.write(chunk,0,n);}
        }
        File f=new File(dir,android.util.Base64.encodeToString(sum.digest(),11)+(pdf?".pdf":".epub"));
        Files.move(tmp.toPath(),f.toPath(),StandardCopyOption.REPLACE_EXISTING);
        prefs.edit().putString("title:"+f,display).apply();
        ui.post(()->{loading=false;if(!isFinishing())open(f,-1);});
      }catch(Exception problem){ui.post(()->{loading=false;toast("Could not import this file");finish();});}
      finally{if(tmp!=null)tmp.delete();}
    });
  }
  void toast(String msg){Toast.makeText(this,msg,Toast.LENGTH_SHORT).show();}
  void remember(){
    if(doc!=null&&book!=null&&doc.position()>=0)
      prefs.edit().putFloat("place:"+book,(float)doc.position()).apply();
  }
  void closeDoc(){
    remember();
    if(doc!=null)doc.close();
    doc=null;book=null;
  }
  @Override protected void onPause(){remember();super.onPause();}
  @Override protected void onSaveInstanceState(Bundle b){
    super.onSaveInstanceState(b);
    if(book!=null){b.putString("book",book.toString());b.putDouble("position",doc.position());}
  }
  @Override protected void onDestroy(){closeDoc();worker.shutdown();super.onDestroy();}
  @Override public void onBackPressed(){
    if(doc!=null&&search.getVisibility()==View.VISIBLE)hideSearch();
    else super.onBackPressed();
  }
  void open(File f,double at){
    if(!f.isFile()){toast("File is unavailable");finish();return;}
    book=f;name=title(f);canvas();
    tool=row();bar(tool);
    button(tool,"‹","Back",this::onBackPressed);
    tool.addView(label(name,16),new LinearLayout.LayoutParams(0,F,1));
    button(tool,"Find","Search document",this::showSearch);
    button(tool,"Aa","Reading settings",this::options);
    search=row();search.setVisibility(View.GONE);bar(search);
    query=new EditText(this);query.setSingleLine();query.setHint("Find in document");query.setHintTextColor(soft);
    query.setTextColor(ink);query.setTextSize(16);query.setImeOptions(EditorInfo.IME_ACTION_SEARCH);
    query.setOnEditorActionListener((v,action,e)->{if(e==null||e.getAction()==0)submit();return true;});
    search.addView(query,new LinearLayout.LayoutParams(0,F,1));count=label("",13);search.addView(count,W,F);
    button(search,"↑","Previous match",()->doc.next(false));
    button(search,"↓","Next match",()->doc.next(true));
    button(search,"×","Close search",this::hideSearch);
    double place=at<0?prefs.getFloat("place:"+book,0):(at>1?1:at);
    if(f.getName().toLowerCase(Locale.ROOT).endsWith(".pdf"))doc=new BookPdf(this,f,place);
    else doc=new BookEpub(this,f,place);
    root.addView((View)doc,new LinearLayout.LayoutParams(F,0,1));
    LinearLayout bottom=row();bar(bottom);
    button(bottom,"−","Smaller",()->doc.zoom(-1));
    button(bottom,"+","Larger",()->doc.zoom(1));
    status=label("Opening…",14);status.setGravity(Gravity.CENTER);status.setTextColor(soft);
    bottom.addView(status,new LinearLayout.LayoutParams(0,F,1));
    status.setOnClickListener(v->goTo());
    button(bottom,"Mark","Save bookmark",this::mark);
    button(bottom,"Marks","Show bookmarks",this::marks);
    prefs.edit().putLong("read:"+f,System.currentTimeMillis()).apply();
    notifyEditor("document/"+new JSONArray().put(f.toString()).put(name));
  }
  AlertDialog.Builder dialog(){return new AlertDialog.Builder(this,dark?android.R.style.Theme_Material_Dialog_Alert:android.R.style.Theme_Material_Light_Dialog_Alert);}
  void options(){
    String[] choices=doc instanceof BookEpub?
      new String[]{"System","Light","Dark","Typeface","Line spacing","Margins","Contents"}:new String[]{"System","Light","Dark","Fit width"};
    dialog().setTitle("Reading settings").setItems(choices,(d,i)->{
      if(i<3){prefs.edit().putString("mode",choices[i]).apply();refresh();}
      else if(doc instanceof BookEpub)((BookEpub)doc).option(i);
      else doc.zoom(0);
    }).show();
  }
  void refresh(){File current=book;double place=doc.position();closeDoc();open(current,place);}
  void goTo(){
    if(doc instanceof BookEpub){((BookEpub)doc).option(6);return;}
    int n=((BookPdf)doc).pages();if(n<1)return;
    EditText page=new EditText(this);page.setInputType(InputType.TYPE_CLASS_NUMBER);
    dialog().setTitle("Page 1–"+n).setView(page).setPositiveButton("Go",(d,i)->{
      try{int p=Integer.parseInt(page.getText().toString());if(p>=1&&p<=n)doc.jump((p-1d)/n);else toast("Page out of range");}
      catch(NumberFormatException e){toast("Enter a page number");}
    }).show();
  }
  void showSearch(){
    tool.setVisibility(View.GONE);search.setVisibility(View.VISIBLE);query.requestFocus();query.selectAll();
    query.postDelayed(()->getSystemService(InputMethodManager.class).showSoftInput(query,0),90);
  }
  void hideIme(){getSystemService(InputMethodManager.class).hideSoftInputFromWindow(query.getWindowToken(),0);query.clearFocus();}
  void submit(){hideIme();doc.find(query.getText().toString().trim());}
  void hideSearch(){hideIme();doc.find("");search.setVisibility(View.GONE);tool.setVisibility(View.VISIBLE);}
  @Override public boolean dispatchKeyEvent(KeyEvent e){
    if(doc!=null&&e.getAction()==0){
      int k=e.getKeyCode();
      if(k==KeyEvent.KEYCODE_F&&e.isCtrlPressed()){showSearch();return true;}
      if(k==KeyEvent.KEYCODE_ESCAPE&&search.getVisibility()==View.VISIBLE){hideSearch();return true;}
      if(!query.hasFocus()){
        if(k==KeyEvent.KEYCODE_M){mark();return true;}
        if(k==KeyEvent.KEYCODE_APOSTROPHE){marks();return true;}
        if(k==KeyEvent.KEYCODE_SPACE||k==KeyEvent.KEYCODE_PAGE_DOWN||k==KeyEvent.KEYCODE_PAGE_UP){
          doc.page(k==KeyEvent.KEYCODE_PAGE_UP||e.isShiftPressed()?-1:1);return true;}
      }
    }
    return super.dispatchKeyEvent(e);
  }
  String key(){return "marks:"+book;}
  JSONArray records(){try{return new JSONArray(prefs.getString(key(),"[]"));}catch(Exception e){return new JSONArray();}}
  void mark(){
    double p=doc.position();if(p<0)return;
    String title=name+" · "+(doc instanceof BookPdf?"p. "+status.getText().toString().split(" ")[0]+" · ":"")+Math.round(10000*p)/100f+"%";
    JSONArray records=records();
    for(int i=0;i<records.length();i++)if(records.optJSONArray(i).optString(0).equals(title)){toast("Already bookmarked");return;}
    records.put(new JSONArray().put(title).put(Double.valueOf(p)));
    prefs.edit().putString(key(),records.toString()).apply();
    String event="book-mark/"+new JSONArray().put(title).put(book.toString()).put(Double.valueOf(p));
    notifyEditor(event);
    toast("Bookmark saved");
  }
  void notifyEditor(String event){
    Chrome.IO.execute(()->{
      try{
        File dir=new File(getFilesDir(),"incoming");dir.mkdirs();
        File tmp=File.createTempFile("mark-",".tmp",getFilesDir());
        Files.write(tmp.toPath(),event.getBytes("UTF-8"));
        Files.move(tmp.toPath(),new File(dir,Long.toString(System.nanoTime())).toPath(),StandardCopyOption.ATOMIC_MOVE);
      }catch(IOException ex){ui.post(()->toast("Could not update Emacs"));}
    });
  }
  void marks(){
    JSONArray a=records();if(a.length()==0){toast("No bookmarks yet");return;}
    String[] titles=new String[a.length()];
    for(int i=0;i<a.length();i++)titles[i]=a.optJSONArray(i).optString(0);
    dialog().setTitle("Bookmarks").setItems(titles,(d,i)->doc.jump(a.optJSONArray(i).optDouble(1))).show();
  }
}
