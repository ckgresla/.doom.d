package dev.ckg.orgphone;

import android.os.SystemClock;
import android.provider.Settings;
import android.text.InputType;
import android.view.*;
import android.view.inputmethod.*;

/**
 * Samsung disables cursor control on Emacs's raw TYPE_NULL connection.
 * Supply only a virtual selection on blank lines. No note contents, real
 * offsets or composing edits enter this command-mode connection. Ordinary
 * keys still go through Android's fallback key-event path to Doom.
 */
public final class CommandInput extends BaseInputConnection {
  private static final int STRIDE=64;
  private static final String PAD=padding();
  private static String padding(){
    char[] data=new char[STRIDE*65];java.util.Arrays.fill(data,' ');
    for(int i=STRIDE-1;i<data.length;i+=STRIDE)data[i]='\n';
    return new String(data);
  }
  private int cursor=32*STRIDE+32;
  private final View view;
  private boolean closed;

  public static InputConnection create(View v,EditorInfo info){
    String ime=Settings.Secure.getString(v.getContext().getContentResolver(),Settings.Secure.DEFAULT_INPUT_METHOD);
    if(ime==null||!ime.startsWith("com.samsung.android.honeyboard/"))return null;
    CommandInput c=new CommandInput(v);
    info.inputType=InputType.TYPE_CLASS_TEXT|InputType.TYPE_TEXT_FLAG_NO_SUGGESTIONS|
      InputType.TYPE_TEXT_FLAG_MULTI_LINE;
    info.imeOptions|=EditorInfo.IME_FLAG_NO_PERSONALIZED_LEARNING;
    info.initialSelStart=info.initialSelEnd=c.cursor;
    return c;
  }
  private CommandInput(View v){super(v,false);view=v;}
  @Override public int getCursorCapsMode(int modes){return 0;}
  @Override public CharSequence getTextBeforeCursor(int n,int flags){
    return PAD.substring(cursor-Math.min(cursor,Math.max(0,n)),cursor);
  }
  @Override public CharSequence getTextAfterCursor(int n,int flags){
    return PAD.substring(cursor,cursor+Math.min(PAD.length()-cursor,Math.max(0,n)));
  }
  @Override public SurroundingText getSurroundingText(int before,int after,int flags){
    int left=Math.min(cursor,Math.max(0,before)),right=Math.min(PAD.length()-cursor,Math.max(0,after));
    return new SurroundingText(PAD.substring(cursor-left,cursor+right),left,left,cursor-left);
  }
  @Override public ExtractedText getExtractedText(ExtractedTextRequest req,int flags){
    ExtractedText t=new ExtractedText();t.text=PAD;t.partialStartOffset=t.partialEndOffset=-1;
    t.selectionStart=t.selectionEnd=cursor;return t;
  }
  private void key(int code){
    long t=SystemClock.uptimeMillis();
    for(int action=0;action<2;action++)sendKeyEvent(new KeyEvent(t,t,action,code,0,0,
      KeyCharacterMap.VIRTUAL_KEYBOARD,0,KeyEvent.FLAG_SOFT_KEYBOARD,InputDevice.SOURCE_KEYBOARD));
  }
  @Override public boolean setSelection(int start,int end){
    if(closed||start!=end||start<0||end>PAD.length())return false;
    int delta=start-cursor;
    if(delta==0)return true;
    int distance=Math.abs(delta);
    if(distance>8&&distance%STRIDE!=0)return false;
    boolean vertical=distance>=STRIDE;
    int code=vertical?(delta>0?KeyEvent.KEYCODE_DPAD_DOWN:KeyEvent.KEYCODE_DPAD_UP):
                      (delta>0?KeyEvent.KEYCODE_DPAD_RIGHT:KeyEvent.KEYCODE_DPAD_LEFT);
    cursor=start;
    for(int i=0;i<Math.min(8,vertical?distance/STRIDE:distance);i++)key(code);
    view.getContext().getSystemService(InputMethodManager.class).updateSelection(view,cursor,cursor,-1,-1);
    return true;
  }
  @Override public boolean deleteSurroundingText(int before,int after){
    if(closed)return false;
    if(before==1&&after==0)key(KeyEvent.KEYCODE_DEL);
    else if(after==1&&before==0)key(KeyEvent.KEYCODE_FORWARD_DEL);
    else return false;
    return true;
  }
  // Samsung sends cumulative composing updates ("b", "bi", commit "bi").
  // Doom needs each command key immediately and exactly once. Never replay
  // a prefix or synthesize backspaces for a command already executed.
  private String composing="";
  private boolean forward(CharSequence text,int pos,boolean finished){
    if(closed)return false;
    String next=text.toString();
    int common=0;
    while(common<next.length()&&common<composing.length()
          &&next.charAt(common)==composing.charAt(common))common++;
    composing=finished?"":next;
    return common==next.length()||super.commitText(next.substring(common),pos);
  }
  @Override public boolean setComposingText(CharSequence s,int pos){return forward(s,pos,false);}
  @Override public boolean commitText(CharSequence s,int pos){return forward(s,pos,true);}
  @Override public boolean finishComposingText(){
    composing="";
    return super.finishComposingText();
  }
  @Override public void closeConnection(){closed=true;composing="";super.closeConnection();}
}
