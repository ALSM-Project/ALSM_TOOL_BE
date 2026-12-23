package jp.co.alsm.helper;
/*****************************************************************************
Copyright 2009 Venkat Krishnamurthy
This file is part of RES.

RES is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

RES is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with RES.  If not, see <http://www.gnu.org/licenses/>.

@author VenkatK mailto: open.cobol.to.java at gmail.com
******************************************************************************/

import java.math.BigDecimal;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import jp.co.alsm.common.OverflowException;

public class CobolString {

	private StringBuilder value; 
	
	public CobolString(String v){value=new StringBuilder(v);reset();}
	
	public CobolString(byte[] v){this(new String(v));reset();}

	public CobolString(int v){this(String.valueOf(v));reset();}
	
	public CobolString(char v){this(String.valueOf(v));reset();}

	public CobolString(long v){this(String.valueOf(v));reset();}

	public CobolString(BigDecimal v){this(v.toPlainString());reset();}
	
	public CobolString(StringBuilder v){value=v;reset();}
	
	public String toString() {
		if(!phrases.isEmpty()) runPhrases(true); // INSPECT REPLACING / CONVERTING run when the text is read
		return value.toString();
	}
	
	public CobolString append(CobolString cobolString){value=value.append(cobolString.toString());return this;}
	
	public CobolString append(String cobolString){value=value.append(cobolString);return this;}

	public CobolString append(char cobolString){value=value.append(cobolString);return this;}
	
	private boolean characters,all,leading,first;
	private int tallyCount=0;
	private String pendingBefore=null,pendingAfter=null;

	/** One phrase of an INSPECT statement, run together with the others in a single left-to-right scan. */
	private static final class Phrase {
		static final int CHARACTERS=0,ALL=1,LEADING=2,FIRST=3,CONVERT=4;
		int kind;
		String find,by;
		String before,after;
		boolean done;       // FIRST has replaced its occurrence
		int leadingNext=-1; // where the next character of a LEADING run must start
	}
	private final java.util.ArrayList<Phrase> phrases=new java.util.ArrayList<>();

	public void reset() {
		characters=false;all=leading=first=false;
		tallyCount=0;
		pendingBefore=pendingAfter=null;
		phrases.clear();
	}

	private Phrase phrase(String find,String by) {
		Phrase p=new Phrase();
		p.kind=characters?Phrase.CHARACTERS:all?Phrase.ALL:leading?Phrase.LEADING:first?Phrase.FIRST:Phrase.ALL;
		p.find=find;p.by=by;
		p.before=pendingBefore;p.after=pendingAfter;
		pendingBefore=pendingAfter=null;
		phrases.add(p);
		return p;
	}

	/**
	 * Runs the phrases collected so far over the text, in one pass from the left: at each position the first phrase
	 * that applies there wins, the characters it covers are not looked at again, and a character no phrase applies
	 * to is left alone. Returns the number of matches (TALLYING) and rewrites the text (REPLACING, CONVERTING).
	 */
	private int runPhrases(boolean rewrite) {
		String text=value.toString();
		int n=text.length(),count=0;
		int[] from=new int[phrases.size()],to=new int[phrases.size()];
		for(int k=0;k<phrases.size();k++) {
			Phrase p=phrases.get(k);
			p.done=false;p.leadingNext=-1;
			int start=0,end=n;
			if(p.after!=null) {
				int at=text.indexOf(p.after);
				start=at<0?n:at+p.after.length();
			}
			if(p.before!=null) {
				int at=text.indexOf(p.before,Math.min(start,n));
				end=at<0?n:at;
			}
			from[k]=start;to[k]=Math.max(end,start);
		}
		StringBuilder out=new StringBuilder(n);
		int pos=0;
		while(pos<n) {
			int used=0;
			String put=null;
			for(int k=0;k<phrases.size()&&used==0;k++) {
				Phrase p=phrases.get(k);
				if(pos<from[k]||pos>=to[k]) continue;
				switch(p.kind) {
				case Phrase.CHARACTERS:
					used=1;put=p.by;
					break;
				case Phrase.CONVERT:
					int at=p.find.indexOf(text.charAt(pos));
					if(at>=0) {used=1;put=String.valueOf(p.by.charAt(at));}
					break;
				case Phrase.ALL:
					if(!p.find.isEmpty()&&pos+p.find.length()<=to[k]&&text.startsWith(p.find,pos)) {used=p.find.length();put=p.by;}
					break;
				case Phrase.LEADING:
					if(!p.find.isEmpty()&&(pos==from[k]||p.leadingNext==pos)&&pos+p.find.length()<=to[k]&&text.startsWith(p.find,pos)) {
						used=p.find.length();put=p.by;p.leadingNext=pos+used;
					}
					break;
				case Phrase.FIRST:
					if(!p.done&&!p.find.isEmpty()&&pos+p.find.length()<=to[k]&&text.startsWith(p.find,pos)) {
						used=p.find.length();put=p.by;p.done=true;
					}
					break;
				}
				if(used>0) count++;
			}
			if(used==0) {out.append(text.charAt(pos));pos++;}
			else {
				if(put!=null) out.append(put); else out.append(text,pos,pos+used);
				pos+=used;
			}
		}
		if(rewrite) {
			value.setLength(0);
			value.append(out);
		}
		phrases.clear();
		return count;
	}

	public CobolString tally() {
		phrase("",null).kind=Phrase.CHARACTERS;
		return this;
	}

	public CobolString tally(String thisStr) {
		phrase(thisStr,null);
		return this;
	}

	public int tallyCount() {
		tallyCount+=runPhrases(false);
		int total=tallyCount;
		tallyCount=0;
		return total;
	}

	public int length() {
		return value.length();
	}

	public CobolString before(String beforeStr) {
		pendingBefore=beforeStr;
		return this;
	}

	public CobolString before(char beforeStr) {
		return before(String.valueOf(beforeStr));
	}

	public CobolString after(String afterStr) {
		pendingAfter=afterStr;
		return this;
	}

	public CobolString after(char afterStr) {
		return after(String.valueOf(afterStr));
	}

	/** REPLACING CHARACTERS BY x. */
	public CobolString replace(String byStr) {
		phrase("",byStr).kind=Phrase.CHARACTERS;
		return this;
	}
	public CobolString replace(char byStr) {
		return replace(String.valueOf(byStr));
	}

	public CobolString replace(String replaceStr,String byStr) {
		phrase(replaceStr,byStr);
		return this;
	}

	public CobolString replace(char replaceStr,char byStr) {
		return replace(String.valueOf(replaceStr),String.valueOf(byStr));
	}

	public CobolString replace(String replaceStr,char byStr) {
		return replace(replaceStr,String.valueOf(byStr));
	}

	public CobolString replace(char replaceStr,String byStr) {
		return replace(String.valueOf(replaceStr),byStr);
	}

	public CobolString first() {
		first=true;all=false;leading=false;characters=false;
		return this;
	}

	public CobolString leading() {
		all=false;leading=true;characters=false;first=false;
		return this;
	}

	public CobolString all() {
		all=true;leading=false;characters=false;first=false;
		return this;
	}

	public CobolString characters() {
		characters=true;all=false;leading=false;first=false;
		return this;
	}

	public CobolString convert(String from,String to) {
		Phrase p=new Phrase();
		p.kind=Phrase.CONVERT;p.find=from;p.by=to;
		p.before=pendingBefore;p.after=pendingAfter;
		pendingBefore=pendingAfter=null;
		phrases.add(p);
		return this;
	}

	int i=0;

	/**
	 * MOVE to ITEM(start:length): the characters from j to k are replaced by the text, padded with spaces or cut to
	 * the length of the range, so the item keeps its size (the text used to shrink or grow the item).
	 */
	public CobolString refMod(String string, int j, int k) {
		String text = string == null ? "" : string;
		int from = Math.max(j, 0);
		int to = Math.max(k, from);
		while (value.length() < to)
			value.append(' ');
		StringBuilder fixed = new StringBuilder(to - from);
		fixed.append(text.length() > to - from ? text.substring(0, to - from) : text);
		while (fixed.length() < to - from)
			fixed.append(' ');
		value.replace(from, to, fixed.toString());
		return this;
	}

	public CobolString refMod(char _char, int j, int k) {
		return refMod(String.valueOf(_char), j, k);
	}
	public CobolString refMod(byte[] bytes, int j, int k) {
		return refMod(new String(bytes), j, k);
	}
	

	private String delimBy=null;
	private Matcher matcher=null;
	private int prevMatchStart=0;
	
	public CobolString delimitedBy(String dlm) {
		if(dlm!=null) {
			dlm=escapeRegEx(dlm);
			if(delimBy==null) delimBy=dlm;
			else delimBy+="|"+dlm;
		}
		return this;
	}
	
	public CobolString delimitedBy(String dlm,boolean isAll) {
		if(dlm!=null) {
			if(!isAll) return delimitedBy(dlm);
			dlm='('+escapeRegEx(dlm)+")+";
			if(delimBy==null) delimBy=dlm;
			else delimBy+="|"+dlm;
		}
		return this;
	}
	
	public CobolString unString() {
		return unString(1);
	}

	/** UNSTRING ... WITH POINTER p: scanning starts at character p (1-based) of the source. */
	public CobolString unString(int pointer) {
		prevMatchStart=unstringTally=0;
		unstringDone=false;
		unstringBadPointer=false;
		if(value==null||value.length()<=0) return this;
		unstringBadPointer=pointer<1||pointer>value.length();
		prevMatchStart=Math.max(pointer-1,0);
		if(delimBy==null) return this;
		matcher=Pattern.compile(delimBy).matcher(value.toString());
		matcher.region(Math.min(prevMatchStart,value.length()),value.length());
		return this;
	}

	private boolean unstringDone = false;

	/**
	 * Whether another receiving field gets data. Once the source is used up, the fields still to come are left as
	 * they were and do not count in TALLYING.
	 */
	public boolean moreUnString() {
		return !unstringDone && prevMatchStart < value.length();
	}

	/**
	 * ON OVERFLOW of UNSTRING: the pointer was outside the source, or every receiving field is filled and part of the
	 * source has not been examined.
	 */
	public void assertNoOverflow() throws OverflowException {
		if(unstringBadPointer||moreUnString())
			throw new OverflowException("Overflow in Unstring of "+value+" occurred.");
	}

	private boolean unstringBadPointer = false;
	private String lastUnstring = null;
	private String lastUnstringDelim = null;
	private int unstringTally = 0;
	public String getUnString() throws OverflowException {
		lastUnstring=null;
		if(delimBy==null) {
			if(prevMatchStart<0||prevMatchStart>=value.length())
				 throw new OverflowException("Unstring not initialized or has no more string.");
			lastUnstring =  value.substring(prevMatchStart++,prevMatchStart);
		} else {
			if(matcher!=null&&matcher.find()) {
				lastUnstringDelim=value.substring(matcher.start(),matcher.end());
				lastUnstring=value.substring(prevMatchStart,matcher.start());
				// The next field starts right after the delimiter (+1 dropped its first character).
				prevMatchStart=matcher.end();
			} else {
				matcher=null;
				lastUnstringDelim="";
				lastUnstring=value.substring(prevMatchStart);
				prevMatchStart=value.length();
				unstringDone=true;
			}
		}
		unstringTally++;
		return lastUnstring;
	}	
	
	public int getUnStringCount() throws OverflowException {
		if(delimBy==null||lastUnstring==null) throw new OverflowException("Unstring not initialized correctly or has no more string.");
		return lastUnstring.length();
	}	
	
	public String getUnStringDelimiter() throws OverflowException {
		if(delimBy==null||lastUnstringDelim==null) throw new OverflowException("Unstring not initialized correctly or has no more string.");
		return lastUnstringDelim;
	}	
	
	public int getUnStringTally() {
		return unstringTally;
	}
	
	private static String escapeRegEx(String regex) {
		return regex.replace("\\", "\\\\").replace("*", "\\*").replace(".", "\\.").replace("(", "\\(").
			replace(")", "\\)").replace("-", "\\-").replace("\"", "\\\"").replace("'", "\\\'").
			replace("+", "\\+");
	}

	public CobolString delimitedBy(char j) {
		return delimitedBy(String.valueOf(j));
	}
	public CobolString delimitedBy(char j,boolean isAll) {
		return delimitedBy(String.valueOf(j),isAll);
	}

	
	public CobolString delimitedBy(int j) {
		return delimitedBy(String.valueOf(j));
	}
	public CobolString delimitedBy(int j,boolean isAll) {
		return delimitedBy(String.valueOf(j),isAll);
	}

	public void assertOverflow(int j) throws OverflowException {
		if(getUnStringTally() <= j) throw new OverflowException("Overflow in Unstring of "+value+" occurred.");
	}

	/** The pointer after UNSTRING: the (1-based) position of the first character not examined. */
	public int getUnStringPointer() {
		return prevMatchStart+1;
	}

}
