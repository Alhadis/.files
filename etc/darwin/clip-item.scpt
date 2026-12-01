#!/usr/bin/env osascript

(*
 * CLI for AppleScript's clipboard commands.
 *)

on run argv
	-- Print the contents of a particular clipboard entry
	if the length of argv is greater than 0
	
		-- Determine whether to suppress post-processing of binary formats
		set kRaw to false
		if argv's length ≥ 2 and first item of argv is "-p" then
			set kRaw to true
			set argv to rest of argv
		end if
		
		set i to the first item of argv
		set entry to (i + 1)th item of (clipboard info)
		set {kType, kSize} to entry
		set kData to the clipboard as kType
		
		-- Display AppleScript's native representation for this clipboard type
		if kRaw then return kData
		
		-- Display text as UTF-16
		if isUTF16(kType)
			if kType is «class ut16»
				set kData to (string id 65279) & kData
			else
				set kData to fixCRs(kData, «class ut16»)
			end if
			return "#UT16:=" & kData
		end if

		-- Display text as UTF-8
		if isUTF8(kType)
			if kType isn't «class utf8» ¬
				then set kData to fixCRs(kData, «class utf8»)
			return "#UTF8:=" & kData
		end if
		
		-- Convert “furls” to ordinary POSIX paths
		if kType is «class furl» ¬
			then return "#UTF8:=" & (POSIX path of file kData)
		
		-- Dump hex-encoded binary data
		kData
	
	-- List what contents are available
	else
		set i to 0
		set output to ""
		repeat with entry in clipboard info
			set {kType, kSize} to entry
			if i ≥ 1 then set output to output & linefeed
			set output to output & "[" & i & "] " & kType & " (" & kSize & " byte"
			if kSize ≠ 1 then set output to output & "s"
			set i to (i + 1)
			set output to output & ")"
		end repeat
		output
	end if
end

-- Return true if the argument is a class representing UTF-8 encoded text
on isUTF8(kType)
	if kType is «class utf8» then return true
	set t to kType as Text
	if (kType is String and t is "String") ¬
	or (kType is Text   and t is "Text") ¬
		then return true
	false
end isUTF8

-- Return true if the argument is a class representing UTF-16 encoded text
on isUTF16(kType)
	if kType is «class ut16» then return true
	set t to kType as Text
	if (kType is Styled Unicode text and t is "Styled Unicode text") ¬
	or (kType is Unicode text        and t is "Unicode text") ¬
		then return true
	false
end isUTF16

-- Fix line terminators that were converted from line-feeds to carriage returns
to fixCRs(input, src)
	if input doesn't contain return ¬
		then return input
	try
		set src to the clipboard as src
		set tids to text item delimiters
		set text item delimiters to {return}
		set input to text items of input
		set output to ""
		set text item delimiters to tids
		repeat with chunk in input
			set output to output & chunk
			if output's length ≥ src's length then exit
			set next to text item (output's length + 1) of src
			if next equals return
				set output to output & return
			else if next equals linefeed
				set output to output & linefeed
			end if
		end repeat
		return output
	on error e
		return input as Text
	end try
end fixCRs
