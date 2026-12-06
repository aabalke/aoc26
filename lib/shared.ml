let read_lines (filepath : string) : string list = 
    In_channel.with_open_text filepath In_channel.input_lines

let read_all (filepath : string) : string = 
    In_channel.with_open_text filepath In_channel.input_all
