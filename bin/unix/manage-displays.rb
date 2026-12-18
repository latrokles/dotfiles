#!/usr/local/bin/ruby --disable-gems

# script to manage external displays...

require 'open3'
require 'optparse'

SUPPORTED_DISPLAYS = [
  :OFFICE,     # home office monitor
  :PROJECTOR   # home office projector
]

def run
  options = parse_inputs
  connect_display(
    display: options[:display], verbose: options[:verbose]
  )

end

def parse_inputs
  options = {}
  OptionParser.new do |parser|
    parser.banner = "Usage: manage-displays [options] DISPLAY_NAME"

    parser.on("-v", "--verbose", "Run verbosely") do |val|
     options[:verbose] = val
    end

    parser.on(
      "-d",
      "--display DISPLAY",
      "Display to (dis)connect. Options: #{get_displays}"
    ) do |val|
      options[:display] = val
    end
  end.parse!

  if not options.include? :display
    abort "error: a display to (dis)connect MUST be provided with --display"
  end

  if not SUPPORTED_DISPLAYS.include? options[:display].to_sym
    abort "error: unsupported display=#{options[:display]}. Must be one of #{get_displays}"
  end

  options
end

def get_displays
  SUPPORTED_DISPLAYS.each { |d| d.to_sym }.join(", ")
end

def connect_display(display:)

end
