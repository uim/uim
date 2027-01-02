# -*- ruby -*-

def version
  configure_ac = File.read("configure.ac")
  major = configure_ac[/m4_define\(\[UIM_MAJOR_VERSION\],\s*\[(\d+)\]/, 1]
  minor = configure_ac[/m4_define\(\[UIM_MINOR_VERSION\],\s*\[(\d+)\]/, 1]
  patch = configure_ac[/m4_define\(\[UIM_PATCHLEVEL_VERSION\],\s*\[(\d+)\]/, 1]
  "#{major}.#{minor}.#{patch}"
end

def meson_version
  File.read("meson.build")[/^        version: '([\d.]+)'/, 1]
end

def news_version
  File.read("NEWS.md")[/^## ([\d.]+) - /, 1]
end

desc "Check that the working tree is ready to release"
task :check do
  # A change that isn't committed, such as a version in configure.ac,
  # isn't in the tag but the version is read from it.
  changes = `git status --porcelain --untracked-files=no`
  unless changes.empty?
    raise "The working tree has changes that aren't committed:\n#{changes}"
  end
  unless meson_version == version
    raise "The version in meson.build (#{meson_version}) isn't " +
          "the one in configure.ac (#{version})"
  end
  unless news_version == version
    raise "The latest version in NEWS.md (#{news_version}) isn't " +
          "the one in configure.ac (#{version})"
  end
  unless `git tag --list #{version}`.empty?
    raise "The tag #{version} already exists"
  end
end

desc "Tag"
task :tag => :check do
  sh("git", "tag", "-a", version, "-m", "uim #{version}!!!")
  sh("git", "push", "origin", version)
end

namespace :version do
  desc "Bump version"
  task :bump do
    next_version = version.succ
    next_major, next_minor, next_patch = next_version.split(".")
    configure_ac =
      File.read("configure.ac").
        gsub(/(UIM_MAJOR_VERSION\],\s*\[)\d+/) {"#{$1}#{next_major}"}.
        gsub(/(UIM_MINOR_VERSION\],\s*\[)\d+/) {"#{$1}#{next_minor}"}.
        gsub(/(UIM_PATCHLEVEL_VERSION\],\s*\[)\d+/) {"#{$1}#{next_patch}"}
    File.write("configure.ac", configure_ac)
    meson_build =
      File.read("meson.build").
        sub(/^(        version: ')[\d.]+'/) {"#{$1}#{next_version}'"}
    File.write("meson.build", meson_build)
    sh("git", "add", "configure.ac", "meson.build")
    sh("git", "commit", "-m", "Bump version")
    sh("git", "push")
  end
end

desc "Release"
task :release => ["tag", "version:bump"]
