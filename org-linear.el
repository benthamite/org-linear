;;; org-linear.el --- Two-way sync between Linear and an Org file -*- lexical-binding: t -*-

;; Copyright (C) 2026 Pablo Stafforini

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/org-linear
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.7") (transient "0.4"))
;; Keywords: outlines, convenience, tools

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Mirror the issues of one or more Linear teams in an Org file and keep the
;; two in sync in both directions.  Linear stays the authoritative copy; the
;; file is a mirror you edit with ordinary Org commands.  Each project is a
;; level-1 heading and each issue a level-2 heading under it.  Workflow states
;; are TODO keywords, due dates are deadlines, the assignee and labels are
;; tags, priorities are cookies, the description is the body (converted from
;; and to Markdown by pandoc) and comments are notes in the log drawer.
;;
;; A sync fetches the issues, merges them three-way against the state recorded
;; at the previous sync, applies Linear's changes to the file and sends the
;; file's changes to Linear.  When both sides changed the same field, Linear's
;; value wins and yours is kept in the sync log.  Before each write the issue's
;; last edit is checked, so a change made in Linear meanwhile is never
;; overwritten.  All network work runs in subprocesses.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'org)
(require 'org-archive)
(require 'org-id)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'url-util)

(declare-function auth-source-search "auth-source")

;;;; User options

(defgroup org-linear ()
  "Two-way sync between Linear and an Org file."
  :group 'org
  :prefix "org-linear-")

(defcustom org-linear-teams nil
  "Keys of the Linear teams whose issues the file mirrors, such as (\"ENG\")."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-file (expand-file-name "linear.org" org-directory)
  "Org file that mirrors the issues."
  :type 'file
  :group 'org-linear)

(defcustom org-linear-file-header
  "#+TITLE: Linear
#+STARTUP: overview logdrawer
#+PRIORITIES: A D D
#+TODO: TRIAGE(r) BACKLOG(b) TODO(t) DOING(g) | DONE(d) CANCELLED(c@)
"
  "Header written to a new `org-linear-file'.
Its TODO line must list every keyword that `org-linear-type-keywords' and
`org-linear-state-keywords' produce, and its priorities must cover
`org-linear-priorities'.  Notes must go into a drawer, here through the
`logdrawer' startup option, or they would count as part of the description."
  :type 'string
  :group 'org-linear)

(defcustom org-linear-api-key nil
  "Your Linear API key, a function that returns it, or nil.
When nil, and `org-linear-api-key-command' is nil too, the key is read
with `auth-source' for the host \"api.linear.app\".  A function is called
at the start of each sync, so it should not block for long."
  :type '(choice (const :tag "Use auth-source" nil) string function)
  :group 'org-linear)

(defcustom org-linear-api-key-command nil
  "Command, as a list of strings, that prints the Linear API key, or nil.
It runs asynchronously at the start of each sync, so it may be slow, as
reading from a password manager can be.  It takes precedence over
`org-linear-api-key'."
  :type '(choice (const nil) (repeat string))
  :group 'org-linear)

(defcustom org-linear-api-key-forget-command nil
  "Command, as a list of strings, that drops a cached API key, or nil.
When Linear rejects the key, the sync runs this command and retries once,
so that a key cached by `org-linear-api-key-command' is read afresh."
  :type '(choice (const nil) (repeat string))
  :group 'org-linear)

(defcustom org-linear-state-file
  (expand-file-name "org-linear/state.eld"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "File holding each issue as it was at the last sync."
  :type 'file
  :group 'org-linear)

(defcustom org-linear-type-keywords
  '(("triage" . "TRIAGE")
    ("backlog" . "BACKLOG")
    ("unstarted" . "TODO")
    ("started" . "DOING")
    ("completed" . "DONE")
    ("canceled" . "CANCELLED")
    ("duplicate" . "CANCELLED"))
  "Linear workflow state types and the TODO keywords that stand for them."
  :type '(alist :key-type string :value-type string)
  :group 'org-linear)

(defcustom org-linear-state-keywords nil
  "Workflow state names and their TODO keywords, overriding the state's type.
For example \\='((\"Waiting\" . \"WAITING\")) gives a state named Waiting
its own keyword."
  :type '(alist :key-type string :value-type string)
  :group 'org-linear)

(defcustom org-linear-keyword-states nil
  "TODO keywords and the workflow state name each one is sent as.
A keyword not listed here is sent as the first state of the issue's team
that maps to it, in Linear's order of state types and positions."
  :type '(alist :key-type string :value-type string)
  :group 'org-linear)

(defcustom org-linear-priorities
  '((1 . "A") (2 . "B") (3 . "C") (4 . "D"))
  "Linear priorities (1 urgent, 2 high, 3 medium, 4 low) and their Org cookies.
Linear's \"no priority\" is no cookie.  A cookie not listed here is sent
as the priority of the nearest listed cookie above it, and the heading
keeps it while its issue keeps that priority."
  :type '(alist :key-type integer :value-type string)
  :group 'org-linear)

(defcustom org-linear-user-tags nil
  "Linear user names and the tags that stand for them.
A user not listed here gets the first word of their name in lower case,
or their full name if another member's would give the same tag."
  :type '(alist :key-type string :value-type string)
  :group 'org-linear)

(defcustom org-linear-start-date-label nil
  "Label that marks an issue as having a start date, or nil for none.
Linear issues have no start date.  When this is a label's name, such as
\"deferred\", `SCHEDULED' syncs with a \"Start: YYYY-MM-DD\" first line in
the description plus this label, and neither appears in the heading: the
line leaves the body, and the label's tag leaves the tags while the date
is set.  When it is nil, `SCHEDULED' stays in the file and is never sent."
  :type '(choice (const :tag "Do not sync SCHEDULED" nil) string)
  :group 'org-linear)

(defcustom org-linear-closed-retention-days 7
  "Days a closed issue stays in the file after it was closed.
Afterwards it moves to `org-linear-archive-file', or is deleted.  With 0,
it leaves at the first sync that finds it closed; an issue you close in the
file leaves right after the sync that sends the change."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-archive-file "%s-archive.org"
  "Org file that closed issues move to when they leave the file, or nil.
A \"%s\" in the name stands for the name of `org-linear-file' without its
directory and extension, and a relative name is relative to that file's
directory: the default gives \"linear-archive.org\" next to \"linear.org\".
When the mirror is split into files of their own per project (see
`org-linear-project-files-directory'), each file has an archive of its
own: \"%s\" stands for that file's name and a relative name is relative to
the directory, so that \"archive/%s.org\" keeps the archives apart.
Issues are filed under their project's heading, with Org's archive
properties, as `org-archive-subtree' does.  When nil, closed issues are
deleted from the file instead, unless their heading holds something not
in Linear."
  :type '(choice (const :tag "Delete closed issues" nil) file)
  :group 'org-linear)

(defcustom org-linear-pull-interval 600
  "Seconds between background syncs in `org-linear-auto-sync-mode'."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-hide-others-in-agenda t
  "Non-nil means `org-linear-agenda-skip' hides issues assigned to others."
  :type 'boolean
  :group 'org-linear)

(defcustom org-linear-agenda-keep-tags nil
  "Tags that keep an issue in the agenda even when it is assigned to others.
For example (\"joint\"), for a team that labels work it shares."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-my-issues-sections
  '(("Triage" . "TRIAGE")
    ("In progress" . "DOING")
    ("Waiting" . "WAITING")
    ("To do" . "TODO"))
  "Sections of `org-linear-my-issues', as (HEADER . TODO-KEYWORD), in order.
A section whose keyword the file does not define is left out."
  :type '(alist :key-type string :value-type string)
  :group 'org-linear)

(defcustom org-linear-my-issues-sync t
  "Non-nil means `org-linear-my-issues' syncs when it opens.
The list appears at once from the file and is rebuilt if the sync brings
changes.  No sync starts while the file has unsaved edits."
  :type 'boolean
  :group 'org-linear)

(defcustom org-linear-emacs-link-types '("id")
  "Org link types that open in Emacs when clicked in Linear.
A link of one of these types, such as [[id:...][a heading]], means
nothing to a browser.  In a description sent to Linear it becomes an
org-protocol link, org-protocol://org-linear-open?link=..., which opens
the Org link in Emacs (`org-linear-protocol-open'); a description read
from Linear has it turned back into the Org link.  Opening one needs
`org-protocol' loaded and the operating system to hand org-protocol://
links to emacsclient.

Only these types are opened that way, because any web page can send
Emacs an org-protocol link: name only types whose links just show
something.  Links of other types are sent as they are."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-pandoc-program "pandoc"
  "Pandoc executable used to convert between Markdown and Org."
  :type 'string
  :group 'org-linear)

(defcustom org-linear-curl-program "curl"
  "Curl executable used to talk to Linear's API."
  :type 'string
  :group 'org-linear)

(defcustom org-linear-timeout 60
  "Seconds after which a request to Linear is abandoned."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-stall-minutes 15
  "Minutes without progress after which a running sync counts as stalled.
A stalled sync stays marked as running, so no later sync starts until
`org-linear-end-stalled-sync' ends it.  The next sync requested after it
stalls reports it in the echo area and the sync log."
  :type 'integer
  :group 'org-linear)

(defconst org-linear-api-url "https://api.linear.app/graphql"
  "Linear's GraphQL endpoint.")

;;;; Internal state

(defconst org-linear--fields
  '(:title :todo :priority :tags :deadline :scheduled :project :body)
  "Issue fields merged between the file and Linear.")

(defconst org-linear--type-order
  '("triage" "backlog" "unstarted" "started" "completed" "canceled" "duplicate")
  "Linear's state types in workflow order.")

(defvar org-linear-auto-sync-mode)
(defvar org-agenda-custom-commands)
(defvar org-agenda-finalize-hook)

(defvar org-linear--list-buffer nil
  "The buffer showing `org-linear-my-issues', or nil.")

(defvar org-linear--refresh-list nil
  "Non-nil means the sync in progress rebuilds the list if it brings changes.")

(defvar org-linear--announce nil
  "Non-nil means the sync in progress reports its end even if nothing changed.")

(defvar org-linear--agenda-project-width 0
  "Width of the project column in `org-linear-my-issues'.")

(defvar org-linear--state nil
  "Sync state, a plist.
:tasks is a hash table from issue ID to the issue as it was at the last
sync, and :objects one from the ID of a project, initiative or milestone
of the in-place layout to its state; :rejected-adds lists new issues and
objects Linear refused to create; :me-tag,
:user-tags and :label-tags record the tags of the last sync, for the
agenda.")

(defvar org-linear--meta nil
  "The teams, states, users, labels and projects of the sync in progress.")

(defvar org-linear--api-key-cache nil
  "The API key, held only while a sync runs.")

(defvar org-linear--busy nil
  "Non-nil while a sync runs.")

(defvar org-linear--progress nil
  "How far the sync in progress has got, a plist.
:started is when it started and :at when it last made progress, both as
from `float-time'; :step says what it did then; :reported is non-nil
once its stall has been reported.")

(defvar org-linear--pending nil
  "Non-nil when a sync was requested while another one ran.")

(defvar org-linear-failure-functions nil
  "Abnormal hook run when a sync that no command started fails.
That is a sync started by the timer of `org-linear-auto-sync-mode'.  Each
function is called with two arguments: a symbol naming the failure, and
the error, as `condition-case' binds it, whose message names the profile.
The symbol is `org-linear-sync' for a failed sync, once per failed sync,
whether the sync failed at once or later, in Linear's answer.  It is
`org-linear-stall' when such a sync finds the running one stalled, once
per stalled sync.  It is `org-linear-rejection' when Linear rejects a
write inside such a sync, once per issue and reason: a rejection that
stands is not reported again until its reason changes or the issue has
been written.  So only `org-linear-sync' recurs while its cause lasts.
An error in a function is shown and does not stop the sync.")

(defvar org-linear--reported-rejections (make-hash-table :test #'equal)
  "Rejections already passed to `org-linear-failure-functions'.
Keys are (PROFILE . ISSUE), ISSUE being the issue's ID or, for a new
issue, its title; values are Linear's reason.  A standing rejection is
reported once; an entry is dropped when its issue is written.")

(defvar org-linear--scheduled nil
  "Non-nil while the timer of `org-linear-auto-sync-mode' starts a sync.")

(defvar org-linear--unattended nil
  "Non-nil when the sync in progress was started by the timer, not a command.")

(defvar org-linear--saving nil
  "Non-nil while the sync itself saves the file.")

(defvar org-linear--archive nil
  "The archives a sync or a command may file issues in now, or nil if none.
A list whose car is t and whose cdr is an alist from each archive's file
name to its buffer, or to nil when that archive cannot take issues now.
An archive is opened when an issue first needs it.")

(defvar org-linear--stats nil
  "Counts for the sync in progress, a plist.")

(defvar org-linear--rerun nil
  "Non-nil when the sync must run again.
Linear refused a write, or a closed issue can leave once its edits are sent.")

(defvar org-linear--reruns 0
  "Consecutive reruns of the sync.")

(defvar org-linear--scan nil
  "The in-place layout's view of the files during a sync, a plist.")

(defvar org-linear--body-overrides nil
  "Hash table from issue ID to the Org body a sync pulls instead of pandoc's.")

(defvar-local org-linear--file nil
  "The file whose text the current buffer holds without visiting it, or nil.
The in-place layout reads the files nobody visits in such buffers; see
`org-linear-in-place--read-buffer'.")

(defvar org-linear--views nil
  "Hash table from issue heading markers to their views, read before applying.
`org-linear--local-view' takes a heading's view from it once, the first
time it is asked, so that applying a sync reads only what it changes.")

(defvar org-linear--placements nil
  "Hash table from issue heading markers to the relations they must show.
Each value is a plist of the relations, :project, :milestone and :parent,
that the merge pulled from Linear; the others stay as the heading's
place shows them.  Bound while the mirror layout applies a sync with a
hierarchy, which moves the headings once every issue is merged.")

(defvar org-linear--removals nil
  "Headings that leave the file once the sync has placed the others.
Each is (ID . FUNCTION), FUNCTION removing the heading of issue ID.
Bound while the mirror layout applies a sync with a hierarchy, so that
the sub-issues of a heading that leaves move out of it first.")

(defvar org-linear--skipped-pending nil
  "Non-nil when a relation to a heading not yet in Linear waited.
It is sent by the sync that runs once that heading is created.")

(defvar org-linear--apply-index nil
  "The index of the file while the mirror layout applies a sync.")

(defconst org-linear--log-buffer "*org-linear*"
  "Buffer that records conflicts, refusals and errors.")

;;;; In-place layout options

(defcustom org-linear-layout 'mirror
  "How the Org side is laid out.
`mirror' keeps every issue in `org-linear-file', under its project's
heading, with Linear as the primary copy.  `in-place' syncs TODO headings
wherever they are in the files under `org-linear-directories', with Org
as the primary copy; see the manual."
  :type '(choice (const mirror) (const in-place))
  :group 'org-linear)

(defcustom org-linear-directories nil
  "Directories whose Org files the in-place layout syncs, recursively."
  :type '(repeat directory)
  :group 'org-linear)

(defcustom org-linear-exclude-files nil
  "Regexps matching the absolute names of files the in-place layout leaves out."
  :type '(repeat regexp)
  :group 'org-linear)

(defcustom org-linear-exclude-tags nil
  "Tags whose headings the in-place layout leaves out, inherited ones included."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-exclude-keywords nil
  "TODO keywords whose headings the in-place layout leaves out."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-inbox-file nil
  "File where the in-place layout puts issues created in Linear."
  :type '(choice (const nil) file)
  :group 'org-linear)

(defcustom org-linear-inbox-heading "Linear"
  "Top-level heading of `org-linear-inbox-file' that takes new issues."
  :type 'string
  :group 'org-linear)

(defcustom org-linear-conflict-winner 'linear
  "Which side keeps a field that changed on both sides since the last sync.
The other side's value is written to the sync log."
  :type '(choice (const linear) (const org))
  :group 'org-linear)

(defcustom org-linear-assign-new-issues nil
  "Non-nil means the in-place layout assigns the issues it creates to you.
You are the owner of the API key.  Otherwise those issues have no
assignee, and Linear's \"My issues\" leaves them out."
  :type 'boolean
  :group 'org-linear)

(defcustom org-linear-merge-body-function nil
  "Function that merges a Linear description edit into an Org body, or nil.
The in-place layout calls it when Linear changed a description and the
Org body would not survive a conversion to Markdown and back.  It gets
ORG-BODY, the Markdown OLD-MD of the last sync, Linear's NEW-MD and a
CALLBACK, and must call CALLBACK with the merged Org body, or nil if it
failed.  The result is used only if it converts to NEW-MD."
  :type '(choice (const nil) function)
  :group 'org-linear)

(defcustom org-linear-create-limit 50
  "Most issues the in-place layout creates in one sync.
A large import spreads over several syncs, within Linear's rate limits."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-archive-limit 5
  "Most issues one in-place sync archives because their headings vanished.
More than this, as when a directory leaves `org-linear-directories',
archives none and logs why.  Projects, initiatives and milestones whose
headings vanished count too."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-removal-limit 20
  "Most headings one sync removes because their issues left Linear.
When more issues than this are missing from Linear's answer, and they
are more than half of the file's, the sync removes none of them and logs
why: such an answer is far likelier to be wrong than true.  Raise it for
one sync when that many issues did leave, as after a change of
`org-linear-teams'."
  :type 'integer
  :group 'org-linear)

(defcustom org-linear-project-keywords nil
  "TODO keywords of the headings the in-place layout syncs as projects.
Such a heading is never an issue.  One that holds tasks or milestones,
or nothing, becomes a Linear project in the team; one that holds other
project headings becomes an initiative; one that holds both becomes
both.  See the manual.  A keyword that is also in
`org-linear-exclude-keywords' is left out."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-milestone-keywords nil
  "TODO keywords of the headings synced as milestones.
Such a heading is never an issue.  In the in-place layout it becomes a
milestone of the Linear project of the nearest project heading above it,
and the issues below it are assigned to it.  A keyword that is also in
`org-linear-exclude-keywords' is left out.  In the mirror layout, setting
it also shows each project's milestones as level-2 headings with the
first of these keywords, and sub-issues under their parents; see the
manual."
  :type '(repeat string)
  :group 'org-linear)

(defcustom org-linear-outcome-property "OUTCOME"
  "Property of a project heading that states the outcome the project aims at.
In the in-place layout it syncs both ways with the short summary of the
heading's Linear project or initiative, while the heading's body is the
longer overview.  See `org-linear-project-create'."
  :type 'string
  :group 'org-linear)

(defcustom org-linear-project-file nil
  "File in which `org-linear-project-create' puts a project with no parent.
A project with a parent goes under the parent's heading.  Nil means the
file of the current buffer, if it is an Org file."
  :type '(choice (const :tag "The current file" nil) file)
  :group 'org-linear)

(defcustom org-linear-project-files-directory nil
  "Directory in which each project with no parent gets a file of its own.
In the mirror layout, setting it splits the mirror: each top-level
heading, a project or \"No project\", is kept in a file of its own in
this directory, named as below, instead of in `org-linear-file'.
Every \".org\" file directly in the directory, other than the archives
\(see `org-linear-archive-file'), belongs to the mirror.  In the in-place
layout, with it set, `org-linear-project-create' does not use
`org-linear-project-file': it puts such a project in NAME.org in this
directory, which it creates when missing.  NAME is the name of the
project's directory, without leading dots, when the project names one
\(see `org-linear-project-directory-property'), and otherwise the
project's name in lower case with a hyphen for each run of other
characters than letters and digits.  A file that exists already gets the
project at its end.  Nil means `org-linear-project-file' decides."
  :type '(choice (const :tag "None" nil) directory)
  :group 'org-linear)

(defcustom org-linear-project-directory-property nil
  "Property of a project heading that names the project's directory, or nil.
With it set, `org-linear-project-create' asks for a directory and refuses
one that another project heading already names.  Nil means projects name
no directory."
  :type '(choice (const :tag "None" nil) string)
  :group 'org-linear)

;;;; Profiles

(defcustom org-linear-profiles nil
  "Further sync configurations, each with its own options and state.
An alist of (NAME . OPTIONS).  NAME is a symbol.  OPTIONS is a plist
whose keys name user options of org-linear without their prefix, so
that `:teams' sets `org-linear-teams'.  An option a profile leaves out
takes its global value, except `org-linear-state-file', which defaults
to a file named after the profile beside the global one.  The global
options make up the default profile, which syncs when `org-linear-teams'
is set.  Each profile keeps its own sync state, log and timer, so that
profiles can talk to different Linear workspaces."
  :type '(alist :key-type symbol :value-type plist)
  :group 'org-linear)

(defvar org-linear--profile nil
  "Name of the profile whose options and state are in effect, or nil.
Nil is the default profile, whose options are the global ones.")

(defvar-local org-linear--buffer-profile nil
  "Name of the profile the current buffer belongs to, or nil for the default.")

(defvar org-linear--profile-states (make-hash-table :test #'eq)
  "Hash table from profile name to its state, an alist (VARIABLE . VALUE).
The key nil is the default profile.  A profile's entry is written each
time Emacs leaves it for another profile and read each time it returns,
so that a profile entered again inside another one sees its live state.")

(defvar org-linear--timers nil
  "Alist from profile name to the timer of `org-linear-auto-sync-mode'.")

(defconst org-linear--profile-state-variables
  '(org-linear--state org-linear--meta org-linear--api-key-cache org-linear--busy
    org-linear--progress org-linear--pending org-linear--saving org-linear--archive org-linear--stats
    org-linear--rerun org-linear--reruns org-linear--announce org-linear--refresh-list
    org-linear--list-buffer org-linear--agenda-project-width org-linear--scan
    org-linear--body-overrides org-linear--unattended)
  "Variables that hold the state of one profile's sync.")

(defun org-linear--option-variables ()
  "Return the user options a profile can set, and the log buffer's name."
  (cons 'org-linear--log-buffer
        (delq 'org-linear-profiles
              (mapcar #'car (seq-filter (lambda (member) (eq (cadr member) 'custom-variable))
                                        (get 'org-linear 'custom-group))))))

(defvar org-linear--outer-values nil
  "Alist of the user options as they are outside any profile.
Bound while a profile other than the default is in effect, so that
switching to another profile, or back to the default, starts from them.")

(defun org-linear--call-with-profile (name function)
  "Call FUNCTION with the options and state of profile NAME in effect.
NAME is a symbol from `org-linear-profiles', or nil for the default
profile.  Switching saves the state of the profile left and loads it
again afterwards, and saves NAME's state when FUNCTION returns or exits
nonlocally, so that profiles entered inside one another, as hooks,
timers and process callbacks can make them, never work on stale copies."
  (if (eq name org-linear--profile)
      (funcall function)
    (let* ((current org-linear--profile)
           (options (org-linear--option-variables))
           (outer (or org-linear--outer-values
                      (mapcar (lambda (variable) (cons variable (symbol-value variable)))
                              (cons 'org-linear-profiles options)))))
      (org-linear--store-profile-state current)
      (unwind-protect
          (cl-progv (append '(org-linear--profile org-linear--outer-values)
                            options org-linear--profile-state-variables)
              (append (list name outer)
                      (mapcar (lambda (variable) (org-linear--option-value name variable outer))
                              options)
                      (mapcar (lambda (variable) (org-linear--state-value name variable))
                              org-linear--profile-state-variables))
            (unwind-protect
                (funcall function)
              (org-linear--store-profile-state name)))
        (org-linear--load-profile-state current)))))

(defmacro org-linear--with-profile (name &rest body)
  "Run BODY with the options and state of profile NAME in effect."
  (declare (indent 1) (debug t))
  `(org-linear--call-with-profile ,name (lambda () ,@body)))

(defun org-linear--option-value (name variable outer)
  "Return the value the option VARIABLE has in profile NAME.
OUTER is an alist of the options outside any profile."
  (let ((global (cdr (assq variable outer))))
    (cond
     ((null name) global)
     ((eq variable 'org-linear--log-buffer) (format "*org-linear: %s*" name))
     (t
      (let* ((options (cdr (org-linear--profile-entry name outer)))
             (key (intern (concat ":" (string-remove-prefix "org-linear-"
                                                            (symbol-name variable))))))
        (cond ((plist-member options key) (plist-get options key))
              ((eq variable 'org-linear-state-file)
               (org-linear--profile-state-file name global))
              (t global)))))))

(defun org-linear--state-value (name variable)
  "Return the value the state VARIABLE has in profile NAME."
  (let ((saved (assq variable (gethash name org-linear--profile-states))))
    (cond (saved (cdr saved))
          ((memq variable '(org-linear--reruns org-linear--agenda-project-width)) 0))))

(defun org-linear--profile-entry (name outer)
  "Return the entry of profile NAME in `org-linear-profiles' as OUTER has it.
Signal an error if there is none."
  (or (assq name (cdr (assq 'org-linear-profiles outer)))
      (user-error "No profile %s in `org-linear-profiles'" name)))

(defun org-linear--profile-state-file (name global)
  "Return the default state file of profile NAME, beside GLOBAL's."
  (expand-file-name (format "%s-%s.%s" (file-name-base global) name
                            (or (file-name-extension global) "eld"))
                    (file-name-directory global)))

(defun org-linear--store-profile-state (name)
  "Save the state variables of profile NAME from their current values."
  (puthash name (mapcar (lambda (variable) (cons variable (symbol-value variable)))
                        org-linear--profile-state-variables)
           org-linear--profile-states))

(defun org-linear--load-profile-state (name)
  "Set the state variables to the saved state of profile NAME."
  (dolist (pair (gethash name org-linear--profile-states))
    (set (car pair) (cdr pair))))

(defun org-linear--bound (function)
  "Return FUNCTION wrapped to run in the profile in effect now.
Asynchronous callbacks, timers and hooks run outside any dynamic
binding, so whatever starts them wraps them with this."
  (let ((name org-linear--profile))
    (lambda (&rest args)
      (org-linear--call-with-profile name (lambda () (apply function args))))))

(defun org-linear--profile-names ()
  "Return the names of the profiles that sync, nil standing for the default.
The default profile comes first, and syncs only when `org-linear-teams'
is set."
  (let ((outer (or org-linear--outer-values
                   `((org-linear-teams . ,org-linear-teams)
                     (org-linear-profiles . ,org-linear-profiles)))))
    (append (and (cdr (assq 'org-linear-teams outer)) (list nil))
            (mapcar #'car (cdr (assq 'org-linear-profiles outer))))))

(defun org-linear--read-profile ()
  "Ask for a profile and return its name, nil for the default."
  (let* ((choices (mapcar (lambda (name) (cons (if name (symbol-name name) "default") name))
                          (org-linear--profile-names))))
    (cdr (assoc (completing-read "Profile: " choices nil t) choices))))

;;;; Commands

;;;###autoload
(defun org-linear-sync (&optional announce profile)
  "Sync `org-linear-file' with Linear in both directions.
Save the file first, so that its edits are sent.  With ANNOUNCE, as when
called interactively, report the start and the end of the sync even if
it changes nothing; background syncs report only changes.  PROFILE names
the profile to sync; interactively it is the current buffer's, or the
one you choose with a prefix argument.  Called from Lisp without it, the
sync runs in the profile in effect."
  (interactive (list t (if current-prefix-arg
                           (org-linear--read-profile)
                         (or org-linear--buffer-profile 'default))))
  (if (and profile (not (eq profile org-linear--profile)))
      (org-linear--with-profile (unless (eq profile 'default) profile)
        (org-linear--sync announce))
    (org-linear--sync announce)))

(defmacro org-linear--ending-sync-on-failure (&rest body)
  "Run BODY, and end the sync as failed if BODY does not return normally.
An error is logged with its message.  A quit, or a throw such as leaving
a debugger with `top-level', is not an error, so `condition-case' alone
let it through and left `org-linear--busy' set: every later sync then
only queued itself behind one that would never end.  Such an exit ends
the sync too, and then continues."
  (declare (indent 0) (debug t))
  (let ((returned (make-symbol "returned")))
    `(let ((,returned nil))
       (unwind-protect
           (condition-case failure
               (prog1 (progn ,@body) (setq ,returned t))
             (error (setq ,returned t)
                    (org-linear--fail "%s" (error-message-string failure))))
         (unless ,returned
           (org-linear--fail "interrupted before it finished"))))))

(defun org-linear--sync (announce)
  "Sync in the profile in effect; ANNOUNCE is as in `org-linear-sync'."
  (unless org-linear-teams
    (user-error "Set `org-linear-teams' to the keys of the teams to mirror"))
  (when announce
    (setq org-linear--announce t)
    (message (if org-linear--busy
                 "Linear sync: one is running; another will follow"
               "Linear sync: started")))
  (if org-linear--busy
      (progn (org-linear--report-stall)
             (setq org-linear--pending t))
    (org-linear--start-progress)
    (setq org-linear--busy t
          org-linear--unattended org-linear--scheduled
          org-linear--pending nil
          org-linear--rerun nil
          org-linear--stats (list :pulled 0 :pushed 0 :created 0 :archived 0
                                  :conflicts 0 :errors 0))
    (org-linear--ending-sync-on-failure
      (org-linear--start))))

(defun org-linear--start-progress ()
  "Record that a sync starts now."
  (let ((now (float-time)))
    (setq org-linear--progress (list :started now :at now :step "started"))))

(defun org-linear--note-progress (step)
  "Record that the sync in progress has just reached STEP, a string."
  (when org-linear--busy
    (setq org-linear--progress
          (list :started (plist-get org-linear--progress :started)
                :at (float-time) :step step))))

(defun org-linear--report-stall ()
  "Report the running sync as stalled, once, if it is.
The report goes to the echo area and the sync log, since a stalled sync
stops every later one until `org-linear-end-stalled-sync' ends it."
  (when (and (org-linear--stalled-p)
             (not (plist-get org-linear--progress :reported)))
    (setq org-linear--progress (plist-put (copy-sequence org-linear--progress) :reported t))
    (let ((text (format "the sync started at %s has made no progress since %s, after: %s; no sync runs until M-x org-linear-end-stalled-sync ends it"
                        (format-time-string "%F %T" (plist-get org-linear--progress :started))
                        (format-time-string "%T" (plist-get org-linear--progress :at))
                        (plist-get org-linear--progress :step))))
      (org-linear--log "Stalled: %s" text)
      (message "Linear sync stalled: %s" text)
      (when org-linear--scheduled
        (org-linear--run-failure-functions (concat "stalled: " text)
                                           'org-linear-stall)))))

(defun org-linear--stalled-p ()
  "Return non-nil if the running sync has made no progress for too long.
Too long is `org-linear-stall-minutes'."
  (let ((at (plist-get org-linear--progress :at)))
    (and org-linear--busy at
         (> (- (float-time) at) (* 60 org-linear-stall-minutes)))))

;;;###autoload
(defun org-linear-end-stalled-sync (&optional profile)
  "End the running sync of PROFILE as failed, so that later syncs can run.
Use it when a sync has stalled (see `org-linear-stall-minutes').  It
asks first if the sync is still making progress.  PROFILE is as in
`org-linear-sync'."
  (interactive (list (if current-prefix-arg
                         (org-linear--read-profile)
                       (or org-linear--buffer-profile 'default))))
  (if (and profile (not (eq profile org-linear--profile)))
      (org-linear--with-profile (unless (eq profile 'default) profile)
        (org-linear--end-stalled-sync))
    (org-linear--end-stalled-sync)))

(defun org-linear--end-stalled-sync ()
  "End the running sync of the profile in effect, if confirmed."
  (cond
   ((not org-linear--busy) (message "No Linear sync is running"))
   ((or (org-linear--stalled-p)
        (y-or-n-p "The Linear sync is still making progress; end it anyway? "))
    (org-linear--fail "ended by hand after %s"
                      (or (plist-get org-linear--progress :step) "an unknown step")))))

(autoload 'org-linear-preview "org-linear-in-place"
  "Show what the next in-place sync would create and skip." t)
(declare-function org-linear-in-place--start "org-linear-in-place" ())
(declare-function org-linear-in-place--set-todo "org-linear-in-place" (keyword task))
(declare-function org-linear-in-place--run-archive "org-linear-in-place" (op next))
(declare-function org-linear-in-place--link-created "org-linear-in-place" (place view md task))
(declare-function org-linear-in-place--flush "org-linear-in-place" ())
(declare-function org-linear-in-place--after-failure "org-linear-in-place" ())
(declare-function org-linear-in-place--known-relations "org-linear-in-place" (op))
(declare-function org-linear-in-place--sent-relations "org-linear-in-place" (base relations))
(declare-function org-linear-in-place--run-object "org-linear-in-place" (op next))
(declare-function org-linear-in-place--run-slices "org-linear-in-place" (step done))
(declare-function org-linear-in-place--object "org-linear-in-place" (kind node))
(declare-function org-linear-in-place--object-remote-view "org-linear-in-place"
                  (object converted base held))
(declare-function org-linear-in-place--fetch-object-chunks "org-linear-in-place"
                  (chunks acc callback))
(declare-function org-linear-in-place--mutation "org-linear-in-place" (kind action))
(declare-function org-linear-in-place--create-input "org-linear-in-place" (op md))
(declare-function org-linear-in-place--payload "org-linear-in-place" (kind action data))
(defvar org-linear-in-place--object-fields)

(defun org-linear--start ()
  "Save the file if needed, then fetch the issues."
  (org-linear--load-state)
  (if (eq org-linear-layout 'in-place)
      (progn (require 'org-linear-in-place)
             (org-linear-in-place--start))
    (org-linear--start-mirror)))

(defun org-linear--start-mirror ()
  "Start a sync of the mirror layout: save the file, then fetch the issues.
A split mirror's files with unsaved edits are saved before it is read."
  (when (org-linear--split-p)
    (mapc #'org-linear--save (org-linear--mirror-buffers)))
  (let ((buffer (if (org-linear--split-p)
                    (org-linear--split-buffer t)
                  (org-linear--buffer))))
    (with-current-buffer buffer
      (when (buffer-modified-p)
        (org-linear--save buffer)))
    (org-linear--fetch
     buffer (lambda (data) (org-linear--on-fetch buffer data)))))

;;;###autoload
(defun org-linear-my-issues ()
  "Show your open issues in an agenda, grouped by status.
Issues assigned to others are left out, as `org-linear-agenda-skip'
decides, and so are issues scheduled for a later day, whatever the
`org-agenda-todo-ignore-*' options say.  A due date is shown in
`org-imminent-deadline' once it is today or past, and in
`org-upcoming-deadline' within `org-deadline-warning-days'.  The sections are
`org-linear-my-issues-sections'.  The list is rebuilt on each call, even
when `org-agenda-sticky' would reuse it, and it then syncs, as
`org-linear-my-issues-sync' says."
  (interactive)
  (require 'org-agenda)
  (org-linear--load-state)
  (when-let* ((sticky (get-buffer "*Org Agenda(L)*")))
    (kill-buffer sticky))
  (setq org-linear--agenda-project-width
        (org-linear--longest-project-name (org-linear--buffer)))
  (let* ((files (org-linear--mirror-files))
         (keywords (with-current-buffer (org-linear--buffer) org-todo-keywords-1))
         (blocks (cl-loop for (header . keyword) in org-linear-my-issues-sections
                          when (member keyword keywords)
                          collect `(todo ,keyword ((org-agenda-overriding-header ,header)))))
         (org-agenda-custom-commands
          `(("L" "Linear: my issues" ,blocks
             ((org-agenda-files ',files)
              (org-agenda-skip-function-global #'org-linear-agenda-skip)
              (org-agenda-prefix-format '((todo . " %(org-linear--agenda-context) ")))
              (org-agenda-todo-keyword-format "")
              (org-agenda-todo-ignore-with-date nil)
              (org-agenda-todo-ignore-deadlines nil)
              (org-agenda-todo-ignore-timestamp nil)
              (org-agenda-todo-ignore-scheduled 'future)
              (org-agenda-finalize-hook (org-linear--list-finalize-functions))
              (org-agenda-sorting-strategy '((todo deadline-up priority-down alpha-up))))))))
    (org-agenda nil "L"))
  (when org-linear-my-issues-sync
    (setq org-linear--refresh-list t)
    (org-linear--timer-sync)
    (unless org-linear--busy
      (setq org-linear--refresh-list nil))))

(defun org-linear--list-finalize-functions ()
  "Return the value of `org-agenda-finalize-hook' for a build of the list.
That is `org-linear--list-setup' followed by the hook's global value, as
it is at this build, so that what other packages add to an agenda's lines
is added to the list's too, each time it is rebuilt."
  (cons #'org-linear--list-setup
        (remq #'org-linear--list-setup (default-value 'org-agenda-finalize-hook))))

(declare-function org-agenda-todo "org-agenda" (&optional arg))
(declare-function org-agenda-add-note "org-agenda" (&optional arg))
(declare-function org-agenda-redo "org-agenda" (&optional all))
(declare-function org-agenda-refile "org-agenda" (&optional goto rfloc no-update))
(declare-function org-refile "org-refile" (&optional arg default-buffer rfloc msg))

(defvar org-linear-my-issues-mode-map (make-sparse-keymap)
  "Keymap of `org-linear-my-issues-mode'.")

;; The keys are set outside the `defvar', whose value form runs only the
;; first time: loading the package again in a running Emacs, as an update
;; does, would otherwise leave the keymap with the keys of the old code.
(define-key org-linear-my-issues-mode-map "t" #'org-linear-my-issues-todo)
(define-key org-linear-my-issues-mode-map "." #'org-linear-menu)
(define-key org-linear-my-issues-mode-map [remap org-agenda-refile] #'org-linear-set-project)

(define-minor-mode org-linear-my-issues-mode
  "Minor mode for the list of `org-linear-my-issues'.
Changing an issue's status rebuilds the list, so that the issue moves to
its new section at once.  Refiling an issue asks only for a project, as
`org-linear-set-project' does.  \\<org-linear-my-issues-mode-map>\\[org-linear-menu] opens `org-linear-menu'."
  :keymap org-linear-my-issues-mode-map)

(defun org-linear--list-setup ()
  "Set up the agenda buffer being built as the list of your issues.
Killing the buffer of `org-linear-file', or of a file of a split mirror,
kills the list too, since its lines would no longer lead to any heading."
  (setq org-linear--list-buffer (current-buffer))
  (org-linear--apply-faces)
  (org-linear-my-issues-mode 1)
  (dolist (buffer (if (org-linear--split-p)
                     (org-linear--mirror-buffers)
                   (list (org-linear--buffer))))
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook #'org-linear--kill-list nil t))))

(defun org-linear--apply-faces ()
  "Give each stretch of the agenda with an `org-linear-face' property that face."
  (let ((inhibit-read-only t)
        (pos (point-min)))
    (while (setq pos (text-property-not-all pos (point-max) 'org-linear-face nil))
      (let ((end (next-single-property-change pos 'org-linear-face nil (point-max))))
        (add-face-text-property pos end (get-text-property pos 'org-linear-face))
        (setq pos end)))))

(defun org-linear--kill-list ()
  "Kill the list of your issues, if it is open."
  (when (buffer-live-p org-linear--list-buffer)
    (kill-buffer org-linear--list-buffer)))

(defun org-linear-my-issues-todo (&optional arg)
  "Change the status of the issue at point, in the file or the list of your issues.
In the list, rebuild it afterwards; point stays on the same line, which
is now the next issue of the section.  ARG is as in `org-agenda-todo' or
`org-todo'."
  (interactive "P")
  (if (derived-mode-p 'org-agenda-mode)
      (progn
        (org-agenda-todo arg)
        (org-agenda-redo t))
    (org-todo arg)))

(defun org-linear--refresh-list-after-sync ()
  "Rebuild the list if this sync was to refresh it and brought changes."
  (when org-linear--refresh-list
    (when (and (> (+ (plist-get org-linear--stats :pulled)
                     (plist-get org-linear--stats :created))
                  0)
               (buffer-live-p org-linear--list-buffer))
      (org-linear--rebuild-list))
    (unless (or org-linear--pending org-linear--rerun)
      (setq org-linear--refresh-list nil))))

(defun org-linear--rebuild-list ()
  "Rebuild the list, keeping point on the issue it was on.
The list may have shifted under you, and a key pressed next must not act
on another issue."
  (let ((rebuild (lambda ()
                   ;; A copy, since rebuilding resets the list's own markers.
                   (let ((marker (when-let* ((here (org-get-at-bol 'org-hd-marker)))
                                   (copy-marker here))))
                     (org-agenda-redo t)
                     (org-linear--goto-list-issue marker)
                     (when marker (set-marker marker nil)))))
        (window (get-buffer-window org-linear--list-buffer)))
    ;; Point in a displayed buffer is its window's point.
    (if window
        (with-selected-window window (funcall rebuild))
      (with-current-buffer org-linear--list-buffer (funcall rebuild)))))

(defun org-linear--goto-list-issue (marker)
  "Move to the line of the list for the heading at MARKER, if there is one."
  (when marker
    (let ((found (save-excursion
                   (goto-char (point-min))
                   (let (pos)
                     (while (and (not pos) (not (eobp)))
                       (let ((here (org-get-at-bol 'org-hd-marker)))
                         (if (and here (equal here marker))
                             (setq pos (point))
                           (forward-line 1))))
                     pos))))
      (when found (goto-char found)))))

(defun org-linear--agenda-context ()
  "Return the project and due month and day of the issue at point, for the agenda."
  (let ((due (org-linear--planning-date "DEADLINE"))
        (project (save-excursion
                   (if (org-up-heading-safe) (org-get-heading t t t t) ""))))
    (concat (string-pad project org-linear--agenda-project-width)
            " "
            (string-pad (if due (org-linear--due-label due) "") 5))))

(defun org-linear--due-label (due)
  "Return the month and day of DUE, a YYYY-MM-DD date, marked with its urgency.
The mark is an `org-linear-face' property, since the agenda clears `face'
on the lines it builds; `org-linear--apply-faces' turns it into a face."
  (let ((days (- (org-time-string-to-absolute due) (org-today)))
        (label (substring due 5)))
    (cond ((<= days 0) (propertize label 'org-linear-face 'org-imminent-deadline))
          ((<= days org-deadline-warning-days)
           (propertize label 'org-linear-face 'org-upcoming-deadline))
          (t label))))

(defun org-linear--longest-project-name (buffer)
  "Return the length of the longest level-1 heading in BUFFER."
  (with-current-buffer buffer
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((longest 0))
       (while (re-search-forward "^\\* " nil t)
         (setq longest (max longest (length (org-get-heading t t t t)))))
       longest))))

;;;###autoload
(defun org-linear-browse ()
  "Open the Linear issue at point, in the file or the list of your issues."
  (interactive)
  (if-let* ((url (org-linear--url-at-point)))
      (browse-url url)
    (user-error "No Linear issue at point")))

(defun org-linear--url-at-point ()
  "Return the Linear URL of the issue at point, in the file or an agenda, or nil."
  (cond ((derived-mode-p 'org-agenda-mode)
         (when-let* ((marker (org-get-at-bol 'org-hd-marker)))
           (org-entry-get marker "LINEAR_URL")))
        ((derived-mode-p 'org-mode)
         (org-entry-get nil "LINEAR_URL"))))

;;;###autoload
(defun org-linear-comment ()
  "Add a note to the issue at point, in the file or the list of your issues.
Finish the note as usual; the next sync posts it as a comment.  Under
`org-linear-auto-sync-mode', saving the file starts that sync."
  (interactive)
  (if (derived-mode-p 'org-agenda-mode)
      (org-agenda-add-note)
    (org-add-note)))

;;;###autoload
(defun org-linear-set-project (&optional arg)
  "Move the issue at point to a project you choose, and save the file.
This works in the file and in the list of your issues.  Only projects are
offered, so the issue cannot land under another issue, where the sync would
not see it.  `org-linear-file-mode' and `org-linear-my-issues-mode' put this
command in the place of `org-refile' and `org-agenda-refile'; with a prefix
argument ARG, it calls those instead."
  (interactive "P")
  (if arg
      (call-interactively (if (derived-mode-p 'org-agenda-mode)
                              #'org-agenda-refile
                            #'org-refile))
    (let* ((marker (org-linear--split-marker (org-linear--issue-at-point)))
           (choice (org-linear--read-project marker)))
      (org-linear--move-and-save marker (cdr choice))
      (when (derived-mode-p 'org-agenda-mode)
        (org-agenda-redo t)
        (org-linear--goto-list-issue marker))
      (message "Moved to %s" (car choice)))))

(defun org-linear--split-marker (marker)
  "Return MARKER, or in a split mirror its heading's marker in the whole mirror.
A heading moves from one file to another only in the buffer built from
the files, `org-linear--buffer'."
  (if (or (not (org-linear--split-p))
          (with-current-buffer (marker-buffer marker) (org-linear--composite-p)))
      marker
    (let ((id (or (org-entry-get marker "LINEAR_UUID")
                  (user-error "Sync this issue first"))))
      (with-current-buffer (org-linear--buffer)
        (org-with-wide-buffer
         (goto-char (point-min))
         (if (re-search-forward (concat "^[ \t]*:LINEAR_UUID:[ \t]+" (regexp-quote id) "[ \t]*$")
                                nil t)
             (org-linear--marker)
           (user-error "Save the file and sync first")))))))

(defun org-linear--issue-at-point ()
  "Return a marker at the issue at point, in the file or an agenda.
Signal an error if point is on no issue of `org-linear-file'."
  (or (cond ((derived-mode-p 'org-agenda-mode)
             (when-let* ((marker (org-get-at-bol 'org-hd-marker)))
               (org-with-point-at marker (org-linear--enclosing-issue))))
            ((derived-mode-p 'org-mode) (org-linear--enclosing-issue)))
      (user-error "No Linear issue at point")))

(defun org-linear--enclosing-issue ()
  "Return a marker at the issue that the text at point belongs to, or nil.
With a hierarchy, that is the nearest issue heading at or above point;
otherwise the level-2 heading above point, if it is an issue."
  (when (and (org-linear--file-p) (not (org-before-first-heading-p)))
    (save-excursion
      (org-back-to-heading t)
      (if (org-linear--mirror-hierarchy-p)
          (progn
            (while (and (not (org-linear--task-heading-p)) (org-up-heading-safe)))
            (when (org-linear--task-heading-p)
              (org-linear--marker)))
        (while (and (> (org-outline-level) 2) (org-up-heading-safe)))
        (when (and (= (org-outline-level) 2) (org-linear--issue-heading-p))
          (org-linear--marker))))))

(defun org-linear--issue-heading-p ()
  "Return non-nil if the level-2 heading at point is an issue.
It is if it has an ID, or if it has a keyword and its parent is a project."
  (or (org-entry-get nil "LINEAR_UUID")
      (and (org-get-todo-state)
           (save-excursion (org-up-heading-safe)
                           (org-entry-get nil "LINEAR_PROJECT")))))

(defun org-linear--read-project (marker)
  "Ask for a project for the issue at MARKER and return it as (NAME . ID).
ID is nil for no project."
  (let ((choices (org-linear--project-choices marker)))
    (or (assoc (completing-read "Move to project: " choices nil t) choices)
        (user-error "No project chosen"))))

(defun org-linear--project-choices (marker)
  "Return (NAME . ID) for each project the issue at MARKER can move to.
These are the projects with a heading in the file, the others known from
the last sync and no project, whose ID is nil.  Its own project is left out."
  (with-current-buffer (marker-buffer marker)
    (org-with-wide-buffer
     (let ((headings (plist-get (org-linear--index) :projects))
           (current (org-with-point-at marker
                      (if (org-linear--mirror-hierarchy-p)
                          (plist-get (org-linear--tree-relations) :project)
                        (org-linear--heading-project))))
           choices)
       (maphash (lambda (id heading)
                  (unless (equal id "none")
                    (push (cons (substring-no-properties
                                 (org-with-point-at heading (org-get-heading t t t t)))
                                id)
                          choices)))
                headings)
       (dolist (project (org-linear--projects))
         (unless (gethash (alist-get 'id project) headings)
           (push (cons (alist-get 'title project) (alist-get 'id project)) choices)))
       (seq-remove (lambda (choice) (equal (cdr choice) current))
                   (nreverse (cons (list "No project") choices)))))))

(defun org-linear--move-and-save (marker project)
  "Move the issue at MARKER to PROJECT, an ID or nil, and save its file.
With a hierarchy, it leaves its milestone, which belongs to its old
project, and keeps its parent: under it, if the parent is in PROJECT
and no milestone, or else in LINEAR_PARENT."
  (with-current-buffer (marker-buffer marker)
    (org-with-wide-buffer
     (let ((index (org-linear--index)))
       (if (org-linear--mirror-hierarchy-p)
           (let ((org-linear--apply-index index)
                 (org-linear--placements (make-hash-table :test #'eq))
                 (org-linear--removals nil))
             (org-linear--want marker :project project)
             (org-linear--want marker :milestone nil)
             (org-linear--place-all index (org-linear--projects)))
         (org-linear--move-to-project marker project (org-linear--projects) index))))
    (org-linear--save-and-sync)))

;;;###autoload
(defun org-linear-show-log ()
  "Show the sync log."
  (interactive)
  (org-linear--with-profile org-linear--buffer-profile
    (pop-to-buffer (get-buffer-create org-linear--log-buffer))))

;;;###autoload
(defun org-linear-visit ()
  "Visit `org-linear-file', or a file of the split mirror that you choose."
  (interactive)
  (find-file
   (if (org-linear--split-p)
       (let* ((files (org-linear--split-files))
              (names (mapcar #'file-name-base files)))
         (unless files
           (user-error "The mirror has no files yet; sync first"))
         (nth (seq-position names (completing-read "Visit project file: " names nil t))
              files))
     (org-linear--ensure-file))))

(defconst org-linear--unsent-refusal "holds edits or notes not yet in Linear; sync first"
  "Why an issue with unsent changes is not archived.")

;;;###autoload
(defun org-linear-archive ()
  "Move the closed issue at point to `org-linear-archive-file'.
The sync then leaves it out of the file unless it is reopened.  On a
heading that is not an issue, archive it as `org-archive-subtree' does."
  (interactive)
  (if-let* ((id (and org-linear-archive-file (org-linear--file-p)
                     (not (org-linear--composite-p))
                     (org-entry-get nil "LINEAR_UUID"))))
      (let ((marker (org-linear--marker)))
        (org-linear--check-can-archive)
        (when-let* ((reason (org-linear--archive-refusal id marker)))
          (user-error "Not archived: %s %s" (org-entry-get nil "LINEAR_ID") reason))
        (org-linear--archive-issues (list (cons id marker))))
    (call-interactively #'org-archive-subtree)))

;;;###autoload
(defun org-linear-archive-closed ()
  "Move every closed issue in `org-linear-file' to `org-linear-archive-file'.
The sync then leaves them out of the file unless they are reopened.
Issues whose headings hold edits or notes not yet in Linear stay."
  (interactive)
  (with-current-buffer (org-linear--buffer)
    (org-linear--check-can-archive)
    (let (closed (unsent 0))
      (maphash (lambda (id marker)
                 (pcase (org-linear--archive-refusal id marker)
                   ('nil (push (cons id marker) closed))
                   ((pred (equal org-linear--unsent-refusal)) (cl-incf unsent))))
               (org-with-wide-buffer (save-excursion (plist-get (org-linear--index) :tasks))))
      (org-linear--archive-issues (sort closed (lambda (a b) (< (cdr a) (cdr b)))))
      (message "Archived %d closed issues to %s%s" (length closed)
               (if (org-linear--split-p)
                   "their projects' archives"
                 (abbreviate-file-name (org-linear--archive-file-name)))
               (if (> unsent 0)
                   (format "; %d with edits not yet in Linear stayed" unsent)
                 "")))))

(defun org-linear--check-can-archive ()
  "Signal an error unless issues can be archived now."
  (unless org-linear-archive-file
    (user-error "Set `org-linear-archive-file' to archive issues"))
  (when org-linear--busy
    (user-error "A Linear sync is running; archive when it ends")))

(defun org-linear--archive-refusal (id marker)
  "Return why the issue ID at MARKER cannot be archived now, or nil."
  (org-linear--load-state)
  (let ((base (gethash id (org-linear--state-tasks))))
    (cond
     ((null base) "has not been synced yet")
     ((not (member (org-with-point-at marker (org-get-todo-state)) org-done-keywords))
      "is open, so the sync would bring it back")
     ((org-linear--holds-sub-issues-p marker)
      "holds sub-issues; archive or move them first")
     ((not (org-linear--unchanged-p marker base)) org-linear--unsent-refusal))))

(defun org-linear--holds-sub-issues-p (marker)
  "Return non-nil if an issue heading lies under the heading at MARKER."
  (org-with-point-at marker
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          found)
      (end-of-line)
      (while (and (not found) (re-search-forward org-outline-regexp-bol end t))
        (setq found (org-entry-get nil "LINEAR_UUID"))
        (end-of-line))
      (and found t))))

(defun org-linear--archive-issues (issues)
  "Archive ISSUES, a list of (ID . MARKER), and save what changed.
The file is saved only if it had no unsaved edits before."
  (when issues
    (let ((org-linear--archive (list t))
          (clean (not (buffer-modified-p))))
      (dolist (issue issues)
        (unless (org-linear--archive-buffer (cdr issue))
          (user-error "Not archived: %s has unsaved edits or changed on disk"
                      (abbreviate-file-name (org-linear--archive-file-name (cdr issue))))))
      (let ((mark-active nil)
            (org-loop-over-headlines-in-active-region nil))
        (dolist (issue issues)
          (org-linear--archive-heading (car issue) (cdr issue))))
      (org-linear--save-archives)
      (org-linear--save-state)
      (when clean
        (org-linear--save (current-buffer))))))

;;;; Menu

;;;###autoload (autoload 'org-linear-menu "org-linear" nil t)
(transient-define-prefix org-linear-menu ()
  "Visit the mirrored file and its issues, and control the sync."
  [["Issues"
    ("m" "My issues" org-linear-my-issues)
    ("v" "Visit" org-linear-visit)
    ("b" "Browse" org-linear-browse)
    ("t" "Todo" org-linear-my-issues-todo)
    ("c" "Comment" org-linear-comment)
    ("p" "Project" org-linear-set-project)
    ("x" "Archive" org-linear-archive)
    ("X" "Archive closed" org-linear-archive-closed)]
   ["Sync"
    ("s" "Sync" org-linear-sync)
    ("a" org-linear-auto-sync-mode
     :description org-linear--auto-sync-description
     :transient t)
    ("l" "Show log" org-linear-show-log)
    ("e" "End stalled sync" org-linear-end-stalled-sync)]
   ["Projects"
    ("n" "New project" org-linear-project-create)
    ("r" "Roadmap" org-linear-roadmap)
    ("w" "Where it fits" org-linear-project-context)]])

(defun org-linear--auto-sync-description ()
  "Return the menu's label for `org-linear-auto-sync-mode', with its state."
  (format "Auto-sync (%s)" (if org-linear-auto-sync-mode "on" "off")))

;;;; Modes

;;;###autoload
(define-minor-mode org-linear-auto-sync-mode
  "Sync `org-linear-file' on save, on visit and every few minutes."
  :global t
  :group 'org-linear
  (dolist (entry org-linear--timers)
    (cancel-timer (cdr entry)))
  (setq org-linear--timers nil)
  (remove-hook 'find-file-hook #'org-linear--maybe-enable-file-mode)
  (when org-linear-auto-sync-mode
    (add-hook 'find-file-hook #'org-linear--maybe-enable-file-mode)
    (dolist (name (org-linear--profile-names))
      (org-linear--with-profile name
        (push (cons name (run-with-timer 60 org-linear-pull-interval
                                         (org-linear--bound #'org-linear--scheduled-sync)))
              org-linear--timers)
        (dolist (buffer (org-linear--mirror-buffers))
          (with-current-buffer buffer
            (setq org-linear--buffer-profile name)
            (org-linear-file-mode 1)))))))

(defvar org-linear-file-mode-map (make-sparse-keymap)
  "Keymap of `org-linear-file-mode'.")

;; Set on every load, as the keys of `org-linear-my-issues-mode-map' are.
(define-key org-linear-file-mode-map [remap org-archive-subtree] #'org-linear-archive)
(define-key org-linear-file-mode-map [remap org-refile] #'org-linear-set-project)

(define-minor-mode org-linear-file-mode
  "Send the file's changes to Linear whenever it is saved.
Archiving an issue moves it to `org-linear-archive-file' and keeps it
out of the file while it stays closed.  Refiling an issue asks only for a
project, as `org-linear-set-project' does.

\\{org-linear-file-mode-map}"
  :lighter " Linear"
  :group 'org-linear
  (if org-linear-file-mode
      (add-hook 'after-save-hook #'org-linear--after-save nil t)
    (remove-hook 'after-save-hook #'org-linear--after-save t)))

(defun org-linear--maybe-enable-file-mode ()
  "Enable `org-linear-file-mode' in a mirrored file, and sync it."
  (dolist (name (org-linear--profile-names))
    (org-linear--with-profile name
      (when (org-linear--file-p)
        (setq org-linear--buffer-profile name)
        (org-linear-file-mode 1)
        (unless org-linear--busy
          (org-linear-sync))))))

(defun org-linear--after-save ()
  "Sync after the user saves the file."
  (org-linear--with-profile org-linear--buffer-profile
    (unless org-linear--saving
      (run-with-idle-timer 0.5 nil (org-linear--bound #'org-linear-sync)))))

(defun org-linear--scheduled-sync ()
  "Run `org-linear--timer-sync' as the timer of `org-linear-auto-sync-mode'.
A failure of the sync it starts runs `org-linear-failure-functions'."
  (let ((org-linear--scheduled t))
    (org-linear--timer-sync)))

(defun org-linear--timer-sync ()
  "Sync unless the file has unsaved edits, which a save will send.
In the in-place layout, a background sync never makes the first import,
which reads every file and creates many issues: start that one yourself
with `org-linear-sync'."
  (let ((buffers (and (not (eq org-linear-layout 'in-place))
                      (org-linear--mirror-buffers))))
    (cond
     ((seq-some #'buffer-modified-p buffers))
     ((org-linear--first-import-pending-p)
      (org-linear--log "Not synced in the background: start the first in-place import with M-x org-linear-sync"))
     (t (org-linear-sync)))))

(defun org-linear--first-import-pending-p ()
  "Return non-nil if this in-place profile has never completed a sync."
  (and (eq org-linear-layout 'in-place)
       (progn (org-linear--load-state)
              (null (plist-get org-linear--state :since)))))

(defun org-linear--file-p ()
  "Return non-nil if the current buffer visits `org-linear-file'.
In a split mirror, that is one of its files, or the buffer built from
them.  An in-place profile has no such file, even when it inherits the
option."
  (and (not (eq org-linear-layout 'in-place))
       (if (org-linear--split-p)
           (or (org-linear--composite-p)
               (org-linear--split-file-p buffer-file-name))
         (and buffer-file-name
              (string= (file-name-nondirectory buffer-file-name)
                       (file-name-nondirectory org-linear-file))
              (file-equal-p buffer-file-name org-linear-file)))))

;;;; Agenda

(defun org-linear-agenda-skip ()
  "Skip issues assigned to others, for `org-agenda-skip-function-global'.
Issues with no assignee, issues assigned to you and issues with a tag in
`org-linear-agenda-keep-tags' stay."
  (when (and org-linear-hide-others-in-agenda (org-linear--file-p))
    (org-linear--load-state)
    (let* ((users (plist-get org-linear--state :user-tags))
           (tags (org-get-tags nil t))
           (people (seq-filter (lambda (tag) (member tag users)) tags)))
      (when (and people
                 (not (member (plist-get org-linear--state :me-tag) people))
                 (not (seq-intersection tags org-linear-agenda-keep-tags)))
        (save-excursion (or (outline-next-heading) (point-max)))))))

;;;; Fetching from Linear

(defconst org-linear--issue-fields
  "id identifier url title description priority dueDate updatedAt completedAt
canceledAt trashed state { id name type } team { id } assignee { id name }
project { id } labels(first: 50) { nodes { id name } }
comments(first: 100) { nodes { id body createdAt parent { id } user { id name } } }"
  "The issue fields the sync reads.")

(defconst org-linear--relation-fields "parent { id } projectMilestone { id }"
  "The issue fields the in-place layout reads when it syncs a hierarchy.")

(defun org-linear--issue-query-fields ()
  "Return the issue fields the sync reads in the profile in effect."
  (if (or (and (eq org-linear-layout 'in-place)
               (or org-linear-project-keywords org-linear-milestone-keywords))
          (org-linear--mirror-hierarchy-p))
      (concat org-linear--issue-fields "\n" org-linear--relation-fields)
    org-linear--issue-fields))

(defun org-linear--mirror-hierarchy-p ()
  "Return non-nil if the mirror layout shows milestones and sub-issues.
It does when `org-linear-milestone-keywords' is set."
  (and (not (eq org-linear-layout 'in-place)) org-linear-milestone-keywords t))

(defun org-linear--fetch (buffer callback)
  "Fetch the teams' metadata and issues, then call CALLBACK with them.
Issues whose headings are in BUFFER but which fall outside the fetched
set are fetched too, so that their edits still sync."
  (org-linear--fetch-meta
   (lambda ()
     (org-linear--fetch-project-fields
      nil
      (lambda ()
        (org-linear--fetch-milestones
         nil nil
         (lambda ()
           (org-linear--fetch-issues
            (org-linear--scope-filter) nil nil
            (lambda (issues)
              (org-linear--fetch-missing
               buffer issues
               (lambda (all)
                 (funcall callback (org-linear--normalize all)))))))))))))

(defconst org-linear--label-fields "id name team { id }"
  "The fields of a label that the metadata holds.")

(defconst org-linear--project-fields "id name url teams { nodes { id } }"
  "The fields of a project that the metadata holds.")

(defun org-linear--fetch-meta (callback)
  "Fetch the teams' metadata into `org-linear--meta', then call CALLBACK.
Every label and project is fetched, a page at a time and apart from the
rest: a workspace can hold more than a page of them, and a label missing
from the metadata would be created again, which Linear refuses (seen on
2026-11-27, with 325 labels and one page of 250).  Asked for in the
query of the rest, as they were, the pages make it too complex for
Linear."
  (org-linear--graphql
   "query OrgLinearMeta($keys: [String!]) {
  viewer { id name }
  teams(filter: { key: { in: $keys } }) { nodes { id key name
    states { nodes { id name type position } }
    members { nodes { id name } } } } }"
   `((keys . ,(vconcat org-linear-teams)))
   (lambda (meta)
     (org-linear--fetch-all
      "OrgLinearLabels" 'issueLabels org-linear--label-fields
      (lambda (labels)
        (org-linear--fetch-all
         "OrgLinearProjects" 'projects org-linear--project-fields
         (lambda (projects)
           (setq org-linear--meta
                 (org-linear--parse-meta
                  `((issueLabels . ((nodes . ,labels)))
                    (projects . ((nodes . ,projects)))
                    ,@meta)))
           (funcall callback))))))))

(defconst org-linear--page-size 100
  "How many nodes `org-linear--fetch-all' asks Linear for at a time.")

(defun org-linear--fetch-all (operation field fields callback &optional errback after acc)
  "Fetch every node of the connection FIELD, then call CALLBACK with them.
OPERATION names the query; FIELD is a symbol, a top-level connection of
Linear's schema such as `issueLabels'; FIELDS are the fields of its
nodes.  The nodes come a page at a time, from cursor AFTER, onto ACC.
ERRBACK is as in `org-linear--graphql'."
  (org-linear--graphql
   (format "query %s($after: String) {
  %s(first: %d, after: $after) { pageInfo { hasNextPage endCursor } nodes { %s } } }"
           operation field org-linear--page-size fields)
   `((after . ,(or after :null)))
   (lambda (data)
     (let* ((page (alist-get field data))
            (info (alist-get 'pageInfo page))
            (acc (append acc (alist-get 'nodes page))))
       (if (eq (alist-get 'hasNextPage info) t)
           (org-linear--fetch-all operation field fields callback errback
                                  (alist-get 'endCursor info) acc)
         (funcall callback acc))))
   errback))

(defun org-linear--fetch-project-fields (after callback)
  "Add their summary, target date and last edit to the projects in the metadata.
The projects are those `org-linear--meta' holds.  Fetch the fields from
cursor AFTER, a page at a time, then call CALLBACK.  The
metadata query cannot hold these fields: with them, Linear refuses it as
too complex (seen on 2026-11-22).  Only the mirror layout fetches them;
otherwise CALLBACK is called at once."
  (if (eq org-linear-layout 'in-place)
      (funcall callback)
    (org-linear--graphql
     "query OrgLinearProjectFields($keys: [String!], $after: String) {
  projects(first: 50, after: $after,
    filter: { accessibleTeams: { some: { key: { in: $keys } } } }) {
    pageInfo { hasNextPage endCursor } nodes { id description targetDate updatedAt } } }"
     `((keys . ,(vconcat org-linear-teams)) (after . ,(or after :null)))
     (lambda (data)
       (let* ((page (alist-get 'projects data))
              (info (alist-get 'pageInfo page)))
         (dolist (node (alist-get 'nodes page))
           (when-let* ((project (seq-find (lambda (project)
                                            (equal (alist-get 'id project) (alist-get 'id node)))
                                          (plist-get org-linear--meta :projects))))
             (nconc project (assq-delete-all 'id (copy-alist node)))))
         (if (eq (alist-get 'hasNextPage info) t)
             (org-linear--fetch-project-fields (alist-get 'endCursor info) callback)
           (funcall callback)))))))

(defun org-linear--fetch-milestones (after acc callback)
  "Fetch the milestones of the teams' projects from cursor AFTER onto ACC.
Record them in `org-linear--meta' as :milestones, then call CALLBACK.
Only the mirror layout with a hierarchy fetches them; otherwise CALLBACK
is called at once."
  (if (not (org-linear--mirror-hierarchy-p))
      (funcall callback)
    (require 'org-linear-in-place)
    (org-linear--graphql
     (format "query OrgLinearMilestones($keys: [String!], $after: String) {
  projectMilestones(first: 100, after: $after,
    filter: { project: { accessibleTeams: { some: { key: { in: $keys } } } } }) {
    pageInfo { hasNextPage endCursor } nodes { %s } } }"
             (alist-get 'milestone org-linear-in-place--object-fields))
     `((keys . ,(vconcat org-linear-teams)) (after . ,(or after :null)))
     (lambda (data)
       (let* ((page (alist-get 'projectMilestones data))
              (acc (append acc (mapcar (lambda (node) (org-linear-in-place--object 'milestone node))
                                       (alist-get 'nodes page))))
              (info (alist-get 'pageInfo page)))
         (if (eq (alist-get 'hasNextPage info) t)
             (org-linear--fetch-milestones (alist-get 'endCursor info) acc callback)
           (let ((ids (make-hash-table :test #'equal)))
             (dolist (milestone acc) (puthash (plist-get milestone :id) t ids))
             (setq org-linear--meta (plist-put (plist-put org-linear--meta :milestones acc)
                                               :milestone-ids ids)))
           (funcall callback)))))))

(defun org-linear--scope-filter ()
  "Return the issue filter for the teams' open and recently closed issues."
  (let ((cutoff (format-time-string
                 "%FT%TZ" (time-subtract nil (days-to-time org-linear-closed-retention-days)) t)))
    `((team . ((key . ((in . ,(vconcat org-linear-teams))))))
      (or . [((state . ((type . ((nin . ["completed" "canceled" "duplicate"]))))))
             ((completedAt . ((gt . ,cutoff))))
             ((canceledAt . ((gt . ,cutoff))))]))))

(defun org-linear--fetch-issues (filter after acc callback)
  "Fetch the issues matching FILTER from cursor AFTER onto ACC, then CALLBACK."
  (org-linear--graphql
   (format "query OrgLinearIssues($filter: IssueFilter, $after: String) {
  issues(first: 25, after: $after, filter: $filter, includeArchived: true) {
    pageInfo { hasNextPage endCursor } nodes { %s } } }"
           (org-linear--issue-query-fields))
   `((filter . ,filter) (after . ,(or after :null)))
   (lambda (data)
     (let* ((page (alist-get 'issues data))
            (acc (append acc (alist-get 'nodes page)))
            (info (alist-get 'pageInfo page)))
       (if (eq (alist-get 'hasNextPage info) t)
           (org-linear--fetch-issues filter (alist-get 'endCursor info) acc callback)
         (funcall callback acc))))))

(defun org-linear--fetch-missing (buffer issues callback)
  "Add to ISSUES those with headings in BUFFER but missing; then CALLBACK."
  (let* ((have (make-hash-table :test #'equal))
         (missing nil))
    (dolist (issue issues) (puthash (alist-get 'id issue) t have))
    (maphash (lambda (id _) (unless (gethash id have) (push id missing)))
             (org-linear--uuids-in buffer))
    (if (null missing)
        (funcall callback issues)
      (org-linear--fetch-issues
       `((id . ((in . ,(vconcat missing))))) nil nil
       (lambda (more) (funcall callback (append issues more)))))))

(defun org-linear--parse-meta (data)
  "Return the sync's metadata, a plist, from the OrgLinearMeta DATA."
  (let* ((teams (alist-get 'nodes (alist-get 'teams data)))
         (team-ids (mapcar (lambda (team) (alist-get 'id team)) teams))
         (names (make-hash-table :test #'equal)))
    (dolist (team teams)
      (dolist (user (alist-get 'nodes (alist-get 'members team)))
        (puthash (alist-get 'id user) (alist-get 'name user) names)))
    (list :viewer (alist-get 'id (alist-get 'viewer data))
          :teams teams
          :users (org-linear--user-tags names)
          :labels (seq-filter
                   (lambda (label)
                     (let ((team (alist-get 'id (alist-get 'team label))))
                       (or (null team) (member team team-ids))))
                   (alist-get 'nodes (alist-get 'issueLabels data)))
          :projects (seq-filter
                     (lambda (project)
                       (seq-some (lambda (team) (member (alist-get 'id team) team-ids))
                                 (alist-get 'nodes (alist-get 'teams project))))
                     (alist-get 'nodes (alist-get 'projects data))))))

(defun org-linear--normalize (issues)
  "Return the fetched ISSUES as the sync's data: tasks, comments and projects."
  (let (tasks comments)
    (dolist (issue issues)
      (push (org-linear--task issue) tasks)
      (dolist (comment (alist-get 'nodes (alist-get 'comments issue)))
        (push `((id . ,(alist-get 'id comment))
                (issue_id . ,(alist-get 'id issue))
                (parent_id . ,(alist-get 'id (alist-get 'parent comment)))
                (created_at . ,(alist-get 'createdAt comment))
                (author . ,(or (alist-get 'name (alist-get 'user comment)) "Linear"))
                (body . ,(or (alist-get 'body comment) "")))
              comments)))
    (org-linear--remember-tags)
    `((tasks . ,(nreverse tasks))
      (comments . ,(nreverse comments))
      (projects . ,(org-linear--projects))
      (milestones . ,(plist-get org-linear--meta :milestones)))))

(defun org-linear--projects ()
  "Return the teams' projects from the last sync, as the sync's data holds them."
  (mapcar (lambda (project)
            `((id . ,(alist-get 'id project))
              (title . ,(alist-get 'name project))
              (url . ,(alist-get 'url project))
              (outcome . ,(org-linear--outcome-value (alist-get 'description project)))
              (deadline . ,(alist-get 'targetDate project))
              (edited . ,(alist-get 'updatedAt project))))
          (plist-get org-linear--meta :projects)))

(defun org-linear--task (issue)
  "Return ISSUE in the shape the merge uses."
  (let* ((state (alist-get 'state issue))
         (type (alist-get 'type state))
         (closed-at (or (alist-get 'completedAt issue) (alist-get 'canceledAt issue))))
    `((id . ,(alist-get 'id issue))
      (identifier . ,(alist-get 'identifier issue))
      (url . ,(alist-get 'url issue))
      (title . ,(alist-get 'title issue))
      (status . ,(alist-get 'name state))
      (state_type . ,type)
      (team_id . ,(alist-get 'id (alist-get 'team issue)))
      (closed . ,(if (member type '("completed" "canceled" "duplicate")) t :false))
      (completed . ,(and closed-at (format-time-string "%F" (date-to-time closed-at))))
      (closed_at . ,closed-at)
      (assignee_id . ,(alist-get 'id (alist-get 'assignee issue)))
      (assignee_name . ,(alist-get 'name (alist-get 'assignee issue)))
      (label_ids . ,(mapcar (lambda (label) (alist-get 'id label))
                            (alist-get 'nodes (alist-get 'labels issue))))
      (priority . ,(alist-get 'priority issue))
      (due . ,(alist-get 'dueDate issue))
      (project_id . ,(alist-get 'id (alist-get 'project issue)))
      (parent_id . ,(alist-get 'id (alist-get 'parent issue)))
      (milestone_id . ,(alist-get 'id (alist-get 'projectMilestone issue)))
      (description . ,(or (alist-get 'description issue) ""))
      (trashed . ,(if (eq (alist-get 'trashed issue) t) t :false))
      (last_edited_time . ,(alist-get 'updatedAt issue)))))

(defun org-linear--remember-tags ()
  "Record the tags of people and labels, and yours, for the agenda."
  (let (users)
    (maphash (lambda (_ tag) (push tag users)) (plist-get org-linear--meta :users))
    (plist-put org-linear--state :user-tags users)
    (plist-put org-linear--state :label-tags (mapcar #'org-linear--label-tag
                                                     (plist-get org-linear--meta :labels)))
    (plist-put org-linear--state :me-tag
               (gethash (plist-get org-linear--meta :viewer)
                        (plist-get org-linear--meta :users)))))

;;;; Tags, states and priorities

(defun org-linear--user-tags (names)
  "Return a hash table from user ID to tag, for NAMES, from user ID to name.
Users who would share a tag of `org-linear--user-tag' get their full names
instead, unless `org-linear-user-tags' gives them that tag, so that a tag
stands for one person."
  (let ((counts (make-hash-table :test #'equal))
        (tags (make-hash-table :test #'equal)))
    (maphash (lambda (_ name) (cl-incf (gethash (org-linear--user-tag name) counts 0)))
             names)
    (maphash (lambda (id name)
               (let ((tag (org-linear--user-tag name)))
                 (puthash id (if (and (> (gethash tag counts) 1)
                                      (not (assoc name org-linear-user-tags)))
                                 (org-linear--sanitize-tag (downcase (or name "someone")))
                               tag)
                          tags)))
             names)
    tags))

(defun org-linear--user-tag (name)
  "Return the tag for the Linear user NAME."
  (or (cdr (assoc name org-linear-user-tags))
      (org-linear--sanitize-tag (downcase (car (split-string (or name "someone")))))))

(defun org-linear--label-tag (label)
  "Return the tag for LABEL, an alist with its name."
  (org-linear--sanitize-tag (alist-get 'name label)))

(defun org-linear--sanitize-tag (text)
  "Return TEXT with every character Org forbids in tags replaced by \"_\"."
  (replace-regexp-in-string "[^[:alnum:]_@#%]+" "_" text))

(defun org-linear--managed-tags ()
  "Return every tag that stands for a person or a label.
The in-place layout leaves assignees alone, so there only labels count,
and file labels, which stand for no tag of the heading, do not."
  (if (eq org-linear-layout 'in-place)
      (seq-remove #'org-linear--file-label-tag-p (plist-get org-linear--state :label-tags))
    (append (plist-get org-linear--state :user-tags)
            (plist-get org-linear--state :label-tags))))

(defun org-linear--remote-tags (task)
  "Return TASK's assignee and label tags, sorted."
  (let ((users (plist-get org-linear--meta :users)))
    (sort (delete-dups
           (delq nil (cons (unless (eq org-linear-layout 'in-place)
                             (gethash (alist-get 'assignee_id task) users))
                           (mapcar (lambda (id)
                                     (when-let* ((label (org-linear--label-by-id id)))
                                       (org-linear--label-tag label)))
                                   (alist-get 'label_ids task)))))
          #'string<)))

(defun org-linear--label-by-id (id)
  "Return the label with ID, or nil."
  (seq-find (lambda (label) (equal (alist-get 'id label) id))
            (plist-get org-linear--meta :labels)))

(defun org-linear--foreign-assignee (task)
  "Return the name of TASK's assignee if they are not a member of the teams."
  (when (and (alist-get 'assignee_id task)
             (not (gethash (alist-get 'assignee_id task) (plist-get org-linear--meta :users))))
    (or (alist-get 'assignee_name task) "someone outside the teams")))

(defun org-linear--state-keyword (name type)
  "Return the TODO keyword for the workflow state NAME of TYPE."
  (or (cdr (assoc name org-linear-state-keywords))
      (cdr (assoc type org-linear-type-keywords))
      "TODO"))

(defun org-linear--keyword-state (keyword team-id &optional done)
  "Return the state of team TEAM-ID that KEYWORD is sent as, or nil.
In the in-place layout a keyword that no state stands for is sent as the
team's first unstarted state, or as its first completed one if DONE is
non-nil.  Whether KEYWORD is a done keyword depends on the file of its
heading, so the caller says: this runs when edits are sent too, in
whatever buffer is current then."
  (let* ((team (seq-find (lambda (team) (equal (alist-get 'id team) team-id))
                         (plist-get org-linear--meta :teams)))
         (states (sort (copy-sequence (alist-get 'nodes (alist-get 'states team)))
                       (lambda (a b)
                         (let ((ta (cl-position (alist-get 'type a) org-linear--type-order :test #'equal))
                               (tb (cl-position (alist-get 'type b) org-linear--type-order :test #'equal)))
                           (if (eql ta tb)
                               (< (alist-get 'position a) (alist-get 'position b))
                             (< (or ta 99) (or tb 99)))))))
         (named (cdr (assoc keyword org-linear-keyword-states))))
    (or (if named
            (seq-find (lambda (state) (equal (alist-get 'name state) named)) states)
          (seq-find (lambda (state)
                      (equal (org-linear--state-keyword (alist-get 'name state)
                                                        (alist-get 'type state))
                             keyword))
                    states))
        (and (eq org-linear-layout 'in-place)
             (org-linear--fallback-state done states)))))

(defun org-linear--fallback-state (done states)
  "Return the first of STATES of the type a keyword with no state falls in.
That is a completed state if DONE is non-nil, an unstarted one otherwise."
  (let ((type (if done "completed" "unstarted")))
    (seq-find (lambda (state) (equal (alist-get 'type state) type)) states)))

(defun org-linear--cookie-priority (cookie)
  "Return the Linear priority for the Org priority COOKIE, 0 for none."
  (if (null cookie)
      0
    (or (car (rassoc cookie org-linear-priorities))
        (let ((sorted (sort (copy-sequence org-linear-priorities)
                            (lambda (a b) (string< (cdr a) (cdr b))))))
          (car (or (car (last (seq-filter (lambda (p) (not (string< cookie (cdr p)))) sorted)))
                   (car sorted)))))))

;;;; Sync: fetch done, convert

(defun org-linear--on-fetch (buffer data)
  "Convert the descriptions and comments in DATA that changed, for BUFFER."
  (let ((items (org-linear--conversion-items data (org-linear--uuids-in buffer))))
    (org-linear--md-to-org
     items
     (lambda (converted)
       (org-linear--on-converted buffer data converted)))))

(defun org-linear--uuids-in (buffer)
  "Return a hash table of the Linear issue IDs of the headings in BUFFER."
  (let ((uuids (make-hash-table :test #'equal)))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (goto-char (point-min))
       (while (re-search-forward "^[ \t]*:LINEAR_UUID:[ \t]+\\(\\S-+\\)" nil t)
         (puthash (match-string-no-properties 1) t uuids))))
    uuids))

(defun org-linear--conversion-items (data present)
  "Return (KEY . MARKDOWN) for the texts in DATA to convert.
KEY is (desc . ID) for a description that differs from the last sync's,
and (comment . ID) for a comment not seen before.  PRESENT holds the
issue IDs that have a heading; an issue without one is converted afresh,
comments included, since it will be inserted again."
  (let ((tasks (org-linear--state-tasks))
        items)
    (dolist (task (alist-get 'tasks data))
      (let* ((id (alist-get 'id task))
             (base (and (gethash id present) (gethash id tasks)))
             (md (alist-get 'description task))
             ;; With the option turned off, a stored body lacks the Start
             ;; line its description has, so it has to be converted afresh.
             (stale (and (not org-linear-start-date-label) (plist-get base :scheduled))))
        (when (and (or (gethash id present) (org-linear--in-scope-p task))
                   (or stale (not (equal md (plist-get base :desc-md)))))
          (push (cons (cons 'desc id) (cdr (org-linear--split-description md))) items))))
    (dolist (comment (alist-get 'comments data))
      (let ((issue (alist-get 'issue_id comment)))
        (unless (or (alist-get 'parent_id comment)
                    (and (gethash issue present)
                         (member (alist-get 'id comment)
                                 (plist-get (gethash issue tasks) :comment-ids))))
          (push (cons (cons 'comment (alist-get 'id comment))
                      (alist-get 'body comment))
                items))))
    (dolist (milestone (alist-get 'milestones data))
      (let ((base (gethash (plist-get milestone :id) (org-linear--state-objects))))
        (unless (and base (equal (plist-get milestone :md) (plist-get base :desc-md)))
          (push (cons (cons 'desc (plist-get milestone :id)) (plist-get milestone :md)) items))))
    (nreverse items)))

(defconst org-linear--pandoc-jobs 8
  "Pandoc processes run at once when converting a sync's texts.")

(defun org-linear--md-to-org (items callback)
  "Convert the Markdown of ITEMS to Org, then call CALLBACK.
ITEMS is a list of (KEY . MARKDOWN).  Each text gets its own pandoc run,
so one text's markup cannot leak into another's.  CALLBACK gets a hash
table from KEY to the Org text."
  (let ((result (make-hash-table :test #'equal))
        (queue (seq-remove (lambda (item) (string-blank-p (cdr item))) items))
        (running 0)
        (failed nil))
    (dolist (item items)
      (when (string-blank-p (cdr item))
        (puthash (car item) "" result)))
    (cl-labels
        ((launch ()
           (while (and queue (not failed) (< running org-linear--pandoc-jobs))
             (let ((item (pop queue)))
               (cl-incf running)
               (org-linear--run-process
                (list org-linear-pandoc-program "-f" "gfm" "-t" "org" "--wrap=none")
                (org-linear--flatten-md-headings
                 (org-linear--protocol-to-emacs-links (cdr item)))
                (lambda (code out err)
                  (cl-decf running)
                  (cond
                   (failed)
                   ((/= code 0)
                    (setq failed t)
                    (org-linear--fail "pandoc failed: %s" err))
                   (t
                    (puthash (car item) (org-linear--safe-org (string-trim out)) result)
                    (if (and (null queue) (= running 0))
                        (funcall callback result)
                      (launch))))))))))
      (if (null queue)
          (funcall callback result)
        (launch)))))

(defun org-linear--flatten-md-headings (markdown)
  "Turn Markdown headings in MARKDOWN into bold lines.
An Org heading inside an issue's body would split the issue."
  (replace-regexp-in-string "^#\\{1,6\\}[ \t]+\\(.*\\)$" "**\\1**" markdown))

(defun org-linear--safe-org (org)
  "Indent any line of ORG that Org would read as a heading."
  (replace-regexp-in-string "^\\(\\*+ \\)" " \\1" org))

(defun org-linear--org-to-md (org callback)
  "Convert ORG to Markdown, then call CALLBACK with it."
  (if (string-blank-p org)
      (funcall callback "")
    (org-linear--run-process
     (list org-linear-pandoc-program "-f" "org" "-t" "gfm" "--wrap=none")
     org
     (lambda (code out err)
       (if (/= code 0)
           (org-linear--fail "pandoc failed: %s" err)
         (funcall callback (org-linear--emacs-links-to-protocol
                            (org-linear--label-bare-links (string-trim out)))))))))

;;;; Emacs links in Linear

(defconst org-linear--protocol-prefix "org-protocol://org-linear-open?link="
  "What a link that opens an Org link in Emacs starts with, before that link.")

(defun org-linear--emacs-links-to-protocol (markdown)
  "Turn MARKDOWN's links of `org-linear-emacs-link-types' into org-protocol links.
A link is [TEXT](TYPE:PATH), as pandoc writes an Org link."
  (if (null org-linear-emacs-link-types)
      markdown
    (replace-regexp-in-string
     (concat "](<?\\(\\(?:" (regexp-opt org-linear-emacs-link-types) "\\):[^)> \t\n]+\\)>?)")
     (lambda (match)
       (let ((link (match-string 1 match)))
         (concat "](" org-linear--protocol-prefix
                 (save-match-data (url-hexify-string link)) ")")))
     markdown t t)))

(defun org-linear--protocol-to-emacs-links (markdown)
  "Turn MARKDOWN's org-protocol links back into the Org links they open.
The inverse of `org-linear--emacs-links-to-protocol', for a description
read from Linear, which may have put the target in angle brackets."
  (replace-regexp-in-string
   (concat "](<?" (regexp-quote org-linear--protocol-prefix) "\\([^)> \t\n]+\\)>?)")
   (lambda (match)
     (let ((link (match-string 1 match)))
       (concat "](" (save-match-data (url-unhex-string link)) ")")))
   markdown t t))

;;;###autoload
(defun org-linear-protocol-open (data)
  "Open the Org link DATA names, for an org-protocol link clicked in Linear.
DATA is a plist whose :link is the link, such as \"id:ABC\".  Only a
link of `org-linear-emacs-link-types' is opened."
  (let* ((link (or (plist-get data :link) ""))
         (type (and (string-match "\\`\\([^:]+\\):" link) (match-string 1 link))))
    (unless (member type org-linear-emacs-link-types)
      (user-error "org-linear opens no %s link from outside Emacs" (or type "such")))
    (org-link-open-from-string (format "[[%s]]" link))
    nil))

(with-eval-after-load 'org-protocol
  (defvar org-protocol-protocol-alist)
  (add-to-list 'org-protocol-protocol-alist
               '("org-linear-open" :protocol "org-linear-open"
                 :function org-linear-protocol-open)))

(defun org-linear--label-bare-links (markdown)
  "Turn MARKDOWN's autolinks, <URL>, into [URL](URL)."
  (replace-regexp-in-string "<\\(https?://[^<> \t\n]+\\)>" "[\\1](\\1)" markdown t))

;;;; Sync: merge and apply

(defun org-linear--on-converted (buffer data converted)
  "Merge DATA, with CONVERTED texts, into BUFFER, then send the edits.
The file is read in slices first, which change nothing; then Linear's
changes are applied at once, so that the file and the sync state never
disagree."
  (cond
   ((or (buffer-modified-p buffer)
        (and (org-linear--split-p) (org-linear--split-stale-p buffer)))
    (org-linear--log "Not applied: the file has unsaved edits; save it to sync")
    (org-linear--finish))
   ((not (verify-visited-file-modtime buffer))
    (org-linear--fail "the file changed on disk; revert its buffer, then sync"))
   (t
    (org-linear--read-in-slices
     buffer data converted
     (lambda (index quiet views)
       (org-linear--apply-and-send buffer data converted index quiet views))))))

(defun org-linear--apply-and-send (buffer data converted index quiet views)
  "Apply DATA, with CONVERTED texts, to BUFFER, save it, and send the edits.
INDEX, QUIET and VIEWS are what `org-linear--read-in-slices' read."
  (let ((org-linear--archive (list t))
        (org-linear--views views)
        ops)
    (with-current-buffer buffer
      (setq ops (org-linear--with-sync-edits
                 (lambda () (org-linear--apply data converted index quiet)))))
    ;; The archives first: a save cut short then leaves an issue in both
    ;; files rather than in neither.
    (org-linear--save-archives)
    (org-linear--save buffer)
    (org-linear--save-state)
    (org-linear--run-ops ops)))

(defun org-linear--read-in-slices (buffer data converted callback)
  "Read BUFFER for DATA in slices, then call CALLBACK with what was read.
CALLBACK gets the index of the file, a hash table of the IDs of the
issues that need no change on either side, and the views of the others'
headings, as `org-linear--views' holds them.  Reading changes nothing,
and between slices Emacs handles input, so that a sync never blocks it
for long.  If BUFFER changes meanwhile, nothing is applied: the log says
so and the next sync starts afresh.  CONVERTED maps conversion keys to
Org text."
  (require 'org-linear-in-place)
  (let* ((tick (buffer-chars-modified-tick buffer))
         ;; Widened: the index starts at the beginning of the file, not of a
         ;; narrowed region, or every issue above it is taken for missing
         ;; and inserted a second time.
         (job (with-current-buffer buffer
                (org-with-wide-buffer (org-linear--index-job))))
         (comments (org-linear--comments-by-issue data converted))
         (tasks (alist-get 'tasks data))
         (quiet (make-hash-table :test #'equal))
         (views (make-hash-table :test #'eq))
         changed)
    (org-linear-in-place--run-slices
     (lambda ()
       (cond
        ((or (not (buffer-live-p buffer))
             (buffer-modified-p buffer)
             (/= tick (buffer-chars-modified-tick buffer)))
         (setq changed t)
         nil)
        ((not (plist-get job :done))
         (with-current-buffer buffer
           (org-with-wide-buffer (org-linear--index-step job)))
         t)
        (tasks
         (with-current-buffer buffer
           (org-with-wide-buffer
            (org-linear--read-task (pop tasks) converted comments (plist-get job :index)
                                   quiet views)))
         t)))
     (lambda ()
       (if (or changed
               (and (buffer-live-p buffer)
                    (with-current-buffer buffer (org-linear--composite-p))
                    (org-linear--split-stale-p buffer)))
           (progn
             (org-linear--log "Not applied: the file changed while the sync read it; the next sync applies Linear's changes")
             (org-linear--finish))
         (funcall callback (plist-get job :index) quiet views))))))

(defun org-linear--read-task (task converted comments index quiet views)
  "Read the heading of TASK in INDEX and record whether the merge must apply it.
An issue whose heading, Linear and the last sync agree on every field,
with no new comment or note, goes into QUIET, the IDs that need only
their state refreshed.  The view of any other heading goes into VIEWS.
CONVERTED maps conversion keys to Org text; COMMENTS maps issue IDs to
their new comments."
  (let* ((id (alist-get 'id task))
         (marker (gethash id (plist-get index :tasks)))
         (base (gethash id (org-linear--state-tasks))))
    (when (and marker (not (gethash id (plist-get index :duplicates))))
      (let ((local (org-linear--read-view marker)))
        (if (org-linear--quiet-p task converted (gethash id comments) marker base local)
            (puthash id t quiet)
          (puthash marker local views))))))

(defun org-linear--quiet-p (task converted comments marker base local)
  "Return non-nil if TASK needs no change on either side.
That is when its heading at MARKER, whose view is LOCAL, Linear and
BASE, the last sync's state, agree on every field, the issue is in the
file's scope and not deleted, the heading's properties are current and
it has no new note, and Linear no new comment, in COMMENTS.  CONVERTED
maps conversion keys to Org text."
  (and base
       (null comments)
       (not (eq (alist-get 'trashed task) t))
       (org-linear--in-scope-p task)
       (null (car (org-linear--split-description (plist-get base :body))))
       (let ((remote (org-linear--remote-view task converted base)))
         (cl-every (lambda (field)
                     (and (equal (plist-get local field) (plist-get remote field))
                          (equal (plist-get local field) (plist-get base field))))
                   (org-linear--merge-fields)))
       (org-with-point-at marker
         (and (equal (org-entry-get nil "LINEAR_ID") (alist-get 'identifier task))
              (equal (org-entry-get nil "LINEAR_URL") (alist-get 'url task))))
       (cl-every (lambda (note)
                   (member (org-linear--note-key (cdr note)) (plist-get base :note-keys)))
                 (org-linear--local-notes marker))))

(defun org-linear--with-sync-edits (edit)
  "Call EDIT in the current buffer as the sync, and return its value.
The edits ignore the region, so that Org commands touch only the heading
they are given, and they keep tags in the order given.  If they change
the buffer, its undo history is dropped: undoing them would revert
changes made in Linear, and the next save would send the reversal."
  (let ((before (buffer-chars-modified-tick))
        value)
    (let ((mark-active nil)
          (org-loop-over-headlines-in-active-region nil)
          (org-tags-sort-function nil))
      (org-with-wide-buffer
       (save-excursion
         (setq value (funcall edit)))))
    (unless (= before (buffer-chars-modified-tick))
      (setq buffer-undo-list nil))
    value))

(defun org-linear--apply (data converted &optional index quiet)
  "Apply DATA to the current buffer and return the edits to send.
CONVERTED maps conversion keys to Org text.  INDEX is the buffer's index,
read now if nil.  QUIET holds the IDs of the issues that need no change,
whose state only takes Linear's last edit time and description."
  (let* ((index (or index (org-linear--index)))
         (projects (alist-get 'projects data))
         (comments (org-linear--comments-by-issue data converted))
         (seen (make-hash-table :test #'equal))
         (hierarchy (org-linear--mirror-hierarchy-p))
         (org-linear--apply-index index)
         (org-linear--placements (and hierarchy (make-hash-table :test #'eq)))
         (org-linear--removals nil)
         (org-linear--skipped-pending nil)
         (object-ops (and hierarchy (org-linear--apply-milestones data converted index projects)))
         ops creations)
    (org-linear--rename-projects projects index)
    (dolist (task (alist-get 'tasks data))
      (let ((id (alist-get 'id task)))
        (puthash id t seen)
        (if (and quiet (gethash id quiet))
            (org-linear--refresh-quiet task)
          (setq ops (nconc ops (org-linear--apply-task
                                task converted (gethash id comments) projects index))))))
    (unless (org-linear--too-many-left-p seen index)
      (maphash (lambda (id marker)
                 (unless (gethash id seen)
                   (org-linear--remove-later
                    id marker (lambda () (org-linear--remove-if-unchanged id marker "left Linear")))))
               (plist-get index :tasks)))
    (org-linear--prune-archived seen)
    (when hierarchy
      (org-linear--place-all index projects)
      (org-linear--run-removals index)
      (org-linear--remove-vanished-milestones data index))
    (setq creations (append (and hierarchy (org-linear--milestone-creation-ops index))
                            (org-linear--creation-ops index)))
    (when (and org-linear--skipped-pending creations)
      (setq org-linear--rerun t))
    ;; Last, so that the project headings this pass inserted are merged too.
    (append object-ops (org-linear--merge-projects projects index) ops creations)))

(defun org-linear--too-many-left-p (seen index)
  "Return non-nil, and log why, if too many issues are missing from SEEN.
SEEN holds the IDs this sync fetched and INDEX the file's headings.  Too
many is more than `org-linear-removal-limit' and more than half of the
file's issues: the sync then removes none of them."
  (let ((all (hash-table-count (plist-get index :tasks)))
        (left 0))
    (maphash (lambda (id _) (unless (gethash id seen) (setq left (1+ left))))
             (plist-get index :tasks))
    (when (and (> left org-linear-removal-limit) (> (* 2 left) all))
      (org-linear--log "Not removed: %d of the file's %d issues are missing from Linear's answer, more than `org-linear-removal-limit' (%d); no heading is removed"
                       left all org-linear-removal-limit)
      t)))

(defun org-linear--refresh-quiet (task)
  "Record in TASK's state Linear's last edit and description, as a merge would."
  (let* ((id (alist-get 'id task))
         (base (copy-sequence (gethash id (org-linear--state-tasks)))))
    (setq base (plist-put base :desc-md (alist-get 'description task)))
    (puthash id (plist-put base :edited (alist-get 'last_edited_time task))
             (org-linear--state-tasks))))

(defun org-linear--remove-later (id marker function)
  "Call FUNCTION, which removes the heading at MARKER of issue ID.
With a hierarchy, record it to be called once the sync has placed the
headings, and mark the sub-issues under it to move out first."
  (if (null org-linear--placements)
      (funcall function)
    (push (cons id function) org-linear--removals)
    (org-linear--free-descendants marker)))

(defun org-linear--prune-archived (seen)
  "Forget archived issues not in SEEN, the IDs this sync fetched.
Linear sends a closed issue only while it is recent, and a reopened one
comes back whatever this list holds."
  (plist-put org-linear--state :archived
             (seq-filter (lambda (id) (gethash id seen))
                         (plist-get org-linear--state :archived))))

(defun org-linear--apply-task (task converted comments projects index)
  "Apply TASK to the file and return the edits to send for it.
CONVERTED maps conversion keys to Org text; COMMENTS are the issue's new
comments; PROJECTS are the teams' projects; INDEX locates headings.  An
issue that has left the file's scope keeps syncing while its heading
holds unsent edits, and its heading goes once it has none."
  (let* ((id (alist-get 'id task))
         (marker (gethash id (plist-get index :tasks)))
         (base (gethash id (org-linear--state-tasks))))
    (cond
     ((gethash id (plist-get index :duplicates))
      (org-linear--log "Not synced: %s has more than one heading; delete the copies"
                       (alist-get 'identifier task))
      nil)
     ((eq (alist-get 'trashed task) t)
      (if marker
          (org-linear--remove-later id marker (lambda () (org-linear--remove-deleted id marker)))
        (remhash id (org-linear--state-tasks)))
      nil)
     (marker
      (let ((ops (org-linear--merge task converted comments projects index marker base)))
        (when (and (null ops) (not (org-linear--in-scope-p task)))
          (org-linear--remove-later
           id marker
           (lambda ()
             (if org-linear-archive-file
                 (org-linear--archive-heading id marker)
               (org-linear--remove-if-unchanged id marker nil)))))
        (when (and ops (org-linear--leaves-once-sent-p marker))
          (setq org-linear--rerun t))
        ops))
     ((gethash id (plist-get index :pending))
      ;; Created by a sync whose answer was lost; its creation links it.
      nil)
     ((and (eq (alist-get 'closed task) t)
           (member id (plist-get org-linear--state :archived)))
      ;; Archived while closed; it comes back if reopened.
      nil)
     (t
      (remhash id (org-linear--state-tasks))
      (when (org-linear--in-scope-p task)
        (org-linear--forget-archived id)
        (org-linear--insert-task task converted comments projects index))
      nil))))

(defun org-linear--leaves-once-sent-p (marker)
  "Return non-nil if the issue at MARKER leaves the file once its edits are sent.
That is a closed issue, when closed issues stay for no days."
  (and (<= org-linear-closed-retention-days 0)
       (member (org-with-point-at marker (org-get-todo-state)) org-done-keywords)))

(defun org-linear--forget-archived (id)
  "Drop issue ID from the archived issues."
  (plist-put org-linear--state :archived
             (delete id (plist-get org-linear--state :archived))))

(defun org-linear--merge (task converted comments projects index marker base)
  "Merge TASK with its heading at MARKER three-way against BASE.
Apply Linear's changes to the heading and return the edits to send.
CONVERTED, COMMENTS, PROJECTS and INDEX are as in
`org-linear--apply-task'."
  (let* ((id (alist-get 'id task))
         (base (org-linear--migrate-start-line marker base))
         ;; In the heading's buffer, whose done keywords the view needs: a
         ;; slice of the in-place layout runs in whatever buffer is current.
         (remote (with-current-buffer (marker-buffer marker)
                   (org-linear--remote-view task converted base)))
         (local (org-linear--local-view marker))
         (base (or base (org-linear--base-from-local local marker)))
         (new-base (copy-sequence base))
         pushed)
    (dolist (field (org-linear--merge-fields))
      (let ((l (plist-get local field))
            (r (plist-get remote field))
            (b (plist-get base field)))
        (cond
         ((or (memq l '(pending unknown)) (memq r '(pending unknown)))
          ;; A relation to a heading not yet in Linear, or to a milestone
          ;; the file cannot show, waits; the base keeps what it was.
          (when (eq l 'pending) (setq org-linear--skipped-pending t)))
         ((equal l r) (setq new-base (plist-put new-base field r)))
         ((equal l b)
          (org-linear--set-field marker field r task projects index)
          (org-linear--count :pulled)
          (setq new-base (plist-put new-base field r)))
         ((and (equal r b) (eq field :tags) (org-linear--foreign-assignee task))
          (org-linear--log
           "Not sent: %s is assigned to %s, who has no tag here; change it in Linear"
           (alist-get 'identifier task) (org-linear--foreign-assignee task)))
         ((equal r b) (push (cons field l) pushed))
         ((eq org-linear-conflict-winner 'org)
          (org-linear--conflict task field r l)
          (push (cons field l) pushed))
         (t
          (org-linear--set-field marker field r task projects index)
          (org-linear--conflict task field l r)
          (setq new-base (plist-put new-base field r))))))
    (org-linear--set-static-properties marker task)
    (when org-linear--placements
      (org-linear--drop-nested-flat-parent marker))
    (setq new-base (org-linear--insert-comments marker comments new-base))
    (setq new-base (plist-put new-base :desc-md (alist-get 'description task)))
    (setq new-base (plist-put new-base :edited (alist-get 'last_edited_time task)))
    (puthash id new-base (org-linear--state-tasks))
    (org-linear--ops-for task (nreverse pushed) marker new-base)))

(defun org-linear--merge-fields ()
  "Return the fields the merge compares, which depend on the layout."
  (cond ((eq org-linear-layout 'in-place) (remq :project org-linear--fields))
        ((org-linear--mirror-hierarchy-p) (append org-linear--fields '(:milestone :parent)))
        (t org-linear--fields)))

(defun org-linear--ops-for (task pushed marker base)
  "Return the edits that send the PUSHED fields and new notes of TASK.
PUSHED is a list of (FIELD . VALUE).  MARKER is the issue's heading and
BASE its state.  An edit that sends a TODO keyword says, as :done,
whether it is a done keyword in the heading's file, which is no longer
at hand when the edit is sent."
  (let ((id (alist-get 'id task))
        ops)
    (when pushed
      (push (list :type 'update :id id :team (alist-get 'team_id task) :fields pushed
                  :label-ids (alist-get 'label_ids task)
                  :done (org-linear--done-keyword-p (cdr (assq :todo pushed)) marker))
            ops))
    (dolist (note (org-linear--local-notes marker))
      (unless (member (org-linear--note-key (cdr note)) (plist-get base :note-keys))
        (push (list :type 'note :id id :text (org-linear--note-text note)
                    :key (org-linear--note-key (cdr note)))
              ops)))
    (seq-remove (lambda (op)
                  (when (member (org-linear--op-signature op) (plist-get base :rejected))
                    (org-linear--log "Not sent again: Linear refused this %s for %s"
                                     (plist-get op :type) (alist-get 'identifier task))
                    t))
                (nreverse ops))))

(defun org-linear--done-keyword-p (keyword marker)
  "Return non-nil if KEYWORD is a done keyword where the heading at MARKER is.
Each Org file can define its own."
  (and keyword
       (org-with-point-at marker (member keyword org-done-keywords))
       t))

(defun org-linear--op-signature (op)
  "Return a string that identifies the content of OP."
  (let ((relations (plist-get op :relations)))
    (format "%S" (append
                  (pcase (plist-get op :type)
                    ('update (list 'update (plist-get op :fields)))
                    ('note (list 'note (plist-get op :key)))
                    ('add (list 'add (plist-get op :view)))
                    ('milestone-add (list 'milestone-add (plist-get op :view)))
                    ('object-add (list 'object-add (plist-get op :kind) (plist-get op :view)))
                    ('object-update (list 'object-update (plist-get op :kind)
                                          (plist-get op :fields)))
                    ('object-relate (list 'object-relate (plist-get op :kind)))
                    ((or 'archive 'object-archive) (list 'archive (plist-get op :id)))
                    (type (list type)))
                  (when relations (list relations))))))

(defun org-linear--creation-ops (index)
  "Return edits that create a Linear issue for each new heading in INDEX."
  (let (ops)
    (dolist (marker (plist-get index :new))
      (let* ((view (org-linear--local-view marker))
             (op (list :type 'add :marker marker :view view
                       :pending (org-entry-get marker "LINEAR_PENDING_UUID")
                       :team (org-linear--team-for-project (plist-get view :project)))))
        (if (member (org-linear--op-signature op)
                    (plist-get org-linear--state :rejected-adds))
            (org-linear--log "Not created again: Linear refused \"%s\"; change it to retry"
                             (plist-get view :title))
          (push op ops))))
    (nreverse ops)))

(defun org-linear--team-for-project (project-id)
  "Return the ID of the team a new issue in PROJECT-ID goes to."
  (let* ((teams (plist-get org-linear--meta :teams))
         (team-ids (mapcar (lambda (team) (alist-get 'id team)) teams))
         (project (seq-find (lambda (p) (equal (alist-get 'id p) project-id))
                            (plist-get org-linear--meta :projects))))
    (or (seq-find (lambda (id) (member id team-ids))
                  (mapcar (lambda (team) (alist-get 'id team))
                          (alist-get 'nodes (alist-get 'teams project))))
        (car team-ids))))

;;;; Start dates

(defconst org-linear--start-line-regexp
  "\\`Start: \\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[ \t]*\\(?:\n[ \t\n]*\\|\\'\\)"
  "Regexp matching the Start line at the beginning of a description or body.")

(defun org-linear--split-description (text)
  "Return (START . REST) for TEXT, a description or an issue's body.
START is the date on its Start line and REST the text without that line.
With `org-linear-start-date-label' nil, no line counts as a Start line."
  (let ((text (or text "")))
    (if (and org-linear-start-date-label
             (string-match org-linear--start-line-regexp text))
        (cons (match-string 1 text) (substring text (match-end 0)))
      (cons nil text))))

(defun org-linear--join-description (start text)
  "Return the description TEXT with a Start line for the date START, if any."
  (cond ((null start) text)
        ((string-blank-p text) (format "Start: %s" start))
        (t (format "Start: %s\n\n%s" start text))))

(defun org-linear--start-tag ()
  "Return the tag of `org-linear-start-date-label', or nil."
  (and org-linear-start-date-label
       (org-linear--sanitize-tag org-linear-start-date-label)))

(defun org-linear--without-start-tag (tags start)
  "Return TAGS without the start label's tag if the date START is set."
  (if start (remove (org-linear--start-tag) tags) tags))

(defun org-linear--with-start-label (input label-ids start changed team)
  "Return the issue INPUT with its label IDs agreeing with the date START.
LABEL-IDS are the issue's labels, used when INPUT sets none.  CHANGED
means START is a new value.  TEAM is the issue's team, whose labels and
the workspace's are searched for the start label.  Nothing is added to
an INPUT that changes neither labels nor the date, and without a date
the label is removed only when CHANGED, since a label set by hand may
stand without one."
  (let ((in-input (assq 'labelIds input)))
    (if (not (and org-linear-start-date-label (or changed in-input)))
        input
      (let* ((label (seq-find (lambda (label)
                                (equal (alist-get 'name label) org-linear-start-date-label))
                              (org-linear--team-labels team)))
             (id (alist-get 'id label))
             (ids (if in-input (append (cdr in-input) nil) label-ids)))
        (unless (or label (null start))
          (org-linear--log "Not labelled: no label named %s exists in Linear"
                           org-linear-start-date-label))
        (cond ((and start id) (setq ids (seq-uniq (cons id ids))))
              ((and changed id) (setq ids (remove id ids))))
        (cons (cons 'labelIds (vconcat ids)) (assq-delete-all 'labelIds (copy-alist input)))))))

(defun org-linear--snooze-input (keyword start team)
  "Return the input that snoozes an issue with KEYWORD until the date START.
This applies only to a state of TEAM of the triage type, where Linear
keeps a snoozed issue out of the inbox.  With START nil, it ends a snooze."
  (when (and org-linear-start-date-label
             (equal (alist-get 'type (org-linear--keyword-state keyword team)) "triage"))
    `((snoozedUntilAt . ,(if start (org-linear--local-midnight start) :null)))))

(defun org-linear--local-midnight (date)
  "Return the start of DATE, YYYY-MM-DD, in local time, as a UTC timestamp."
  (pcase-let ((`(,year ,month ,day) (mapcar #'string-to-number (split-string date "-"))))
    (format-time-string "%FT%T.000Z" (encode-time (list 0 0 0 day month year nil -1 nil)) t)))

(defun org-linear--migrate-start-line (marker base)
  "Return BASE with any Start line taken out of its body and the heading's.
A body stored while `org-linear-start-date-label' was nil holds the line.
The date itself arrives as a change from Linear.  MARKER is the heading."
  (let ((split (org-linear--split-description (plist-get base :body))))
    (if (null (car split))
        base
      (org-with-point-at marker
        (let ((local (org-linear--split-description (org-linear--body))))
          (when (car local)
            (org-linear--set-body (cdr local))
            (when org-linear--views
              (remhash marker org-linear--views)))))
      (plist-put (copy-sequence base) :body (cdr split)))))

;;;; Sending edits

(defun org-linear--run-ops (ops)
  "Send OPS to Linear one after another, then finish the sync."
  (if (null ops)
      (org-linear--finish)
    (org-linear--run-op (car ops) (lambda () (org-linear--run-ops (cdr ops))))))

(defun org-linear--run-op (op next)
  "Send OP to Linear, then call NEXT.
An in-place edit that relates an issue to the objects of other headings
sends only the relations whose objects Linear has by now, and one left
with nothing to send is skipped."
  (when (plist-get op :relations)
    (setq op (org-linear-in-place--known-relations op)))
  (pcase (plist-get op :type)
    ('nil (funcall next))
    ('update (org-linear--run-update op next))
    ('note (org-linear--run-note op next))
    ('add (org-linear--run-add op next))
    ('milestone-add (org-linear--run-milestone-add op next))
    ('archive (org-linear-in-place--run-archive op next))
    ((or 'object-add 'object-update 'object-relate 'object-archive)
     (org-linear-in-place--run-object op next))))

(defun org-linear--run-update (op next)
  "Send the field changes of OP, then call NEXT.
The issue's last edit is checked first, and the write is refused if it
changed since the sync read it."
  (let* ((id (plist-get op :id))
         (base (gethash id (org-linear--state-tasks))))
    (org-linear--graphql
     "query OrgLinearEdited($id: String!) { issue(id: $id) { updatedAt } }"
     `((id . ,id))
     (lambda (data)
       (if (not (equal (alist-get 'updatedAt (alist-get 'issue data)) (plist-get base :edited)))
           (funcall (org-linear--refused-handler next)
                    (format "%s was edited in Linear meanwhile" id))
         (org-linear--update-input
          op
          (lambda (input)
            (if (null input)
                (funcall next)
              (org-linear--graphql
               "mutation OrgLinearUpdate($id: String!, $input: IssueUpdateInput!) {
  issueUpdate(id: $id, input: $input) { success issue { updatedAt description } } }"
               `((id . ,id) (input . ,input))
               (lambda (result)
                 (let ((issue (alist-get 'issue (alist-get 'issueUpdate result))))
                   (dolist (field (plist-get op :fields))
                     (setq base (plist-put base (car field) (cdr field))))
                   (when (plist-get op :relations)
                     (setq base (org-linear-in-place--sent-relations
                                 base (plist-get op :relations))))
                   (setq base (plist-put base :desc-md (or (alist-get 'description issue) "")))
                   (org-linear--after-write id base (alist-get 'updatedAt issue))
                   (funcall next)))
               (org-linear--rejected-handler op next)))))))
     (org-linear--rejected-handler op next))))

(defun org-linear--update-input (op callback)
  "Call CALLBACK with the IssueUpdateInput for OP's fields, or nil if none.
A field that cannot be sent is logged and left out."
  (let* ((team (plist-get op :team))
         (fields (plist-get op :fields))
         (body (assq :body fields))
         (start-field (assq :scheduled fields))
         (base (gethash (plist-get op :id) (org-linear--state-tasks)))
         (start (if start-field
                    (cdr start-field)
                  (and org-linear-start-date-label (plist-get base :scheduled))))
         input)
    (dolist (field fields)
      (setq input (append input (org-linear--field-input (car field) (cdr field) team
                                                         (plist-get op :label-ids)
                                                         (plist-get op :done)))))
    (setq input (append input (org-linear--relation-input (plist-get op :relations))))
    (setq input (org-linear--with-start-label input (plist-get op :label-ids) start
                                              (and start-field t) team))
    (when start-field
      (setq input (append input (org-linear--snooze-input
                                 (or (cdr (assq :todo fields)) (plist-get base :todo))
                                 start team))))
    (cond
     (body
      (org-linear--org-to-md
       (cdr body)
       (lambda (md)
         (funcall callback (cons (cons 'description (org-linear--join-description start md))
                                 input)))))
     (start-field
      (funcall callback
               (cons (cons 'description
                           (org-linear--join-description
                            start (cdr (org-linear--split-description (plist-get base :desc-md)))))
                     input)))
     (t (funcall callback input)))))

(defun org-linear--field-input (field value team &optional label-ids done)
  "Return the IssueUpdateInput entries that set FIELD to VALUE in TEAM.
LABEL-IDS are the issue's labels now, for the tags.  DONE non-nil means
VALUE, a TODO keyword, is a done keyword in its heading's file; see
`org-linear--keyword-state'."
  (pcase field
    (:title `((title . ,value)))
    (:todo (if-let* ((state (org-linear--keyword-state value team done)))
               `((stateId . ,(alist-get 'id state)))
             (org-linear--log "Not sent: %s is no workflow state of the team" value)
             nil))
    (:priority `((priority . ,(org-linear--cookie-priority value))))
    (:deadline `((dueDate . ,(or value :null))))
    (:project `((projectId . ,(or value :null))))
    (:milestone `((projectMilestoneId . ,(or value :null))))
    (:parent `((parentId . ,(or value :null))))
    (:tags (org-linear--tags-input value team label-ids))
    ((or :body :scheduled) nil)))

(defun org-linear--relation-input (relations &optional omit-nil)
  "Return the issue input entries that set RELATIONS, a plist.
Its keys are :parent, :project and :milestone; a nil value clears the
relation, or is left out with OMIT-NIL."
  (cl-loop for (key value) on relations by #'cddr
           unless (and omit-nil (null value))
           collect (cons (pcase key
                           (:parent 'parentId)
                           (:project 'projectId)
                           (:milestone 'projectMilestoneId))
                         (or value :null))))

(defun org-linear--tags-input (tags team label-ids)
  "Return the assignee and label entries that TAGS stand for, in TEAM.
LABEL-IDS are the issue's labels now; see `org-linear--label-ids'."
  (let* ((users (plist-get org-linear--meta :users))
         (people (seq-filter (lambda (tag) (seq-contains-p (hash-table-values users) tag)) tags))
         (assignees (and (= (length people) 1)
                         (seq-filter (lambda (id) (equal (gethash id users) (car people)))
                                     (hash-table-keys users))))
         (assignee (car assignees)))
    (append
     (cond
      ((eq org-linear-layout 'in-place) nil)
      ((> (length people) 1)
       (org-linear--log "Not sent: an issue has one assignee, but the tags name %s"
                        (string-join people ", "))
       nil)
      ((cdr assignees)
       (org-linear--log "Not sent: the tag %s stands for several people; give them their own tags in `org-linear-user-tags'"
                        (car people))
       nil)
      (t `((assigneeId . ,(or assignee :null)))))
     `((labelIds . ,(vconcat (org-linear--label-ids tags team label-ids)))))))

(defun org-linear--label-ids (tags team label-ids)
  "Return the label IDs of an issue of TEAM whose tags are TAGS.
LABEL-IDS are the issue's labels now.  Of them, a label the sync does not
know stays, and a known one stays while TAGS holds its tag.  A tag new to
the issue adds the label of that name that TEAM can use; when several
can, none is added and the tag is logged."
  (let* ((known (mapcar (lambda (label) (alist-get 'id label))
                        (plist-get org-linear--meta :labels)))
         (kept (seq-filter (lambda (id)
                             (or (not (member id known))
                                 (member (org-linear--label-tag (org-linear--label-by-id id)) tags)))
                           label-ids))
         (kept-tags (mapcar (lambda (id)
                              (when-let* ((label (org-linear--label-by-id id)))
                                (org-linear--label-tag label)))
                            kept))
         added)
    (dolist (tag tags)
      (unless (member tag kept-tags)
        (let ((matches (seq-filter (lambda (label) (equal (org-linear--label-tag label) tag))
                                   (org-linear--team-labels team))))
          (cond
           ((cdr matches)
            (org-linear--log "Not sent: the tag %s stands for several labels; rename one in Linear"
                             tag))
           (matches (push (alist-get 'id (car matches)) added))
           ((member tag (plist-get org-linear--state :label-tags))
            (org-linear--log "Not sent: the label %s belongs to another team" tag))))))
    (append kept (nreverse added))))

(defun org-linear--team-labels (team)
  "Return the labels an issue of TEAM can have: the workspace's and TEAM's."
  (seq-filter (lambda (label)
                (let ((owner (alist-get 'id (alist-get 'team label))))
                  (or (null owner) (equal owner team))))
              (plist-get org-linear--meta :labels)))

(defun org-linear--run-note (op next)
  "Post the note of OP as a comment, then call NEXT."
  (let ((id (plist-get op :id)))
    (org-linear--org-to-md
     (plist-get op :text)
     (lambda (md)
       (org-linear--graphql
        "mutation OrgLinearComment($input: CommentCreateInput!) {
  commentCreate(input: $input) { success comment { id issue { updatedAt } } } }"
        `((input . ((issueId . ,id) (body . ,md))))
        (lambda (data)
          (let ((comment (alist-get 'comment (alist-get 'commentCreate data)))
                (base (gethash id (org-linear--state-tasks))))
            (setq base (plist-put base :note-keys
                                  (cons (plist-get op :key) (plist-get base :note-keys))))
            (setq base (plist-put base :comment-ids
                                  (cons (alist-get 'id comment) (plist-get base :comment-ids))))
            (org-linear--after-write id base (alist-get 'updatedAt (alist-get 'issue comment))))
          (funcall next))
        (org-linear--rejected-handler op next))))))

(defun org-linear--run-add (op next)
  "Create the Linear issue of OP, then call NEXT.
The issue's ID is chosen here and kept on its heading, as the property
LINEAR_PENDING_UUID, until Linear confirms the issue.  A create whose
answer was lost is then found by the next sync instead of repeated."
  (if-let* ((pending (plist-get op :pending)))
      (org-linear--fetch-issues
       `((id . ((in . ,(vector pending))))) nil nil
       (lambda (found)
         (if found
             (let ((task (org-linear--task (car found))))
               (org-linear--finish-create op (alist-get 'description task) task next))
           (org-linear--create op pending next))))
    (let ((id (org-id-uuid)))
      (org-linear--mark-pending op id)
      (org-linear--create op id next))))

(defun org-linear--mark-pending (op id)
  "Record ID on the heading of OP as the ID of the issue being created."
  (let ((marker (plist-get op :marker)))
    (org-linear--edit-and-maybe-save
     (marker-buffer marker)
     (lambda ()
       (when-let* ((heading (org-linear--created-heading
                             marker (plist-get (plist-get op :view) :title))))
         (org-entry-put heading "LINEAR_PENDING_UUID" id))))))

(defun org-linear--create (op id next)
  "Create the Linear issue of OP with ID, then call NEXT."
  (let* ((view (plist-get op :view))
         (team (plist-get op :team))
         (added (org-linear--added-relations op))
         (op (if added (append op (list :added added)) op)))
    (org-linear--org-to-md
     (plist-get view :body)
     (lambda (body-md)
       (let* ((start (plist-get view :scheduled))
              (md (org-linear--join-description start body-md))
              (input (org-linear--with-start-label
                      (append `((id . ,id) (teamId . ,team) (title . ,(plist-get view :title))
                                (description . ,md))
                              (org-linear--field-input :todo (plist-get view :todo) team)
                              (org-linear--field-input :priority (plist-get view :priority) team)
                              (when (plist-get view :deadline)
                                (org-linear--field-input :deadline (plist-get view :deadline) team))
                              (when (plist-get view :project)
                                (org-linear--field-input :project (plist-get view :project) team))
                              (org-linear--tags-input (plist-get view :tags) team nil)
                              (org-linear--relation-input (plist-get op :relations) t)
                              (org-linear--relation-input added t)
                              (org-linear--new-issue-assignee))
                      nil start (and start t) team)))
         (org-linear--graphql
          (format "mutation OrgLinearCreate($input: IssueCreateInput!) {
  issueCreate(input: $input) { success issue { %s } } }" (org-linear--issue-query-fields))
          `((input . ,input))
          (lambda (data)
            (org-linear--finish-create
             op md (org-linear--task (alist-get 'issue (alist-get 'issueCreate data))) next))
          (org-linear--rejected-handler op next)))))))

(defun org-linear--sent-view (op)
  "Return the view of OP's new issue as it was sent.
Its relations are those it was created with, if they differ from the
view's, which may wait for headings not yet in Linear."
  (let ((view (plist-get op :view)))
    (if-let* ((added (plist-get op :added)))
        (plist-put (plist-put (org-linear--known-values view)
                              :milestone (plist-get added :milestone))
                   :parent (plist-get added :parent))
      view)))

(defun org-linear--new-issue-assignee ()
  "Return the input that assigns a new issue to the owner of the API key.
It is nil unless `org-linear-assign-new-issues' is set in the in-place
layout; the mirror layout takes the assignee from the heading's tags."
  (when (and org-linear-assign-new-issues (eq org-linear-layout 'in-place))
    `((assigneeId . ,(plist-get org-linear--meta :viewer)))))

(defun org-linear--finish-create (op md task next)
  "Link TASK, created for OP with description MD, to its heading; then NEXT.
A new issue with a start date is snoozed too."
  (let* ((view (org-linear--sent-view op))
         (start (plist-get view :scheduled)))
    (org-linear--link-created (plist-get op :marker) view md task)
    (if-let* ((snooze (and start (org-linear--snooze-input
                                  (plist-get view :todo) start (plist-get op :team)))))
        (org-linear--snooze-created task snooze next)
      (funcall next))))

(defun org-linear--snooze-created (task snooze next)
  "Send SNOOZE for the newly created TASK, then call NEXT.
Peter's task script snoozes a new issue in a second call, so this does
too.  The issue exists by now, so a refusal is only logged."
  (let ((id (alist-get 'id task)))
    (org-linear--graphql
     "mutation OrgLinearUpdate($id: String!, $input: IssueUpdateInput!) {
  issueUpdate(id: $id, input: $input) { success issue { updatedAt description } } }"
     `((id . ,id) (input . ,snooze))
     (lambda (result)
       (org-linear--after-write id (gethash id (org-linear--state-tasks))
                                (alist-get 'updatedAt (alist-get 'issue (alist-get 'issueUpdate result))))
       (funcall next))
     (lambda (message &rest _)
       (org-linear--log "Not snoozed: %s: %s" (alist-get 'identifier task) message)
       (funcall next)))))

(defun org-linear--link-created (marker view md task)
  "Record TASK, created from VIEW at MARKER and sent with description MD."
  (if (markerp marker)
      (org-linear--link-created-mirror marker view md task)
    (org-linear-in-place--link-created marker view md task)))

(defun org-linear--link-created-mirror (marker view md task)
  "Record TASK, created from VIEW at MARKER and sent with description MD.
This is the mirror layout's way.  The base keeps the description as
Linear stored it, which Linear rewrites on the way in (link and list
syntax, trailing spaces), so that the rewrite is not taken for an edit."
  (let ((base (append (org-linear--known-values view)
                      (list :desc-md (org-linear--stored-description task md)
                            :edited (alist-get 'last_edited_time task)
                            :comment-ids nil
                            :note-keys (mapcar (lambda (n) (org-linear--note-key (cdr n)))
                                               (org-linear--local-notes marker))))))
    (org-linear--edit-and-maybe-save
     (marker-buffer marker)
     (lambda ()
       (if-let* ((heading (org-linear--created-heading marker (plist-get view :title))))
           (progn
             (org-linear--set-static-properties heading task)
             (org-entry-delete heading "LINEAR_PENDING_UUID"))
         (org-linear--log "Created %s, but its heading \"%s\" moved or changed; the next sync adds it again from Linear, so delete your copy"
                          (alist-get 'identifier task) (plist-get view :title)))))
    (puthash (alist-get 'id task) base (org-linear--state-tasks))
    (org-linear--save-state)
    (org-linear--count :created)))

(defun org-linear--stored-description (task md)
  "Return the description of TASK as Linear stored it, or MD if TASK has none."
  (or (alist-get 'description task) md))

(defun org-linear--created-heading (marker title)
  "Return a marker at the heading new issue TITLE was created from, or nil.
MARKER is where it was when the sync read it; the user may have moved it
since.  Only a heading at an issue's level, 2 or deeper with a hierarchy, with
that title and no Linear ID counts."
  (let ((matches-p (lambda ()
                     (and (if (org-linear--mirror-hierarchy-p)
                              (> (org-outline-level) 1)
                            (= (org-outline-level) 2))
                          (equal (org-get-heading t t t t) title)
                          (not (org-entry-get nil "LINEAR_UUID"))))))
    (or (org-with-point-at marker
          (when (and (org-at-heading-p) (funcall matches-p))
            (org-linear--marker)))
        (save-excursion
          (goto-char (point-min))
          (let (found)
            (while (and (not found) (re-search-forward org-outline-regexp-bol nil t))
              (when (funcall matches-p)
                (setq found (org-linear--marker))))
            found)))))

(defun org-linear--after-write (id base edited)
  "Record BASE for issue ID after a write, which left it last EDITED then."
  (puthash id (plist-put base :edited edited) (org-linear--state-tasks))
  (org-linear--save-state)
  (org-linear--forget-rejection id)
  (org-linear--count :pushed))

(defun org-linear--refused-handler (next)
  "Return a handler for a write refused because the issue changed; it calls NEXT."
  (lambda (message &rest _)
    (org-linear--log "Changed in Linear meanwhile, merging again: %s" message)
    (setq org-linear--rerun t)
    (funcall next)))

(defun org-linear--rejected-handler (op next)
  "Return a handler for a write Linear rejected that then calls NEXT.
The rejection of OP is logged and remembered, so that the same content is
not sent again while later edits still go through."
  (lambda (message &rest _)
    (org-linear--count :errors)
    (org-linear--log "Rejected, not retried until you change it: %s %s: %s"
                     (plist-get op :type)
                     (or (plist-get op :id) (plist-get (plist-get op :view) :title))
                     message)
    (org-linear--remember-rejection op)
    (org-linear--save-state)
    (org-linear--report-rejection op message)
    (funcall next)))

(defun org-linear--report-rejection (op message)
  "Report Linear's rejection of OP with MESSAGE, if no command started the sync.
Run `org-linear-failure-functions' once per issue and MESSAGE, as
`org-linear--reported-rejections' records."
  (when org-linear--unattended
    (let* ((issue (or (plist-get op :id) (plist-get (plist-get op :view) :title)))
           (key (cons org-linear--profile issue)))
      (unless (equal (gethash key org-linear--reported-rejections) message)
        (puthash key message org-linear--reported-rejections)
        (org-linear--run-failure-functions
         (format "Linear rejected the %s of %s: %s" (plist-get op :type) issue message)
         'org-linear-rejection)))))

(defun org-linear--forget-rejection (id)
  "Forget the reported rejection of issue or object ID, which was written."
  (remhash (cons org-linear--profile id) org-linear--reported-rejections))

(defun org-linear--not-found-p (message)
  "Return non-nil if MESSAGE, Linear's error, says the object does not exist."
  (string-match-p "\\`Entity not found" message))

(defun org-linear--remember-rejection (op)
  "Record that Linear rejected OP."
  (let ((signature (org-linear--op-signature op)))
    (if-let* ((id (plist-get op :id))
              (table (org-linear--table-of id))
              (base (gethash id table)))
        (puthash id (plist-put base :rejected (cons signature (plist-get base :rejected)))
                 table)
      (plist-put org-linear--state :rejected-adds
                 (cons signature (plist-get org-linear--state :rejected-adds))))))

(defun org-linear--edit-and-maybe-save (buffer edit)
  "Call EDIT in BUFFER, then save BUFFER if it had no unsaved edits before."
  (with-current-buffer buffer
    (let ((clean (and (not (buffer-modified-p)) (verify-visited-file-modtime buffer))))
      (org-linear--with-sync-edits edit)
      (when clean (org-linear--save buffer)))))

(defun org-linear--finish ()
  "End the sync, report it, and start any sync requested meanwhile."
  (org-linear--flush-in-place)
  (setq org-linear--busy nil
        org-linear--progress nil
        org-linear--api-key-cache nil)
  (org-linear--report)
  (org-linear--refresh-list-after-sync)
  (cond
   ((and org-linear--rerun (< org-linear--reruns 2))
    (cl-incf org-linear--reruns)
    (run-with-timer 1 nil (org-linear--bound #'org-linear-sync)))
   (t (setq org-linear--reruns 0)
      (when org-linear--pending
        (run-with-timer 1 nil (org-linear--bound #'org-linear-sync))))))

(defun org-linear--flush-in-place ()
  "Save what an in-place sync has linked, if this profile is in place."
  (when (and (eq org-linear-layout 'in-place) org-linear--scan)
    (org-linear-in-place--flush)))

(defun org-linear--fail (format-string &rest args)
  "End the sync with an error described by FORMAT-STRING and ARGS.
The sync ends even if saving what it linked fails too, or is quit; that
is logged, and the in-place layout still closes the buffers it read
files in."
  (let ((text (apply #'format format-string args)))
    (condition-case failure
        (unwind-protect
            (org-linear--flush-in-place)
          (when (eq org-linear-layout 'in-place)
            (org-linear-in-place--after-failure)))
      ((error quit)
       (org-linear--log "Error while ending the sync: %s" (error-message-string failure))))
    (org-linear--log "Error: %s" text)
    (setq org-linear--api-key-cache nil
          org-linear--announce nil
          org-linear--refresh-list nil)
    (when org-linear--busy
      (setq org-linear--busy nil
            org-linear--progress nil)
      (message "Linear sync failed: %s (M-x org-linear-show-log)" text)
      (when org-linear--unattended
        (setq org-linear--unattended nil)
        (org-linear--run-failure-functions text))
      (when org-linear--pending
        (run-with-timer 5 nil (org-linear--bound #'org-linear-sync))))))

(defun org-linear--run-failure-functions (text &optional failure)
  "Run `org-linear-failure-functions' for a failure described by TEXT.
FAILURE is the symbol passed to the hook's functions, `org-linear-sync'
when nil.  The error passed on names the profile in effect."
  (with-demoted-errors "org-linear-failure-functions: %S"
    (run-hook-with-args 'org-linear-failure-functions
                        (or failure 'org-linear-sync)
                        (list 'error (format "Linear sync (%s profile) failed: %s"
                                             (or org-linear--profile "default")
                                             text)))))

(defun org-linear--report ()
  "Report the counts of the sync that ended, if anything happened."
  (let ((s org-linear--stats)
        (more (or org-linear--pending org-linear--rerun)))
    (cond
     ((cl-some (lambda (k) (> (plist-get s k) 0))
               '(:pulled :pushed :created :archived :conflicts :errors))
      (message "Linear sync: %d from Linear, %d sent, %d created%s%s"
               (plist-get s :pulled) (plist-get s :pushed) (plist-get s :created)
               (if (> (plist-get s :archived) 0)
                   (format ", %d archived" (plist-get s :archived))
                 "")
               (if (> (+ (plist-get s :conflicts) (plist-get s :errors)) 0)
                   (format ", %d conflicts, %d rejected (M-x org-linear-show-log)"
                           (plist-get s :conflicts) (plist-get s :errors))
                 "")))
     ((and org-linear--announce (not more))
      (message "Linear sync: done, nothing to change")))
    (unless more
      (setq org-linear--announce nil))))

;;;; Views of an issue

(defun org-linear--remote-view (task converted base)
  "Return TASK from Linear as Org field values.
CONVERTED maps conversion keys to Org text; BASE supplies the body when
the description is unchanged."
  (let ((start (car (org-linear--split-description (alist-get 'description task)))))
    (append
     (list :title (alist-get 'title task)
           :todo (org-linear--remote-keyword task base)
           :priority (org-linear--remote-cookie task base)
           :tags (org-linear--without-start-tag (org-linear--remote-tags task) start)
           :deadline (alist-get 'due task)
           :scheduled start
           :project (alist-get 'project_id task)
           :body (or (and org-linear--body-overrides
                          (gethash (alist-get 'id task) org-linear--body-overrides))
                     (gethash (cons 'desc (alist-get 'id task)) converted)
                     (plist-get base :body)
                     ""))
     (when (org-linear--mirror-hierarchy-p)
       (list :milestone (org-linear--remote-milestone task)
             :parent (alist-get 'parent_id task))))))

(defun org-linear--remote-milestone (task)
  "Return the ID of TASK's milestone, nil, or `unknown'.
A milestone the sync did not fetch, which the file cannot show, is
`unknown', so that the merge leaves the relation alone."
  (when-let* ((id (alist-get 'milestone_id task)))
    (if (gethash id (or (plist-get org-linear--meta :milestone-ids) (make-hash-table)))
        id
      'unknown)))

(defun org-linear--remote-cookie (task base)
  "Return the priority cookie that stands for TASK's priority.
Several cookies can stand for one priority, since a cookie that
`org-linear-priorities' does not list is sent as a listed one's.  So the
cookie of BASE, the heading's own at the last sync, is kept while it is
still sent as that priority: otherwise a heading written with such a
cookie would have it replaced by the listed one."
  (let ((cookie (cdr (assq (alist-get 'priority task) org-linear-priorities)))
        (old (plist-get base :priority)))
    (if (and old (not (equal old cookie))
             (eql (org-linear--cookie-priority old) (alist-get 'priority task)))
        old
      cookie)))

(defun org-linear--remote-keyword (task base)
  "Return the keyword that stands for TASK's state.
In the in-place layout several keywords can stand for one state, so the
keyword of BASE is kept while it still maps to that state.  The current
buffer must be that of the issue's heading there, since its file says
which keywords are done ones."
  (let ((keyword (org-linear--state-keyword (alist-get 'status task) (alist-get 'state_type task)))
        (old (plist-get base :todo)))
    (cond
     ((not (eq org-linear-layout 'in-place)) keyword)
     ((and old (not (equal old keyword))
           (equal (alist-get 'name (org-linear--keyword-state
                                    old (alist-get 'team_id task)
                                    (member old org-done-keywords)))
                  (alist-get 'status task)))
      old)
     (t (org-linear--org-keyword keyword (alist-get 'closed task))))))

(defun org-linear--org-keyword (keyword closed)
  "Return KEYWORD if Org knows it, else Org's first keyword of its kind.
That is the first done keyword when CLOSED is t, the first open one
otherwise, from the default value of `org-todo-keywords'."
  (let* ((sequences (mapcar (lambda (seq)
                              (mapcar (lambda (kw) (replace-regexp-in-string "(.*)\\'" "" kw))
                                      (cdr seq)))
                            (default-value 'org-todo-keywords)))
         (all (apply #'append sequences)))
    (cond
     ((member keyword all) keyword)
     ((eq closed t) (or (cadr (member "|" all)) (car (last all))))
     (t (car all)))))

(defun org-linear--local-view (marker)
  "Return the issue at MARKER as Org field values.
A view read before the sync applied anything, in `org-linear--views', is
used once and forgotten, since the sync's own edits make it stale."
  (if-let* ((view (and org-linear--views (gethash marker org-linear--views))))
      (progn (remhash marker org-linear--views) view)
    (org-linear--read-view marker)))

(defun org-linear--read-view (marker)
  "Return the issue at MARKER as Org field values, read from its heading.
With a hierarchy in the mirror layout, they include the relations its
place shows, as `org-linear--tree-relations' gives them."
  (org-with-point-at marker
    (let ((start (and org-linear-start-date-label (org-linear--planning-date "SCHEDULED")))
          (relations (and (org-linear--mirror-hierarchy-p) (org-linear--tree-relations))))
      (append
       (list :title (substring-no-properties (org-get-heading t t t t))
             :todo (when-let* ((todo (org-get-todo-state)))
                     (substring-no-properties todo))
             :priority (org-linear--heading-priority)
             :tags (org-linear--without-start-tag
                    (sort (append (seq-filter (lambda (tag) (member tag (org-linear--managed-tags)))
                                              (org-get-tags nil t))
                                  (org-linear--file-label-tags))
                          #'string<)
                    start)
             :deadline (org-linear--planning-date "DEADLINE")
             :scheduled start
             :project (cond ((eq org-linear-layout 'in-place) nil)
                            (relations (plist-get relations :project))
                            (t (org-linear--heading-project)))
             :body (org-linear--body))
       (when relations
         (list :milestone (plist-get relations :milestone)
               :parent (plist-get relations :parent)))))))

(defun org-linear--file-label-tags ()
  "Return the tag of the current file's label, in a list, in the in-place layout."
  (when-let* ((file (and (eq org-linear-layout 'in-place) (org-linear--buffer-file))))
    (list (org-linear--label-tag `((name . ,(org-linear--file-label-name file)))))))

(defun org-linear--buffer-file (&optional buffer)
  "Return the file whose text BUFFER holds, by default the current buffer.
That is the file it visits or, for a buffer the in-place layout read a
file in, that file; see `org-linear--file'."
  (with-current-buffer (or buffer (current-buffer))
    (or buffer-file-name org-linear--file)))

(defun org-linear--file-label-name (file)
  "Return the name of the Linear label that marks issues from FILE."
  (concat "file:" (file-name-base file)))

(defun org-linear--file-label-tag-p (tag)
  "Return non-nil if TAG stands for a file's label."
  (string-prefix-p "file_" tag))

(defun org-linear--base-from-local (local marker)
  "Return a first sync state for the heading at MARKER whose fields are LOCAL.
The heading's notes count as already sent."
  (append (org-linear--known-values local)
          (list :note-keys (mapcar (lambda (n) (org-linear--note-key (cdr n)))
                                   (org-linear--local-notes marker))
                :comment-ids nil)))

(defun org-linear--known-values (view)
  "Return a copy of VIEW with relations to headings not yet in Linear as nil.
Such a relation was not sent, so the state must not hold it."
  (let ((copy (copy-sequence view)))
    (dolist (field '(:milestone :parent) copy)
      (when (memq (plist-get copy field) '(pending unknown))
        (setq copy (plist-put copy field nil))))))

(defun org-linear--heading-priority ()
  "Return the priority cookie of the heading at point, as a string, or nil."
  (save-excursion
    (org-back-to-heading t)
    (when (and (looking-at org-complex-heading-regexp) (match-string 3))
      (let ((cookie (match-string 3)))
        (when (string-match "\\[#\\([^]]+\\)\\]" cookie)
          (match-string-no-properties 1 cookie))))))

(defun org-linear--planning-date (property)
  "Return the date of planning PROPERTY of the heading at point, or nil."
  (when-let* ((stamp (org-entry-get nil property)))
    (when (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)
      (match-string 0 stamp))))

(defun org-linear--heading-project ()
  "Return the Linear project ID of the heading at point's project, or nil."
  (save-excursion
    (when (and (org-up-heading-safe) (= (org-outline-level) 1))
      (let ((id (org-entry-get nil "LINEAR_PROJECT")))
        (unless (member id '(nil "" "none")) id)))))

(defun org-linear--body-region ()
  "Return (BEG . END) of the body of the heading at point.
The body runs from after the planning line and drawers to the next heading."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (org-end-of-meta-data t)
      (cons (min (point) end) end))))

(defun org-linear--body ()
  "Return the body of the heading at point, trimmed."
  (let ((region (org-linear--body-region)))
    (string-trim (buffer-substring-no-properties (car region) (cdr region)))))

;;;; Notes

(defconst org-linear--note-regexp
  "^[ \t]*- \\(Note taken on\\|State \"\\([^\"]+\\)\"\\)[^\n]*\\\\\\\\[ \t]*$"
  "Regexp matching the first line of a log item that carries text.")

(defun org-linear--local-notes (marker)
  "Return the notes in the log drawer of the heading at MARKER.
Each is (STATE . TEXT): STATE is the keyword a state change moved to, or
nil for a note."
  (org-with-point-at marker
    (let ((drawer (org-linear--log-drawer-region))
          notes)
      (when drawer
        (save-excursion
          (goto-char (car drawer))
          (while (re-search-forward org-linear--note-regexp (cdr drawer) t)
            (let ((state (match-string 2))
                  (indent (current-indentation))
                  (start (progn (forward-line 1) (point))))
              (while (and (< (point) (cdr drawer))
                          (or (looking-at-p "^[ \t]*$")
                              (> (current-indentation) indent)))
                (forward-line 1))
              (let ((text (org-linear--dedent (buffer-substring-no-properties start (point)))))
                (unless (string-empty-p text)
                  (push (cons state text) notes)))))))
      (nreverse notes))))

(defun org-linear--log-drawer-name ()
  "Return the name of the drawer that holds notes."
  (or (org-log-into-drawer) "LOGBOOK"))

(defun org-linear--log-drawer-region ()
  "Return (BEG . END) of the log drawer of the heading at point, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((limit (save-excursion (outline-next-heading) (point)))
          (name (org-linear--log-drawer-name)))
      (when (re-search-forward (format "^[ \t]*:%s:[ \t]*$" (regexp-quote name)) limit t)
        (let ((beg (1+ (line-end-position))))
          (when (re-search-forward "^[ \t]*:END:[ \t]*$" limit t)
            (cons beg (line-beginning-position))))))))

(defun org-linear--dedent (text)
  "Remove from TEXT the indentation its non-blank lines share, and trim it."
  (let* ((lines (split-string text "\n"))
         (indents (mapcar (lambda (line) (- (length line) (length (string-trim-left line))))
                          (seq-remove #'string-blank-p lines)))
         (common (if indents (apply #'min indents) 0)))
    (string-trim
     (mapconcat (lambda (line) (if (string-blank-p line) "" (substring line common)))
                lines "\n"))))

(defun org-linear--note-key (text)
  "Return TEXT with its whitespace collapsed, to recognize a note."
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))

(defun org-linear--note-text (note)
  "Return the comment text that posts NOTE, a (STATE . TEXT) pair."
  (if-let* ((state (car note)))
      (format "%s: %s" state (cdr note))
    (cdr note)))

(defun org-linear--insert-comments (marker comments base)
  "Insert COMMENTS as notes in the heading at MARKER; return the updated BASE.
A comment whose text is already a note there is only recorded."
  (let ((keys (plist-get base :note-keys))
        (ids (plist-get base :comment-ids)))
    (dolist (comment comments)
      (let ((key (org-linear--note-key (plist-get comment :text))))
        (unless (member key keys)
          (org-linear--insert-note marker comment)
          (push key keys))
        (push (plist-get comment :id) ids)))
    (plist-put (plist-put base :note-keys keys) :comment-ids ids)))

(defun org-linear--insert-note (marker comment)
  "Insert COMMENT as a note in the log drawer of the heading at MARKER."
  (org-with-point-at marker
    (let ((org-log-into-drawer (org-linear--log-drawer-name)))
      (goto-char (org-log-beginning t))
      (insert (org-linear--note-string comment)))))

(defun org-linear--note-string (comment)
  "Return the log item for COMMENT, a plist with :time, :author and :text."
  (format "- Note taken on %s (%s) \\\\\n%s\n"
          (format-time-string "[%Y-%m-%d %a %H:%M]" (plist-get comment :time))
          (plist-get comment :author)
          (replace-regexp-in-string "^" "  " (plist-get comment :text))))

(defun org-linear--comments-by-issue (data converted)
  "Return a hash table from issue ID to its new comments in DATA.
Each comment is a plist with :id, :time, :author and :text, oldest first.
CONVERTED maps conversion keys to Org text."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (comment (alist-get 'comments data))
      (when-let* ((org (gethash (cons 'comment (alist-get 'id comment)) converted)))
        (push (list :id (alist-get 'id comment)
                    :time (date-to-time (alist-get 'created_at comment))
                    :author (alist-get 'author comment)
                    :text org)
              (gethash (alist-get 'issue_id comment) table))))
    (maphash (lambda (id list)
               (puthash id (sort list (lambda (a b) (time-less-p (plist-get a :time)
                                                                 (plist-get b :time))))
                        table))
             table)
    table))

;;;; Writing to the file

(defun org-linear--set-field (marker field value task projects index)
  "Set FIELD of the heading at MARKER to VALUE.
TASK is the Linear issue, for the closing date; PROJECTS and INDEX locate
project headings."
  (pcase field
    ((or :project :milestone :parent)
     (if org-linear--placements
         (org-linear--want marker field value)
       (org-linear--move-to-project marker value projects index)))
    (_ (org-with-point-at marker
         (pcase field
           (:title (org-edit-headline value))
           (:todo (if (eq org-linear-layout 'in-place)
                      (org-linear-in-place--set-todo value task)
                    (org-linear--set-todo value (alist-get 'closed_at task))))
           (:priority (org-linear--set-priority value))
           (:tags (org-set-tags (append (seq-remove #'org-linear--file-label-tag-p value)
                                        (seq-remove
                                         (lambda (tag) (member tag (org-linear--managed-tags)))
                                         (org-get-tags nil t)))))
           (:deadline (org-linear--set-planning 'deadline value))
           (:scheduled (org-linear--set-planning 'scheduled value))
           (:body (org-linear--set-body value)))))))

(defun org-linear--set-todo (keyword closed-at)
  "Set the heading at point's TODO KEYWORD without logging or hooks.
CLOSED-AT is when the issue was closed, a time as Linear gives it, or
nil.  The CLOSED line of a done KEYWORD says that time, in local time
and to the minute (to the day when `org-log-done-with-time' is nil), so
that the closing can be placed among the other events of its day."
  (let ((org-inhibit-logging t)
        (org-log-done nil)
        (org-todo-log-states nil)
        (org-after-todo-state-change-hook nil)
        (org-trigger-hook nil)
        (org-blocker-hook nil)
        (org-enforce-todo-dependencies nil))
    (org-todo keyword)
    (if (and closed-at (member keyword org-done-keywords))
        (org-add-planning-info 'closed (date-to-time closed-at))
      (org-add-planning-info nil nil 'closed))))

(defun org-linear--set-planning (kind date)
  "Set the heading at point's KIND (deadline or scheduled) to DATE, or remove it.
Unlike `org-deadline', this leaves the CLOSED line and logs nothing."
  (if date
      (org-add-planning-info kind (date-to-time (concat date "T12:00:00")))
    (org-add-planning-info nil nil kind)))

(defun org-linear--set-priority (cookie)
  "Set the heading at point's priority to COOKIE, a string, or remove it if nil."
  (org-back-to-heading t)
  (when (looking-at org-complex-heading-regexp)
    (cond
     ((match-beginning 3)
      (let ((beg (match-beginning 3))
            (end (save-excursion (goto-char (match-end 3))
                                 (skip-chars-forward " ") (point))))
        (delete-region beg end)
        (goto-char beg)
        (when cookie (insert (format "[#%s] " cookie)))))
     (cookie
      (goto-char (if (match-end 2) (match-end 2) (match-end 1)))
      (skip-chars-forward " ")
      (insert (format "[#%s] " cookie))))))

(defun org-linear--set-body (body)
  "Replace the body of the heading at point with BODY."
  (let ((region (org-linear--body-region)))
    (delete-region (car region) (cdr region))
    (goto-char (car region))
    (unless (bolp) (insert "\n"))
    (unless (string-blank-p body)
      (insert body "\n"))))

(defun org-linear--heading-outcome ()
  "Return the outcome of the project heading at point, or nil.
It is the value of `org-linear-outcome-property'."
  (org-linear--outcome-value (org-entry-get nil org-linear-outcome-property)))

(defun org-linear--outcome-value (text)
  "Return TEXT, an outcome, trimmed, or nil when it is nil or blank."
  (and text (not (string-blank-p text)) (string-trim text)))

(defun org-linear--set-heading-outcome (outcome)
  "Set the outcome of the project heading at point to OUTCOME.
Nil removes it."
  (if outcome
      (org-entry-put nil org-linear-outcome-property outcome)
    (org-entry-delete nil org-linear-outcome-property)))

(defun org-linear--set-static-properties (marker task)
  "Set the read-only properties of the heading at MARKER from TASK."
  (org-with-point-at marker
    (dolist (prop `(("LINEAR_ID" . ,(alist-get 'identifier task))
                    ("LINEAR_UUID" . ,(alist-get 'id task))
                    ("LINEAR_URL" . ,(alist-get 'url task))))
      (unless (equal (org-entry-get nil (car prop)) (cdr prop))
        (org-entry-put nil (car prop) (cdr prop))))))

(defun org-linear--insert-task (task converted comments projects index)
  "Insert TASK as a new heading under its project heading.
CONVERTED maps conversion keys to Org text; COMMENTS are its comments;
PROJECTS and INDEX locate the project heading."
  (let* ((view (org-linear--remote-view task converted nil))
         (pos (org-linear--project-end (plist-get view :project) projects index))
         marker)
    (goto-char pos)
    (insert (org-linear--heading-string view (alist-get 'closed_at task)))
    (setq marker (org-linear--marker pos))
    (org-with-point-at marker (org-align-tags))
    (org-linear--set-static-properties marker task)
    (let ((base (append (org-linear--known-values view)
                        (list :desc-md (alist-get 'description task)
                              :edited (alist-get 'last_edited_time task)
                              :note-keys nil :comment-ids nil))))
      (setq base (org-linear--insert-comments marker comments base))
      (puthash (alist-get 'id task) base (org-linear--state-tasks)))
    (puthash (alist-get 'id task) marker (plist-get index :tasks))
    (when org-linear--placements
      (dolist (field '(:milestone :parent))
        (unless (memq (plist-get view field) '(pending unknown))
          (org-linear--want marker field (plist-get view field)))))
    (org-linear--count :pulled)))

(defun org-linear--heading-string (view closed-at &optional level)
  "Return the text of a new heading for the issue VIEW.
CLOSED-AT is when it was closed, a time as Linear gives it, or nil.
LEVEL is the heading's level, 2 by default."
  (let ((planning (string-join
                   (delq nil
                         (list (when (and closed-at (member (plist-get view :todo)
                                                            (org-linear--done-keywords)))
                                 (concat "CLOSED: " (org-linear--closed-stamp closed-at)))
                               (when (plist-get view :deadline)
                                 (format "DEADLINE: %s" (org-linear--stamp (plist-get view :deadline))))
                               (when (plist-get view :scheduled)
                                 (format "SCHEDULED: %s" (org-linear--stamp (plist-get view :scheduled))))))
                   " ")))
    (concat (make-string (or level 2) ?*) " " (plist-get view :todo) " "
            (when (plist-get view :priority) (format "[#%s] " (plist-get view :priority)))
            (plist-get view :title)
            (when (plist-get view :tags) (format " :%s:" (string-join (plist-get view :tags) ":")))
            "\n"
            (unless (string-empty-p planning) (concat planning "\n"))
            (unless (string-blank-p (plist-get view :body)) (concat (plist-get view :body) "\n")))))

(defun org-linear--closed-stamp (closed-at)
  "Return the timestamp of a CLOSED line for CLOSED-AT, a time as Linear gives it.
It is in local time, with the time of day unless `org-log-done-with-time'
is nil, as `org-linear--set-todo' writes it."
  (format-time-string (org-time-stamp-format org-log-done-with-time t)
                      (date-to-time closed-at)))

(defun org-linear--stamp (date)
  "Return an active Org timestamp for DATE, YYYY-MM-DD."
  (format-time-string "<%Y-%m-%d %a>" (date-to-time (concat date "T12:00:00"))))

(defun org-linear--done-keywords ()
  "Return the TODO keywords of closed state types."
  (delq nil (mapcar (lambda (type) (cdr (assoc type org-linear-type-keywords)))
                    '("completed" "canceled" "duplicate"))))

(defun org-linear--project-end (project projects index)
  "Return where a new issue of PROJECT goes, creating its heading if needed.
PROJECTS are the teams' projects; INDEX maps project IDs to headings."
  (org-linear--insertion-point (org-linear--project-heading project projects index)))

(defun org-linear--project-heading (project projects index)
  "Return the marker of PROJECT's heading, inserting the heading if missing.
PROJECT is an ID or nil for no project; PROJECTS are the teams' projects;
INDEX maps project IDs to headings."
  (let* ((key (or project "none"))
         (heading (gethash key (plist-get index :projects))))
    (unless heading
      (setq heading (org-linear--insert-project key projects))
      (puthash key heading (plist-get index :projects)))
    heading))

(defun org-linear--insertion-point (container)
  "Return where a heading goes as the last child of the heading at CONTAINER.
Under a project heading with milestones, an issue goes before the first
milestone, so that the project's own issues come first."
  (org-with-point-at container
    (or (and (org-linear--mirror-hierarchy-p)
             (= (org-outline-level) 1)
             (org-linear--first-milestone-child))
        (progn
          (org-end-of-subtree t t)
          (unless (bolp) (insert "\n"))
          (point)))))

(defun org-linear--first-milestone-child ()
  "Return the start of the first milestone heading among the children at point."
  (save-excursion
    (when (org-goto-first-child)
      (catch 'found
        (while t
          (when (org-linear--milestone-heading-p)
            (throw 'found (point)))
          (unless (org-get-next-sibling)
            (throw 'found nil)))))))

(defun org-linear--insert-project (key projects)
  "Insert a level-1 heading for project KEY at the end; return its marker.
KEY is a project ID or \"none\"; PROJECTS are the teams' projects."
  (goto-char (point-max))
  (unless (bolp) (insert "\n"))
  (let ((pos (point)))
    (insert "* " (or (alist-get 'title (seq-find (lambda (p) (equal (alist-get 'id p) key))
                                                 projects))
                     "No project")
            "\n:PROPERTIES:\n:LINEAR_PROJECT: " key "\n:END:\n")
    (org-linear--marker pos)))

(defun org-linear--rename-projects (projects index)
  "Rename project headings in INDEX whose project in PROJECTS was renamed."
  (dolist (project projects)
    (when-let* ((marker (gethash (alist-get 'id project) (plist-get index :projects))))
      (org-with-point-at marker
        (unless (equal (org-get-heading t t t t) (alist-get 'title project))
          (org-edit-headline (alist-get 'title project)))))))

(defun org-linear--move-to-project (marker project projects index)
  "Move the issue heading at MARKER under PROJECT's heading.
PROJECTS and INDEX locate project headings."
  (let* ((beg (marker-position marker))
         (end (org-with-point-at marker (org-end-of-subtree t t) (point)))
         (text (buffer-substring beg end)))
    (unless (string-suffix-p "\n" text) (setq text (concat text "\n")))
    (delete-region beg end)
    (let ((pos (org-linear--project-end project projects index)))
      (goto-char pos)
      (insert text)
      (set-marker marker pos))))

(defun org-linear--remove-deleted (id marker)
  "Remove the heading at MARKER of issue ID, which was deleted in Linear.
A heading that holds nothing unsent is deleted.  One that holds edits,
notes or subheadings not in Linear, which can no longer take them, moves
to `org-linear-archive-file' with all of them; with no archive file it
stays, and the sync log says so."
  (if (or (null org-linear-archive-file)
          (org-linear--holds-nothing-unsent-p id marker)
          (null (org-linear--archive-buffer marker)))
      (org-linear--remove-if-unchanged id marker "was deleted in Linear")
    (org-linear--log "Archived \"%s\": it was deleted in Linear, which cannot take its edits, notes or subheadings"
                     (org-with-point-at marker (org-get-heading t t t t)))
    (org-linear--archive-heading id marker)))

(defun org-linear--holds-nothing-unsent-p (id marker)
  "Return non-nil if the heading at MARKER of issue ID holds nothing unsent.
That is no edits or notes beyond the last sync and no subheadings."
  (let ((base (gethash id (org-linear--state-tasks))))
    (and base (org-linear--unchanged-p marker base)
         (not (org-linear--has-children-p marker)))))

(defun org-linear--remove-if-unchanged (id marker reason)
  "Delete the heading at MARKER of issue ID unless it holds anything unsent.
A heading with unsent edits or notes, or with subheadings of its own,
stays.  One that holds properties this package did not write, which
Linear does not have and a heading made again from Linear would lack,
moves to the archive instead, if there is one.  REASON, if non-nil, says
why the issue leaves, for the sync log, which names every heading that
is removed, archived or kept."
  (let ((title (org-with-point-at marker (org-get-heading t t t t)))
        (foreign (org-linear--foreign-properties marker)))
    (cond
     ((not (org-linear--holds-nothing-unsent-p id marker))
      (when reason
        (org-linear--log "Kept \"%s\": it %s, but the heading holds edits, notes or subheadings not in Linear"
                         title reason)))
     ((and foreign org-linear-archive-file (org-linear--archive-buffer marker))
      (org-linear--log "Archived \"%s\": it %s, and the heading holds properties not in Linear (%s)"
                       title (or reason "leaves") (string-join foreign ", "))
      (org-linear--archive-heading id marker))
     (t
      (when reason
        (org-linear--log "Removed \"%s\": it %s" title reason))
      (org-with-point-at marker
        (delete-region (point) (progn (org-end-of-subtree t t) (point))))
      (remhash id (org-linear--state-tasks))))))

(defun org-linear--foreign-properties (marker)
  "Return the names of the properties of the heading at MARKER that are not ours.
Ours are those whose names start with LINEAR_, and ID, which the heading
gets whenever it is made.  Any other in the heading's own drawer was
written by the user or by another package."
  (org-with-point-at marker
    (let ((block (org-get-property-block))
          names)
      (when block
        (goto-char (car block))
        (while (re-search-forward org-property-re (cdr block) t)
          (let ((name (upcase (match-string-no-properties 2))))
            (unless (or (string-prefix-p "LINEAR_" name) (equal name "ID"))
              (push name names)))))
      (nreverse names))))

(defun org-linear--archive-heading (id marker)
  "Move the heading at MARKER of issue ID to the archive.
It goes under a heading named after its project.  A heading the archive
cannot take in this sync stays for a later one."
  (when-let* ((archive (org-linear--archive-buffer marker)))
    (org-with-point-at marker
      (let ((buffer-file-name (if (org-linear--composite-p)
                                  ;; For Org's ARCHIVE_FILE: the file it is from.
                                  (org-linear--split-file-of marker)
                                buffer-file-name))
            (create-lockfiles (and create-lockfiles (not (org-linear--composite-p))))
            (org-archive-location
             (concat (org-linear--escape-percent (buffer-file-name archive))
                     "::* "
                     (org-linear--escape-percent
                      (or (car (org-get-outline-path)) "No project")))))
        (org-linear--archive-subtree)))
    (remhash id (org-linear--state-tasks))
    (unless (member id (plist-get org-linear--state :archived))
      (plist-put org-linear--state :archived
                 (cons id (plist-get org-linear--state :archived))))
    (org-linear--count :archived)))

(defun org-linear--archive-buffer (marker)
  "Return the buffer of the archive of the heading at MARKER, or nil.
Nil means no archive can take issues now: none is open for this sync or
command, or this one cannot take them."
  (when (consp org-linear--archive)
    (let* ((file (org-linear--archive-file-name marker))
           (entry (assoc file (cdr org-linear--archive))))
      (unless entry
        (setq entry (cons file (org-linear--open-archive file)))
        (setcdr org-linear--archive (cons entry (cdr org-linear--archive))))
      (cdr entry))))

(defun org-linear--save-archives ()
  "Save the archives opened by the sync or command in progress."
  (when (consp org-linear--archive)
    (dolist (entry (cdr org-linear--archive))
      (when (buffer-live-p (cdr entry))
        (org-linear--save (cdr entry))))))

(defun org-linear--open-archive (file)
  "Return a buffer visiting FILE, an archive, creating the file if missing.
Return nil, and log why, when the archive's buffer has unsaved edits or
its file changed on disk, which the sync must not overwrite."
  (let ((buffer (find-buffer-visiting file)))
    (cond
     ((and buffer (or (buffer-modified-p buffer)
                      (not (verify-visited-file-modtime buffer))))
      (org-linear--log "Not archived: %s has unsaved edits or changed on disk; save or revert it"
                       (abbreviate-file-name file))
      nil)
     (buffer)
     (t (org-linear--ensure-archive-file file)
        (find-file-noselect file)))))

(defun org-linear--archive-file-name (&optional marker)
  "Return the absolute name of the archive of the heading at MARKER.
That is `org-linear-archive-file'; in a split mirror, the archive of the
file the heading belongs to, which MARKER, or point if it is nil, says."
  (if (org-linear--split-p)
      (expand-file-name
       (string-replace "%s" (file-name-base (org-linear--split-file-of marker))
                       org-linear-archive-file)
       (org-linear--split-directory))
    (expand-file-name
     (string-replace "%s" (file-name-base org-linear-file) org-linear-archive-file)
     (file-name-directory (expand-file-name org-linear-file)))))

(defun org-linear--ensure-archive-file (file)
  "Create FILE, the archive, with a header taken from the current buffer."
  (unless (file-exists-p file)
    (let ((header (org-linear--archive-header)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert header)))))

(defun org-linear--archive-header ()
  "Return a header for a new archive of the current buffer.
It copies the buffer's TODO, priority and startup lines, so that the
archive reads the issues' keywords and cookies as the file does."
  (let ((case-fold-search t)
        (title (cadr (assoc "TITLE" (org-collect-keywords '("TITLE")))))
        lines)
    (org-with-wide-buffer
     (goto-char (point-min))
     (while (re-search-forward
             "^#\\+\\(?:\\(?:SEQ_\\|TYP_\\)?TODO\\|PRIORITIES\\|STARTUP\\):.*$" nil t)
       (push (match-string-no-properties 0) lines)))
    (concat "#+TITLE: " (or title "Linear") " (archive)\n"
            (mapconcat (lambda (line) (concat line "\n")) (nreverse lines) ""))))

(defun org-linear--escape-percent (text)
  "Return TEXT with each % doubled, for a string `format' will read."
  (string-replace "%" "%%" text))

(defun org-linear--archive-subtree ()
  "Archive the subtree at point, leaving the kill ring and clipboard alone.
The sync saves the archive itself, before the file."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (last-command nil)
        (org-archive-subtree-save-file-p nil)
        (inhibit-message t))
    (org-archive-subtree)))

(defun org-linear--unchanged-p (marker base)
  "Return non-nil if the heading at MARKER matches BASE and has no new notes."
  (let ((local (org-linear--local-view marker)))
    (and (cl-every (lambda (field) (equal (plist-get local field) (plist-get base field)))
                   (org-linear--merge-fields))
         (cl-every (lambda (note)
                     (member (org-linear--note-key (cdr note)) (plist-get base :note-keys)))
                   (org-linear--local-notes marker)))))

(defun org-linear--has-children-p (marker)
  "Return non-nil if the heading at MARKER has subheadings."
  (org-with-point-at marker
    (save-excursion (org-goto-first-child))))

;;;; Index of the file

(defun org-linear--index ()
  "Index the current buffer's headings at once.
Return the index `org-linear--index-job' describes."
  (let ((job (org-linear--index-job)))
    (while (not (plist-get job :done))
      (org-linear--index-step job))
    (plist-get job :index)))

(defconst org-linear--index-headings-per-step 100
  "Headings a step of the index reads.")

(defun org-linear--index-job ()
  "Return a new index of the current buffer, to fill with `org-linear--index-step'.
It is a plist: :index is the index, :pos where the next step starts,
:stack the headings above it and :done non-nil once it is complete.  The
index is a plist: :tasks maps issue IDs to issue heading markers,
:projects maps project IDs (or \"none\") to project heading markers,
the first heading of each, :project-duplicates holds project IDs with
more than one heading, :duplicates holds issue IDs with more than one
heading, :new lists the markers of issue headings not yet in Linear, and
:pending holds the IDs their creation was sent with.  With a hierarchy,
:milestones maps milestone IDs to milestone heading markers,
:milestone-duplicates holds milestone IDs with more than one heading, and
:new-milestones lists the markers of milestone headings not yet in Linear."
  (list :index (list :tasks (make-hash-table :test #'equal)
                     :projects (make-hash-table :test #'equal)
                     :project-duplicates (make-hash-table :test #'equal)
                     :duplicates (make-hash-table :test #'equal)
                     :new nil
                     :pending (make-hash-table :test #'equal)
                     :milestones (make-hash-table :test #'equal)
                     :milestone-duplicates (make-hash-table :test #'equal)
                     :new-milestones nil)
        :pos (point-min) :stack nil :done nil))

(defun org-linear--index-step (job)
  "Index the next headings of the current buffer into JOB.
See `org-linear--index-job'."
  (let ((index (plist-get job :index))
        (count 0))
    (goto-char (plist-get job :pos))
    (while (and (< count org-linear--index-headings-per-step)
                (re-search-forward org-outline-regexp-bol nil t))
      (if (org-linear--mirror-hierarchy-p)
          (org-linear--index-nested job)
        (org-linear--index-flat index))
      (end-of-line)
      (cl-incf count))
    (plist-put job :pos (point))
    (when (< count org-linear--index-headings-per-step)
      (plist-put index :new (nreverse (plist-get index :new)))
      (plist-put index :new-milestones (nreverse (plist-get index :new-milestones)))
      (plist-put job :done t))))

(defun org-linear--index-flat (index)
  "Add the heading at point to INDEX, where issues are level-2 headings."
  (let ((level (org-outline-level)))
    (cond
     ((= level 1) (org-linear--index-project index))
     ((= level 2)
      (let ((uuid (org-entry-get nil "LINEAR_UUID")))
        (cond
         (uuid (org-linear--index-task index uuid))
         ((and (org-get-todo-state)
               (save-excursion (org-up-heading-safe)
                               (org-entry-get nil "LINEAR_PROJECT")))
          (org-linear--index-new index))))))))

(defun org-linear--index-nested (job)
  "Add the heading at point to JOB's index, where issues nest.
A level-2 heading under a project heading is a milestone by its keyword
or its ID; a heading with an issue ID is an issue wherever it is; and a
heading with a TODO keyword is a new issue when only issue and milestone
headings come between it and its project heading."
  (let* ((index (plist-get job :index))
         (level (org-outline-level))
         (stack (seq-drop-while (lambda (entry) (>= (car entry) level))
                                (plist-get job :stack)))
         (above (car stack))
         (uuid (and (> level 1) (org-entry-get nil "LINEAR_UUID")))
         (keyword (org-get-todo-state))
         (kind (cond
                ((= level 1) (org-linear--index-project index) 'project)
                ((and (= level 2) (null uuid) (eq (nth 1 above) 'project)
                      (org-linear--milestone-heading-p))
                 (org-linear--index-milestone index)
                 'milestone)
                (uuid (org-linear--index-task index uuid) 'task)
                ((and keyword (nth 2 above)
                      (not (member keyword org-linear-milestone-keywords)))
                 (org-linear--index-new index)
                 'task)
                (t 'other)))
         (chained (if (eq kind 'project)
                      (and (org-entry-get nil "LINEAR_PROJECT") t)
                    (and (memq kind '(milestone task)) (nth 2 above) t))))
    (plist-put job :stack (cons (list level kind chained) stack))))

(defun org-linear--index-project (index)
  "Add the project heading at point to INDEX, if it has a project.
A second heading of a project already indexed leaves the first in place
and records the project among INDEX's :project-duplicates."
  (when-let* ((id (org-entry-get nil "LINEAR_PROJECT")))
    (if (gethash id (plist-get index :projects))
        (puthash id t (plist-get index :project-duplicates))
      (puthash id (org-linear--marker) (plist-get index :projects)))))

(defun org-linear--index-task (index uuid)
  "Add the heading at point, of the issue UUID, to INDEX."
  (if (gethash uuid (plist-get index :tasks))
      (puthash uuid t (plist-get index :duplicates))
    (puthash uuid (org-linear--marker) (plist-get index :tasks))))

(defun org-linear--index-new (index)
  "Add the heading at point, an issue not yet in Linear, to INDEX."
  (when-let* ((id (org-entry-get nil "LINEAR_PENDING_UUID")))
    (puthash id t (plist-get index :pending)))
  (plist-put index :new (cons (org-linear--marker) (plist-get index :new))))

(defun org-linear--index-milestone (index)
  "Add the milestone heading at point to INDEX."
  (if-let* ((id (org-entry-get nil "LINEAR_MILESTONE")))
      (if (gethash id (plist-get index :milestones))
          (puthash id t (plist-get index :milestone-duplicates))
        (puthash id (org-linear--marker) (plist-get index :milestones)))
    (plist-put index :new-milestones
               (cons (org-linear--marker) (plist-get index :new-milestones)))))

(defun org-linear--milestone-heading-p ()
  "Return non-nil if the heading at point, under a project, is a milestone.
It is if it is a level-2 heading with a milestone's ID, or a keyword of
`org-linear-milestone-keywords', and no issue."
  (and (= (org-outline-level) 2)
       (not (org-entry-get nil "LINEAR_UUID"))
       (or (org-entry-get nil "LINEAR_MILESTONE")
           (org-entry-get nil "LINEAR_PENDING_MILESTONE")
           (member (org-get-todo-state) org-linear-milestone-keywords))
       t))

;;;; Milestones and sub-issues in the mirror layout

(defun org-linear--tree-relations ()
  "Return the relations the place of the issue heading at point shows.
A plist: :project is the ID of the project heading it is under, :milestone
that of the milestone heading it is under, and :parent that of the
nearest issue heading above it, or else its LINEAR_PARENT property, which
the sync keeps for a sub-issue that cannot sit under its parent.  A
heading not yet in Linear stands as `pending'."
  (save-excursion
    (org-back-to-heading t)
    (let ((own (org-entry-get nil "LINEAR_PARENT"))
          project milestone parent)
      (while (org-up-heading-safe)
        (cond
         ((= (org-outline-level) 1)
          (setq project (org-linear--heading-project-id)))
         ((org-linear--milestone-heading-p)
          (setq milestone (or (org-entry-get nil "LINEAR_MILESTONE") 'pending)))
         ((and (null parent) (org-linear--task-heading-p))
          (setq parent (or (org-entry-get nil "LINEAR_UUID") 'pending)))))
      (list :project project :milestone milestone
            :parent (or parent (and own (not (string-empty-p own)) own))))))

(defun org-linear--heading-project-id ()
  "Return the Linear project ID of the project heading at point, or nil."
  (let ((id (org-entry-get nil "LINEAR_PROJECT")))
    (unless (member id '(nil "" "none")) id)))

(defun org-linear--task-heading-p ()
  "Return non-nil if the heading at point, below level 1, is an issue's.
It is if it has an issue ID, or a TODO keyword other than a milestone's."
  (and (> (org-outline-level) 1)
       (or (org-entry-get nil "LINEAR_UUID")
           (let ((keyword (org-get-todo-state)))
             (and keyword (not (member keyword org-linear-milestone-keywords)))))
       t))

(defun org-linear--want (marker field value)
  "Record that the issue heading at MARKER must show VALUE as its relation FIELD."
  (puthash marker (plist-put (gethash marker org-linear--placements) field value)
           org-linear--placements))

(defun org-linear--pin (marker)
  "Record that the heading at MARKER keeps the relations its place shows now.
Relations already recorded for it stay."
  (puthash marker (org-linear--wanted marker) org-linear--placements))

(defun org-linear--wanted (marker)
  "Return the relations the heading at MARKER must show.
Those recorded for it, and for the others those its place shows now."
  (let ((wanted (copy-sequence (gethash marker org-linear--placements)))
        (current (org-with-point-at marker (org-linear--tree-relations))))
    (dolist (field '(:project :milestone :parent) wanted)
      (unless (plist-member wanted field)
        (setq wanted (plist-put wanted field (plist-get current field)))))))

(defun org-linear--free-descendants (marker)
  "Mark the issues under the heading at MARKER to be placed on their own.
The heading leaves the file, so they keep their relations elsewhere."
  (mapc #'org-linear--pin (org-linear--descendant-issues marker)))

(defun org-linear--descendant-issues (marker)
  "Return the markers of the issue headings under the heading at MARKER.
Only issues in the index the sync applies count."
  (let ((tasks (plist-get org-linear--apply-index :tasks))
        markers)
    (org-with-point-at marker
      (let ((end (save-excursion (org-end-of-subtree t t) (point))))
        (end-of-line)
        (while (re-search-forward org-outline-regexp-bol end t)
          (when-let* ((uuid (org-entry-get nil "LINEAR_UUID"))
                      (child (gethash uuid tasks)))
            (push child markers))
          (end-of-line))))
    (nreverse markers)))

(defun org-linear--place-all (index projects)
  "Move each issue heading the sync recorded to where its relations put it.
A heading moves under its parent's heading when the two share project
and milestone; otherwise under its milestone's heading or its project's,
with its parent in LINEAR_PARENT.  The issues under a heading that moves
are placed again in turn.  INDEX locates headings; PROJECTS are the
teams' projects."
  (let ((queue (hash-table-keys org-linear--placements))
        (rounds 0))
    (while (and queue (< rounds 5))
      (setq queue (apply #'append
                         (mapcar (lambda (marker) (org-linear--place marker index projects))
                                 (sort queue #'<))))
      (cl-incf rounds))
    (dolist (marker queue)
      (org-linear--log "Not placed: \"%s\" kept moving; check its relations in Linear"
                       (org-with-point-at marker (org-get-heading t t t t))))))

(defun org-linear--place (marker index projects)
  "Move the issue heading at MARKER to where its relations put it.
Return the markers of the issues under it, which must be placed again,
when it moved.  A heading that leaves the file, or whose relations wait
for a heading not yet in Linear, stays.  INDEX and PROJECTS are as in
`org-linear--place-all'."
  (unless (org-linear--leaving-p marker)
    (let ((target (org-linear--destination marker (org-linear--wanted marker) index projects)))
      (cond
       ((null target) nil)
       ((org-linear--placed-p marker target)
        (org-linear--set-flat-parent marker (nth 2 target))
        nil)
       (t
        (let ((children (org-linear--descendant-issues marker)))
          (mapc #'org-linear--pin children)
          (org-linear--move-subtree marker (nth 0 target) (nth 1 target) index)
          (org-linear--set-flat-parent marker (nth 2 target))
          children))))))

(defun org-linear--leaving-p (marker)
  "Return non-nil if the issue heading at MARKER leaves the file in this sync."
  (when-let* ((uuid (org-entry-get marker "LINEAR_UUID")))
    (and (assoc uuid org-linear--removals) t)))

(defun org-linear--destination (marker wanted index projects)
  "Return where the issue heading at MARKER goes to show the relations WANTED.
That is (CONTAINER LEVEL PARENT): the marker of the heading it goes
under, its level there and the parent it keeps in LINEAR_PARENT.  Return
nil when it must stay: a relation waits for a heading not yet in Linear,
or its milestone has no heading.  INDEX and PROJECTS are as in
`org-linear--place-all'."
  (let* ((project (plist-get wanted :project))
         (milestone (plist-get wanted :milestone))
         (parent (plist-get wanted :parent))
         (parent-heading (and (stringp parent) (gethash parent (plist-get index :tasks))))
         (milestone-heading (and (stringp milestone)
                                 (gethash milestone (plist-get index :milestones)))))
    (cond
     ((or (memq milestone '(pending unknown)) (eq parent 'pending)) nil)
     ((and parent-heading (org-linear--can-nest-p marker parent-heading project milestone))
      (list parent-heading (1+ (org-with-point-at parent-heading (org-outline-level))) nil))
     ((and milestone (not milestone-heading))
      (org-linear--log "Not placed: no heading for the milestone of \"%s\""
                       (org-with-point-at marker (org-get-heading t t t t)))
      nil)
     (milestone-heading (list milestone-heading 3 parent))
     (t (list (org-linear--project-heading project projects index) 2 parent)))))

(defun org-linear--can-nest-p (marker parent-heading project milestone)
  "Return non-nil if the heading at MARKER can sit under PARENT-HEADING.
It can if that heading stays in the file, lies outside its own subtree,
and shows the same PROJECT and MILESTONE."
  (and (not (org-linear--leaving-p parent-heading))
       (not (org-linear--within-p parent-heading marker))
       (let ((relations (org-with-point-at parent-heading (org-linear--tree-relations))))
         (and (equal (plist-get relations :project) project)
              (equal (plist-get relations :milestone) milestone)))))

(defun org-linear--within-p (marker ancestor)
  "Return non-nil if MARKER is in the subtree of the heading at ANCESTOR."
  (and (eq (marker-buffer marker) (marker-buffer ancestor))
       (>= marker ancestor)
       (< marker (org-with-point-at ancestor (org-end-of-subtree t t) (point)))))

(defun org-linear--placed-p (marker target)
  "Return non-nil if the heading at MARKER already sits where TARGET says.
TARGET is as `org-linear--destination' returns it."
  (org-with-point-at marker
    (and (= (org-outline-level) (nth 1 target))
         (save-excursion
           (and (org-up-heading-safe)
                (= (point) (marker-position (nth 0 target))))))))

(defun org-linear--drop-nested-flat-parent (marker)
  "Remove LINEAR_PARENT from the heading at MARKER if it sits under an issue.
Its place then shows its parent, as when you move it under its parent."
  (when (org-entry-get marker "LINEAR_PARENT")
    (org-with-point-at marker
      (when (save-excursion
              (catch 'found
                (while (org-up-heading-safe)
                  (when (org-linear--task-heading-p) (throw 'found t)))))
        (org-entry-delete nil "LINEAR_PARENT")))))

(defun org-linear--set-flat-parent (marker parent)
  "Keep PARENT, an issue ID or nil, as the LINEAR_PARENT of the heading at MARKER."
  (unless (equal (org-entry-get marker "LINEAR_PARENT") parent)
    (if parent
        (org-entry-put marker "LINEAR_PARENT" parent)
      (org-entry-delete marker "LINEAR_PARENT"))))

(defun org-linear--move-subtree (marker container level index)
  "Move the subtree at MARKER under the heading at CONTAINER, at LEVEL.
Its headings' levels shift to fit, and the markers of INDEX inside it
move with it."
  (let* ((beg (marker-position marker))
         (end (org-with-point-at marker (org-end-of-subtree t t) (point)))
         (old-level (org-with-point-at marker (org-outline-level)))
         (inside (org-linear--markers-within beg end index))
         (text (buffer-substring-no-properties beg end)))
    (unless (string-suffix-p "\n" text)
      (setq text (concat text "\n")))
    (delete-region beg end)
    (let ((pos (org-linear--insertion-point container))
          (shifted (org-linear--shift-levels text (- level old-level) inside)))
      (goto-char pos)
      (insert (car shifted))
      (set-marker marker pos)
      (pcase-dolist (`(,inner . ,offset) (cdr shifted))
        (set-marker inner (+ pos offset))))))

(defun org-linear--markers-within (beg end index)
  "Return (MARKER . OFFSET) for the heading markers of INDEX after BEG, before END.
OFFSET is the marker's distance from BEG."
  (let (inside)
    (dolist (marker (append (hash-table-values (plist-get index :tasks))
                            (plist-get index :new)))
      (when (and (markerp marker) (> marker beg) (< marker end))
        (push (cons marker (- marker beg)) inside)))
    inside))

(defun org-linear--shift-levels (text delta offsets)
  "Return TEXT with each heading DELTA levels deeper, and OFFSETS updated.
OFFSETS is a list of (MARKER . OFFSET) into TEXT, each at the start of a
heading; the result is (NEW-TEXT . NEW-OFFSETS)."
  (if (= delta 0)
      (cons text offsets)
    (let ((starts nil)
          (start 0))
      (while (string-match "^\\*+ " text start)
        (push (match-beginning 0) starts)
        (setq start (match-end 0)))
      (cons (replace-regexp-in-string
             "^\\*+ " (lambda (stars) (concat (make-string (+ (length stars) -1 delta) ?*) " "))
             text t t)
            (mapcar (lambda (pair)
                      (cons (car pair)
                            (+ (cdr pair)
                               (* delta (cl-count-if (lambda (s) (< s (cdr pair))) starts)))))
                    offsets)))))

(defun org-linear--run-removals (index)
  "Remove the headings recorded in `org-linear--removals', deepest last first.
A heading goes after the sub-issues under it that leave too, and stays
if any issue is still under it: one the sync could not move out, or one
that stays for its unsent edits.  INDEX locates headings."
  (let ((removals (seq-filter (lambda (removal) (gethash (car removal) (plist-get index :tasks)))
                              org-linear--removals)))
    (dolist (removal (sort removals (lambda (a b)
                                      (> (gethash (car a) (plist-get index :tasks))
                                         (gethash (car b) (plist-get index :tasks))))))
      (let ((marker (gethash (car removal) (plist-get index :tasks))))
        (if (org-linear--descendant-issues marker)
            (org-linear--log "Kept \"%s\": issues are still under it"
                             (org-with-point-at marker (org-get-heading t t t t)))
          (funcall (cdr removal)))))))

(defun org-linear--apply-milestones (data converted index projects)
  "Apply DATA's milestones to the current buffer and return the edits to send.
A milestone without a heading gets one under its project's heading.
CONVERTED maps conversion keys to Org text; INDEX locates headings;
PROJECTS are the teams' projects."
  (let (ops)
    (dolist (milestone (alist-get 'milestones data))
      (let* ((id (plist-get milestone :id))
             (marker (gethash id (plist-get index :milestones))))
        (cond
         ((gethash id (plist-get index :milestone-duplicates))
          (org-linear--log "Not synced: the milestone \"%s\" has more than one heading; delete the copies"
                           (plist-get milestone :title)))
         (marker (setq ops (nconc ops (org-linear--merge-milestone milestone converted marker))))
         (t (org-linear--insert-milestone milestone converted index projects)))))
    ops))

(defun org-linear--milestone-view (marker)
  "Return the milestone heading at MARKER as Org field values."
  (org-with-point-at marker
    (list :title (substring-no-properties (org-get-heading t t t t))
          :deadline (org-linear--planning-date "DEADLINE")
          :body (org-linear--body))))

(defun org-linear--merge-milestone (milestone converted marker)
  "Merge MILESTONE with its heading at MARKER; return the edits to send.
Its name, target date and description merge three-way as an issue's
fields do.  CONVERTED maps conversion keys to Org text."
  (let* ((id (plist-get milestone :id))
         (stored (gethash id (org-linear--state-objects)))
         (local (org-linear--milestone-view marker))
         (remote (org-linear-in-place--object-remote-view milestone converted stored nil))
         (base (or stored (append (copy-sequence local) (list :kind 'milestone))))
         (named `((identifier . ,(format "milestone \"%s\"" (plist-get local :title)))))
         (merged (org-linear--merge-object-fields
                  '(:title :deadline :body) local remote base named
                  (lambda (field value) (org-linear--set-milestone-field marker field value))))
         (new-base (car merged))
         (pushed (cdr merged)))
    (setq new-base (plist-put new-base :desc-md (plist-get milestone :md)))
    (puthash id (plist-put new-base :edited (plist-get milestone :edited))
             (org-linear--state-objects))
    (when pushed
      (let ((op (list :type 'object-update :kind 'milestone :id id
                      :fields pushed :title (plist-get local :title))))
        (if (member (org-linear--op-signature op) (plist-get new-base :rejected))
            (progn (org-linear--log "Not sent again: Linear refused this edit of the milestone \"%s\""
                                    (plist-get local :title))
                   nil)
          (list op))))))

(defun org-linear--merge-object-fields (fields local remote base named set)
  "Merge FIELDS of an object three-way; return (NEW-BASE . PUSHED).
LOCAL, REMOTE and BASE are plists of the Org, Linear and last-synced
values.  A field changed on one side takes that side's value, and
`org-linear-conflict-winner' decides when both changed, logging the
loser under NAMED, an alist naming the object.  SET is called with a
field and Linear's value to write it into Org.  NEW-BASE is BASE with
the merged values; PUSHED lists (FIELD . VALUE) to send, in order."
  (let ((new-base (copy-sequence base))
        pushed)
    (dolist (field fields)
      (let ((l (plist-get local field))
            (r (plist-get remote field))
            (b (plist-get base field)))
        (cond
         ((equal l r) (setq new-base (plist-put new-base field r)))
         ((equal l b)
          (funcall set field r)
          (org-linear--count :pulled)
          (setq new-base (plist-put new-base field r)))
         ((equal r b) (push (cons field l) pushed))
         ((eq org-linear-conflict-winner 'org)
          (org-linear--conflict named field r l)
          (push (cons field l) pushed))
         (t
          (funcall set field r)
          (org-linear--conflict named field l r)
          (setq new-base (plist-put new-base field r))))))
    (cons new-base (nreverse pushed))))

(defun org-linear--merge-projects (projects index)
  "Merge the outcome and target date of PROJECTS with their headings in INDEX.
Return the edits to send.  The outcome is the heading's
`org-linear-outcome-property' and the target date its DEADLINE; they
merge three-way as a milestone's fields do, the last synced values kept
in the state's objects.  A project with more than one heading is not
merged, since its headings may disagree: one without the outcome would
clear Linear's summary."
  (let (edits)
    (dolist (project projects)
      (let ((id (alist-get 'id project)))
        (if (gethash id (plist-get index :project-duplicates))
            (org-linear--log "Not synced: the project \"%s\" has more than one heading; merge them into one"
                             (alist-get 'title project))
          (when-let* ((marker (gethash id (plist-get index :projects)))
                      (edit (org-linear--merge-project project marker)))
            (push edit edits)))))
    (nreverse edits)))

(defun org-linear--merge-project (project marker)
  "Merge PROJECT with its heading at MARKER; return the edit to send, or nil."
  (let* ((id (alist-get 'id project))
         (title (alist-get 'title project))
         (local (org-with-point-at marker
                  (list :outcome (org-linear--heading-outcome)
                        :deadline (org-linear--planning-date "DEADLINE"))))
         (remote (list :outcome (alist-get 'outcome project)
                       :deadline (alist-get 'deadline project)))
         (stored (gethash id (org-linear--state-objects)))
         (base (or stored (append (copy-sequence local) (list :kind 'project))))
         (merged (org-linear--merge-object-fields
                  '(:outcome :deadline) local remote base
                  `((identifier . ,(format "project \"%s\"" title)))
                  (lambda (field value)
                    (org-with-point-at marker
                      (pcase field
                        (:outcome (org-linear--set-heading-outcome value))
                        (:deadline (org-linear--set-planning 'deadline value)))))))
         (new-base (plist-put (car merged) :edited (alist-get 'edited project)))
         (edit (and (cdr merged)
                    (list :type 'object-update :kind 'project :id id
                          :fields (cdr merged) :title title))))
    (puthash id new-base (org-linear--state-objects))
    (cond
     ((null edit) nil)
     ((member (org-linear--op-signature edit) (plist-get new-base :rejected))
      (org-linear--log "Not sent again: Linear refused this edit of the project \"%s\"" title)
      nil)
     (t (require 'org-linear-in-place)
        edit))))

(defun org-linear--set-milestone-field (marker field value)
  "Set FIELD of the milestone heading at MARKER to VALUE."
  (org-with-point-at marker
    (pcase field
      (:title (org-edit-headline value))
      (:deadline (org-linear--set-planning 'deadline value))
      (:body (org-linear--set-body value)))))

(defun org-linear--insert-milestone (milestone converted index projects)
  "Insert a heading for MILESTONE at the end of its project's heading.
CONVERTED maps conversion keys to Org text; INDEX locates headings;
PROJECTS are the teams' projects."
  (let* ((id (plist-get milestone :id))
         (stored (gethash id (org-linear--state-objects)))
         (view (list :title (plist-get milestone :title)
                     :deadline (plist-get milestone :deadline)
                     :body (or (gethash (cons 'desc id) converted) (plist-get stored :body) "")))
         (project (org-linear--project-heading (plist-get milestone :project) projects index))
         (pos (org-with-point-at project
                (org-end-of-subtree t t)
                (unless (bolp) (insert "\n"))
                (point))))
    (goto-char pos)
    (insert "** " (car org-linear-milestone-keywords) " " (plist-get view :title) "\n"
            (if (plist-get view :deadline)
                (format "DEADLINE: %s\n" (org-linear--stamp (plist-get view :deadline)))
              "")
            ":PROPERTIES:\n:LINEAR_MILESTONE: " id "\n:END:\n"
            (if (string-blank-p (plist-get view :body)) "" (concat (plist-get view :body) "\n")))
    (puthash id (org-linear--marker pos) (plist-get index :milestones))
    (puthash id (append view (list :kind 'milestone :desc-md (plist-get milestone :md)
                                   :edited (plist-get milestone :edited)))
             (org-linear--state-objects))
    (org-linear--count :pulled)))

(defun org-linear--remove-vanished-milestones (data index)
  "Remove the headings of milestones that INDEX has and DATA no longer does.
They were deleted in Linear.  A heading that holds anything not in
Linear, edits or subheadings, stays as a plain heading, without its
keyword and ID, so that it is not created again."
  (let ((fetched (make-hash-table :test #'equal)))
    (dolist (milestone (alist-get 'milestones data))
      (puthash (plist-get milestone :id) t fetched))
    (maphash
     (lambda (id marker)
       (unless (gethash id fetched)
         (let ((base (gethash id (org-linear--state-objects)))
               (local (org-linear--milestone-view marker)))
           (if (and base
                    (cl-every (lambda (field) (equal (plist-get local field) (plist-get base field)))
                              '(:title :deadline :body))
                    (not (org-linear--has-children-p marker)))
               (org-with-point-at marker
                 (delete-region (point) (progn (org-end-of-subtree t t) (point))))
             (org-with-point-at marker
               (org-linear--set-todo 'none nil)
               (org-entry-delete nil "LINEAR_MILESTONE"))
             (org-linear--log "Kept \"%s\" as a plain heading: its milestone was deleted in Linear, which cannot take its edits or subheadings"
                              (plist-get local :title)))
           (remhash id (org-linear--state-objects)))))
     (plist-get index :milestones))))

(defun org-linear--milestone-creation-ops (index)
  "Return edits that create a Linear milestone for each new milestone heading.
INDEX lists them; each needs a project heading with a project above it."
  (let (ops)
    (dolist (marker (plist-get index :new-milestones))
      (let* ((project (org-with-point-at marker
                        (save-excursion (org-up-heading-safe) (org-linear--heading-project-id))))
             (view (org-linear--milestone-view marker))
             (op (list :type 'milestone-add :marker marker :view view :project project
                       :pending (org-entry-get marker "LINEAR_PENDING_MILESTONE"))))
        (cond
         ((null project)
          (org-linear--log "Not created: the milestone \"%s\" needs a project heading with a project"
                           (plist-get view :title)))
         ((member (org-linear--op-signature op) (plist-get org-linear--state :rejected-adds))
          (org-linear--log "Not created again: Linear refused the milestone \"%s\"; change it to retry"
                           (plist-get view :title)))
         (t (push op ops)))))
    (nreverse ops)))

(defun org-linear--run-milestone-add (op next)
  "Create the Linear milestone of OP, link its heading, then call NEXT.
As with an issue, its ID is chosen here and kept on the heading, as
LINEAR_PENDING_MILESTONE, until Linear confirms it, so that a creation
whose answer was lost is found instead of repeated."
  (if-let* ((pending (plist-get op :pending)))
      (org-linear-in-place--fetch-object-chunks
       (list (list pending)) nil
       (lambda (objects)
         (if-let* ((found (seq-find (lambda (object) (eq (plist-get object :kind) 'milestone))
                                    objects)))
             (progn (org-linear--link-milestone op found pending) (funcall next))
           (org-linear--create-milestone op pending next))))
    (let ((id (org-id-uuid))
          (marker (plist-get op :marker)))
      (org-linear--edit-and-maybe-save
       (marker-buffer marker)
       (lambda () (org-entry-put marker "LINEAR_PENDING_MILESTONE" id)))
      (org-linear--create-milestone op id next))))

(defun org-linear--create-milestone (op id next)
  "Create the milestone of OP with ID in Linear, then call NEXT."
  (let ((create (list :kind 'milestone :pending id :view (plist-get op :view)
                      :relations (list :project (plist-get op :project)))))
    (org-linear--org-to-md
     (plist-get (plist-get op :view) :body)
     (lambda (md)
       (org-linear--graphql
        (org-linear-in-place--mutation 'milestone 'create)
        `((input . ,(org-linear-in-place--create-input create md)))
        (lambda (data)
          (org-linear--link-milestone
           op (org-linear-in-place--object
               'milestone (org-linear-in-place--payload 'milestone :create data))
           id)
          (funcall next))
        (org-linear--rejected-handler op next))))))

(defun org-linear--link-milestone (op object pending)
  "Record OBJECT, the milestone created for OP, and link its heading.
The heading is found by PENDING, the ID it was created with.  The sync
runs again, to send the milestone of the issues moved under the heading."
  (let ((id (plist-get object :id))
        (buffer (marker-buffer (plist-get op :marker))))
    (puthash id (append (copy-sequence (plist-get op :view))
                        (list :kind 'milestone :desc-md (plist-get object :md)
                              :edited (plist-get object :edited)))
             (org-linear--state-objects))
    (org-linear--edit-and-maybe-save
     buffer
     (lambda ()
       (if-let* ((pos (org-find-property "LINEAR_PENDING_MILESTONE" pending)))
           (progn
             (org-entry-put pos "LINEAR_MILESTONE" id)
             (org-entry-delete pos "LINEAR_PENDING_MILESTONE"))
         (org-linear--log "Created the milestone \"%s\", but its heading is gone; the next sync adds it again"
                          (plist-get object :title)))))
    (org-linear--save-state)
    (org-linear--count :created)
    (setq org-linear--rerun t)))

(defun org-linear--added-relations (op)
  "Return the relations a new issue of OP is created with, a plist.
They are those its heading's place shows now, :milestone and :parent,
when those headings are in Linear; in the mirror layout with a
hierarchy only."
  (when-let* ((marker (and (org-linear--mirror-hierarchy-p) (plist-get op :marker)))
              (buffer (and (markerp marker) (marker-buffer marker))))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (when-let* ((heading (org-linear--created-heading
                             marker (plist-get (plist-get op :view) :title))))
         (let ((relations (org-with-point-at heading (org-linear--tree-relations))))
           (list :milestone (and (stringp (plist-get relations :milestone))
                                 (plist-get relations :milestone))
                 :parent (and (stringp (plist-get relations :parent))
                              (plist-get relations :parent)))))))))

(defun org-linear--marker (&optional pos)
  "Return a marker at POS, or the current heading, that text inserted there pushes.
Text inserted where a heading starts belongs before that heading."
  (copy-marker (or pos (save-excursion (org-back-to-heading t) (point))) t))

(defun org-linear--in-scope-p (task)
  "Return non-nil if TASK belongs in the file.
Open issues do, and closed ones for `org-linear-closed-retention-days'."
  (and (not (eq (alist-get 'trashed task) t))
       (or (not (eq (alist-get 'closed task) t))
           (let ((completed (alist-get 'completed task)))
             (and completed
                  (> org-linear-closed-retention-days 0)
                  (<= (- (time-to-days nil)
                         (time-to-days (date-to-time (concat completed "T12:00:00"))))
                      org-linear-closed-retention-days))))))

;;;; Files and state

(defun org-linear--ensure-file ()
  "Create `org-linear-file' with its header if missing; return its name."
  (unless (file-exists-p org-linear-file)
    (make-directory (file-name-directory org-linear-file) t)
    (with-temp-file org-linear-file (insert org-linear-file-header)))
  org-linear-file)

(defun org-linear--buffer ()
  "Return the buffer the mirror layout syncs.
That is a buffer visiting `org-linear-file', which is created if needed,
or for a split mirror the buffer built from its files."
  (if (org-linear--split-p)
      (org-linear--split-buffer)
    (let ((file (org-linear--ensure-file)))
      (or (find-buffer-visiting file)
          (find-file-noselect file)))))

(defun org-linear--save (buffer)
  "Save BUFFER, if it changed, quietly and without triggering a sync.
The buffer built from a split mirror's files is written back to them."
  (with-current-buffer buffer
    (when (buffer-modified-p)
      (let ((org-linear--saving t)
            (inhibit-message t))
        (if (org-linear--composite-p)
            (org-linear--split-write)
          (save-buffer))))))

(defun org-linear--save-and-sync ()
  "Save the current buffer, a mirror's, as the user would, and so sync it.
The buffer built from a split mirror's files is written back to them,
and a sync follows, as it follows a save of a mirrored file."
  (if (org-linear--composite-p)
      (progn (org-linear--save (current-buffer))
             (run-with-idle-timer 0.5 nil (org-linear--bound #'org-linear-sync)))
    (save-buffer)))

(defun org-linear--mirror-files ()
  "Return the files of the mirror layout: `org-linear-file' or the split files."
  (if (org-linear--split-p)
      (org-linear--split-files)
    (list (org-linear--ensure-file))))

(defun org-linear--mirror-buffers ()
  "Return the live buffers that visit the files of the mirror layout."
  (delq nil (mapcar #'find-buffer-visiting
                    (if (org-linear--split-p)
                        (org-linear--split-files)
                      (list org-linear-file)))))

;;;; Split mirror

;; With `org-linear-project-files-directory' set, the mirror layout keeps
;; each top-level heading in a file of its own.  A sync, and any command
;; that works on the whole mirror, works on one buffer built from those
;; files, which visits none of them, so that the rest of the mirror layout
;; is the same either way.  Saving that buffer writes each top-level
;; heading back to its file.  A file changed meanwhile, in its buffer or on
;; disk, gets the changes merged in, three ways, with git merge-file.

(defvar-local org-linear--split-sources nil
  "In the buffer built from a split mirror, the files it was built from.
A list of plists, one per file: :file, its name; :preamble, the text
before its first heading; :text, its whole text when it was last read or
written; :stamp, its modification time and size then, or nil to have the
buffer built again; and :keys, the keys of its top-level headings (see
`org-linear--split-key').")

(defun org-linear--split-p ()
  "Return non-nil if the profile in effect mirrors into a file per project."
  (and (not (eq org-linear-layout 'in-place))
       org-linear-project-files-directory
       t))

(defun org-linear--composite-p ()
  "Return non-nil if the current buffer is one built from a split mirror."
  (and (local-variable-p 'org-linear--split-sources) t))

(defun org-linear--split-directory ()
  "Return the directory of the split mirror, as a directory name."
  (file-name-as-directory (expand-file-name org-linear-project-files-directory)))

(defun org-linear--split-files ()
  "Return the files of the split mirror, sorted.
They are the Org files directly in its directory, except archives."
  (let ((directory (org-linear--split-directory)))
    (when (file-directory-p directory)
      (seq-filter #'org-linear--split-file-p
                  (directory-files directory t "\\`[^.#].*\\.org\\'")))))

(defun org-linear--split-file-p (file)
  "Return non-nil if FILE is one of the split mirror's files.
That is an Org file directly in its directory that is not an archive."
  (and file
       (string-suffix-p ".org" file)
       (not (string-prefix-p "." (file-name-nondirectory file)))
       (equal (file-name-directory (expand-file-name file))
              (org-linear--split-directory))
       (not (file-directory-p file))
       (not (org-linear--split-archive-p file))))

(defun org-linear--split-archive-p (file)
  "Return non-nil if FILE has the name of an archive of the split mirror."
  (and org-linear-archive-file
       (let ((pattern (expand-file-name org-linear-archive-file
                                        (org-linear--split-directory))))
         (string-match-p (concat "\\`"
                                 (string-replace "%s" ".+" (regexp-quote pattern))
                                 "\\'")
                         (expand-file-name file)))))

(defun org-linear--split-buffer (&optional refresh)
  "Return the buffer built from the split mirror's files.
It is built again if any of the files has changed since it was last
built or written back, unless a sync is using it; with REFRESH, as when
a sync starts, even then."
  (let* ((name (format " *org-linear: %s*" (or org-linear--profile "default")))
         (buffer (get-buffer name)))
    (if (and buffer
             (or (and org-linear--busy (not refresh))
                 (not (org-linear--split-stale-p buffer))))
        buffer
      (when buffer
        (kill-buffer buffer))
      (org-linear--split-build (get-buffer-create name)))))

(defun org-linear--split-stale-p (buffer)
  "Return non-nil if BUFFER no longer matches the split mirror's files.
That is when a file was added or removed, has unsaved edits, or changed
on disk since BUFFER last read or wrote it."
  (with-current-buffer buffer
    (let ((sources org-linear--split-sources))
      (or (not (equal (mapcar (lambda (source) (plist-get source :file)) sources)
                      (org-linear--split-files)))
          (seq-some (lambda (source)
                      (let* ((file (plist-get source :file))
                             (visiting (find-buffer-visiting file)))
                        (or (null (plist-get source :stamp))
                            (and visiting (buffer-modified-p visiting))
                            (not (equal (plist-get source :stamp)
                                        (org-linear--split-stamp file))))))
                    sources)))))

(defun org-linear--split-stamp (file)
  "Return the modification time and size of FILE, or nil if it is missing."
  (when-let* ((attributes (file-attributes file)))
    (cons (file-attribute-modification-time attributes)
          (file-attribute-size attributes))))

(defun org-linear--split-build (buffer)
  "Fill BUFFER with the split mirror's files and return it.
The header is `org-linear-file-header'; then comes each file's text from
its first heading on."
  (let ((org-mode-hook nil)
        sources starts)
    (with-current-buffer buffer
      (erase-buffer)
      (insert org-linear-file-header)
      (unless (bolp) (insert "\n"))
      (dolist (file (org-linear--split-files))
        (let* ((text (org-linear--split-read file))
               (body (org-linear--split-body-start text)))
          (push (cons (point) file) starts)
          (insert (substring text body))
          (unless (bolp) (insert "\n"))
          (push (list :file file :preamble (substring text 0 body) :text text
                      :stamp (org-linear--split-stamp file))
                sources)))
      (org-mode)
      (setq org-linear--split-sources (nreverse sources))
      (org-linear--split-record-keys starts)
      (set-buffer-modified-p nil)
      (setq buffer-undo-list t))
    buffer))

(defun org-linear--split-read (file)
  "Return the text of FILE on disk."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun org-linear--split-body-start (text)
  "Return the position in TEXT, from 0, where its first heading starts."
  (let ((case-fold-search nil))
    (or (string-match "^\\*+ " text) (length text))))

(defun org-linear--split-record-keys (starts)
  "Record in the current buffer which file each top-level heading came from.
STARTS is a list of (POSITION . FILE), the position where each file's
text starts, latest first."
  (org-with-wide-buffer
   (goto-char (point-min))
   (while (re-search-forward "^\\* " nil t)
     (let* ((pos (match-beginning 0))
            (file (cdr (seq-find (lambda (start) (<= (car start) pos)) starts)))
            (source (seq-find (lambda (source) (equal (plist-get source :file) file))
                              org-linear--split-sources)))
       (when source
         (plist-put source :keys (append (plist-get source :keys)
                                         (list (save-excursion
                                                 (goto-char pos)
                                                 (org-linear--split-key))))))
       (end-of-line)))))

(defun org-linear--split-key ()
  "Return the key of the top-level heading at point.
It is the project ID for a project's heading, and the title otherwise."
  (or (org-entry-get nil "LINEAR_PROJECT")
      (concat "title:" (org-get-heading t t t t))))

(defun org-linear--split-file-of (&optional marker)
  "Return the file of the split mirror the heading at MARKER belongs to.
MARKER nil means point.  In a buffer built from the files, that is the
file of its top-level heading, or the file it will get."
  (let ((buffer (if marker (marker-buffer marker) (current-buffer))))
    (with-current-buffer buffer
      (if (not (org-linear--composite-p))
          (expand-file-name buffer-file-name)
        (org-with-wide-buffer
         (goto-char (or marker (point)))
         (org-back-to-heading t)
         (while (org-up-heading-safe))
         (let ((key (org-linear--split-key)))
           (or (org-linear--split-source-for key)
               (org-linear--split-new-file (org-linear--split-reserved)))))))))

(defun org-linear--split-source-for (key)
  "Return the file that holds the top-level heading with KEY, or nil."
  (plist-get (seq-find (lambda (source) (member key (plist-get source :keys)))
                       org-linear--split-sources)
             :file))

(defun org-linear--split-reserved ()
  "Return the names of the files the split mirror has now."
  (mapcar (lambda (source) (plist-get source :file)) org-linear--split-sources))

(defun org-linear--split-new-file (taken)
  "Return a file name for the top-level heading at point, which has none yet.
It is the name `org-linear-project-files-directory' describes, with a
number added if needed to make it differ from the names in TAKEN and
from the files that exist.  Only a project's heading is named after its
directory: \"No project\" is named after its title, whatever directory
it names."
  (let* ((directory (and org-linear-project-directory-property
                         (not (member (org-entry-get nil "LINEAR_PROJECT") '(nil "" "none")))
                         (org-entry-get nil org-linear-project-directory-property)))
         (base (org-linear--project-file-name (org-get-heading t t t t) directory))
         (n 1)
         (file (expand-file-name (concat base ".org") (org-linear--split-directory))))
    (while (or (member file taken) (file-exists-p file))
      (setq n (1+ n)
            file (expand-file-name (format "%s-%d.org" base n) (org-linear--split-directory))))
    file))

(defun org-linear--project-file-name (name directory)
  "Return the name, without extension, of the file of its own of a project.
NAME is the project's name and DIRECTORY its directory, or nil.  See
`org-linear-project-files-directory'."
  (let ((base (if directory
                  (string-trim-left
                   (file-name-nondirectory (directory-file-name directory)) "\\.+")
                (string-trim (replace-regexp-in-string
                              "[^[:alnum:]]+" "-" (downcase name))
                             "-+" "-+"))))
    (if (string-empty-p base) "project" base)))

(defun org-linear--split-write ()
  "Write the current buffer, built from the split mirror, back to its files.
Each file gets its top-level headings.  A file that changed since it was
read gets the buffer's changes merged into its changes; if they
conflict, nothing is written and an error says which file.  The buffer
is then unmodified."
  (let* ((texts (org-linear--split-texts))
         (plans (mapcar (lambda (entry) (org-linear--split-plan (car entry) (cdr entry)))
                        texts)))
    (dolist (plan plans)
      (when plan
        (org-linear--split-put plan)))
    (set-buffer-modified-p nil)))

(defun org-linear--split-texts ()
  "Return an alist from each split file to the text it should now hold.
Files that hold no top-level heading of the buffer any more keep their
preamble alone; new top-level headings get new files."
  (let ((chunks nil)
        (taken (org-linear--split-reserved)))
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((case-fold-search nil)
           (starts nil))
       (while (re-search-forward "^\\* " nil t)
         (push (match-beginning 0) starts)
         (end-of-line))
       (setq starts (nreverse starts))
       (while starts
         (let* ((start (pop starts))
                (end (or (car starts) (point-max)))
                (file (save-excursion
                        (goto-char start)
                        (let ((key (org-linear--split-key)))
                          (or (org-linear--split-source-for key)
                              (let ((new (org-linear--split-new-file taken)))
                                (push new taken)
                                (org-linear--split-adopt new key)
                                new))))))
           (setf (alist-get file chunks nil nil #'equal)
                 (concat (alist-get file chunks "" nil #'equal)
                         (buffer-substring-no-properties start end)))))))
    (mapcar (lambda (source)
              (let ((file (plist-get source :file)))
                (cons file (concat (plist-get source :preamble)
                                   (alist-get file chunks "" nil #'equal)))))
            org-linear--split-sources)))

(defun org-linear--split-adopt (file key)
  "Record FILE as a new file of the split mirror for the heading with KEY."
  (setq org-linear--split-sources
        (append org-linear--split-sources
                (list (list :file file
                            :preamble (org-linear--split-preamble)
                            :text nil :stamp nil :keys (list key))))))

(defun org-linear--split-preamble ()
  "Return the preamble of a new file for the top-level heading at point.
It is `org-linear-file-header' with the heading's title as its title."
  (let ((header (if (string-suffix-p "\n" org-linear-file-header)
                    org-linear-file-header
                  (concat org-linear-file-header "\n")))
        (title (concat "#+TITLE: " (org-get-heading t t t t))))
    (if (string-match "^#\\+TITLE:.*$" header)
        (replace-match title t t header)
      (concat title "\n" header))))

(defun org-linear--split-plan (file text)
  "Return how to bring FILE to TEXT, the buffer's version of it, or nil.
Nil means FILE needs no change.  Otherwise the plan is a plist: :file;
:text, what the buffer wrote, for the next merge; :result, what FILE gets,
TEXT merged into the file's own changes since it was last read; and
:merged, non-nil when that differs from TEXT.  Signal an error if the
changes conflict."
  (let* ((source (seq-find (lambda (source) (equal (plist-get source :file) file))
                           org-linear--split-sources))
         (base (plist-get source :text)))
    (unless (equal text base)
      (let* ((theirs (org-linear--split-current file))
             (result (if (or (null theirs) (equal theirs base))
                         text
                       (org-linear--split-merge file base text theirs))))
        (list :file file :text text :result result
              :merged (not (equal result text)))))))

(defun org-linear--split-current (file)
  "Return the text FILE has now: its buffer's, if that has unsaved edits.
Return nil if FILE does not exist and no buffer visits it."
  (let ((buffer (find-buffer-visiting file)))
    (cond ((and buffer (buffer-modified-p buffer))
           (with-current-buffer buffer
             (org-with-wide-buffer (buffer-substring-no-properties (point-min) (point-max)))))
          ((file-exists-p file) (org-linear--split-read file)))))

(defun org-linear--split-merge (file base ours theirs)
  "Return OURS and THEIRS, two changed versions of BASE, merged.
FILE names the file they are versions of, for the error signalled if
they conflict or cannot be merged."
  (let ((dir (make-temp-file "org-linear-merge" t)))
    (unwind-protect
        (let ((names (mapcar (lambda (name) (expand-file-name name dir))
                             '("theirs" "base" "ours"))))
          (cl-mapc (lambda (name text)
                     (let ((coding-system-for-write 'utf-8-unix))
                       (write-region (or text "") nil name nil 'silent)))
                   names (list theirs base ours))
          (with-temp-buffer
            (let* ((coding-system-for-read 'utf-8-unix)
                   (status (apply #'call-process "git" nil t nil "merge-file" "-p" names)))
              (unless (eql status 0)
                (error "%s changed while the sync edited it, and the changes conflict; sync again"
                       (abbreviate-file-name file)))
              (buffer-string))))
      (delete-directory dir t))))

(defun org-linear--split-put (plan)
  "Carry out PLAN, as `org-linear--split-plan' made it, and record it."
  (let* ((file (plist-get plan :file))
         (result (plist-get plan :result))
         (buffer (find-buffer-visiting file))
         (source (seq-find (lambda (source) (equal (plist-get source :file) file))
                           org-linear--split-sources)))
    (if buffer
        (org-linear--split-put-in-buffer buffer result)
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region result nil file nil 'silent)))
    (plist-put source :text (plist-get plan :text))
    (plist-put source :stamp (unless (or (plist-get plan :merged)
                                         (and buffer (buffer-modified-p buffer)))
                               (org-linear--split-stamp file)))))

(defun org-linear--split-put-in-buffer (buffer text)
  "Give BUFFER, which visits a split file, the text TEXT.
A buffer with unsaved edits keeps them unsaved, as TEXT includes them;
any other is saved."
  (with-current-buffer buffer
    (let ((edited (buffer-modified-p)))
      (unless (or edited (verify-visited-file-modtime buffer))
        (revert-buffer t t t))
      (let ((source (generate-new-buffer " *org-linear-text*")))
        (unwind-protect
            (progn
              (with-current-buffer source (insert text))
              (org-with-wide-buffer
               (if (>= emacs-major-version 31)
                   (replace-region-contents (point-min) (point-max) source 1)
                 (with-no-warnings (replace-buffer-contents source 1)))))
          (kill-buffer source)))
      (unless edited
        (let ((org-linear--saving t)
              (inhibit-message t))
          (save-buffer))))))

(defun org-linear--state-tasks ()
  "Return the hash table of issue states."
  (plist-get org-linear--state :tasks))

(defun org-linear--state-objects ()
  "Return the hash table of the states of projects, initiatives and milestones.
A state loaded before the table existed gets an empty one."
  (or (plist-get org-linear--state :objects)
      (when org-linear--state
        (let ((table (make-hash-table :test #'equal)))
          (setq org-linear--state (plist-put org-linear--state :objects table))
          table))))

(defun org-linear--table-of (id)
  "Return the state table that holds ID, an issue's or another object's, or nil."
  (seq-find (lambda (table) (and table (gethash id table)))
            (list (org-linear--state-tasks) (org-linear--state-objects))))

(defun org-linear--load-state ()
  "Load the sync state from `org-linear-state-file' unless loaded."
  (unless org-linear--state
    (let ((tasks (make-hash-table :test #'equal))
          (objects (make-hash-table :test #'equal))
          (saved (when (file-exists-p org-linear-state-file)
                   (with-temp-buffer
                     (insert-file-contents org-linear-state-file)
                     (read (current-buffer))))))
      (dolist (entry (plist-get saved :tasks))
        (puthash (car entry) (cdr entry) tasks))
      (dolist (entry (plist-get saved :objects))
        (puthash (car entry) (cdr entry) objects))
      (setq org-linear--state
            (list :tasks tasks
                  :objects objects
                  :rejected-adds (plist-get saved :rejected-adds)
                  :me-tag (plist-get saved :me-tag)
                  :user-tags (plist-get saved :user-tags)
                  :label-tags (plist-get saved :label-tags)
                  :archived (plist-get saved :archived)
                  :since (plist-get saved :since)
                  :scope-key (plist-get saved :scope-key)
                  :files (plist-get saved :files))))))

(defun org-linear--save-state ()
  "Write the sync state to `org-linear-state-file'.
The state goes to a temporary file that then replaces the old one, so a
write cut short leaves the previous state whole."
  (let ((dir (file-name-directory org-linear-state-file))
        entries objects temp)
    (maphash (lambda (id base) (push (cons id base) entries)) (org-linear--state-tasks))
    (when (org-linear--state-objects)
      (maphash (lambda (id base) (push (cons id base) objects)) (org-linear--state-objects)))
    (make-directory dir t)
    (setq temp (make-temp-file (expand-file-name "state-" dir) nil ".tmp"))
    (unwind-protect
        (progn
          (with-temp-file temp
            (let ((print-length nil) (print-level nil))
              (prin1 (list :version 1
                           :rejected-adds (plist-get org-linear--state :rejected-adds)
                           :me-tag (plist-get org-linear--state :me-tag)
                           :user-tags (plist-get org-linear--state :user-tags)
                           :label-tags (plist-get org-linear--state :label-tags)
                           :archived (plist-get org-linear--state :archived)
                           :since (plist-get org-linear--state :since)
                           :scope-key (plist-get org-linear--state :scope-key)
                           :files (plist-get org-linear--state :files)
                           :objects objects
                           :tasks entries)
                     (current-buffer))))
          (rename-file temp org-linear-state-file t))
      (when (file-exists-p temp)
        (delete-file temp)))))

;;;; Talking to Linear

(defun org-linear--graphql (query variables callback &optional errback retried)
  "Send QUERY with VARIABLES to Linear, then call CALLBACK with its data.
On failure call ERRBACK with a message, or end the sync if it is nil.
When Linear rejects the key and RETRIED is nil, drop the cached key with
`org-linear-api-key-forget-command' and try once more."
  (org-linear--with-api-key
   (lambda (key)
     (org-linear--note-progress (format "asked Linear: %s" (org-linear--operation-name query)))
     (let ((body (let ((inhibit-message t)
                       (message-log-max nil)
                       (coding-system-for-write 'binary))
                   (make-temp-file "org-linear" nil ".json"
                                   (json-serialize `((query . ,query) (variables . ,variables))
                                                   :null-object :null :false-object :false)))))
       (org-linear--run-process
        (list org-linear-curl-program "-sS" "--max-time" (number-to-string org-linear-timeout)
              "-X" "POST" org-linear-api-url
              "-H" "Content-Type: application/json"
              "--data-binary" (concat "@" body)
              "-w" "\n%{http_code}" "-K" "-")
        (format "header = \"Authorization: %s\"\n" key)
        (lambda (code out err)
          (delete-file body)
          (org-linear--handle-response query variables callback errback retried code out err)))))))

(defun org-linear--operation-name (query)
  "Return the name of the GraphQL operation QUERY, or its first line."
  (if (string-match "\\`\\s-*\\(?:query\\|mutation\\)\\s-+\\([A-Za-z0-9_]+\\)" query)
      (match-string 1 query)
    (car (split-string (string-trim query) "\n"))))

(defun org-linear--handle-response (query variables callback errback retried code out err)
  "Handle Linear's answer to QUERY with VARIABLES.
CODE, OUT and ERR are curl's exit code, output and error output.
CALLBACK, ERRBACK and RETRIED are as in `org-linear--graphql'."
  (let* ((status (and (string-match "\n\\([0-9]+\\)\\'" out) (string-to-number (match-string 1 out))))
         (payload (and status (substring out 0 (match-beginning 0))))
         (json (and payload (ignore-errors
                              (json-parse-string payload :object-type 'alist :array-type 'list
                                                 :null-object nil :false-object :false))))
         (errors (alist-get 'errors json)))
    (cond
     ((/= code 0)
      (org-linear--fail "curl failed (%d): %s" code (string-trim err)))
     ((and (or (eql status 401) (org-linear--auth-error-p errors))
           (not retried) org-linear-api-key-forget-command)
      (org-linear--log "Linear rejected the key; reading it again")
      (setq org-linear--api-key-cache nil)
      (org-linear--run-process
       org-linear-api-key-forget-command nil
       (lambda (&rest _) (org-linear--graphql query variables callback errback t))))
     ((org-linear--transient-failure-p status errors)
      (org-linear--fail "Linear could not answer (HTTP %s): %s" status
                        (if errors (org-linear--error-messages errors) "no error given")))
     (errors
      (org-linear--error errback "%s" (org-linear--error-messages errors)))
     ((not (eql status 200))
      (org-linear--error errback "Linear answered HTTP %s" status))
     ;; An answer that cannot be read, or that holds no data, says nothing.
     ;; Read as an empty one, it once said that every issue had left Linear,
     ;; and the sync deleted their headings (1 Dec 2026).
     ((null (alist-get 'data json))
      (org-linear--fail "Linear's answer held no data (HTTP 200, %d characters)"
                        (length payload)))
     (t (funcall callback (alist-get 'data json))))))

(defun org-linear--transient-failure-p (status errors)
  "Return non-nil if STATUS and ERRORS mean Linear did not judge the request.
STATUS is the HTTP status, or nil if none came, and ERRORS the GraphQL
errors.  A server error, a rate limit or a refused key is such a failure,
and a write that fails so is tried again by the next sync rather than
remembered as refused."
  (or (null status)
      (eql status 401)
      (eql status 429)
      (>= status 500)
      (org-linear--auth-error-p errors)
      (seq-some (lambda (e)
                  (equal (alist-get 'code (alist-get 'extensions e)) "RATELIMITED"))
                errors)))

(defun org-linear--error-messages (errors)
  "Return the messages of the GraphQL ERRORS, joined."
  (mapconcat (lambda (e) (or (alist-get 'message e) "error")) errors "; "))

(defun org-linear--auth-error-p (errors)
  "Return non-nil if ERRORS report an authentication failure."
  (seq-some (lambda (e)
              (equal (alist-get 'code (alist-get 'extensions e)) "AUTHENTICATION_ERROR"))
            errors))

(defun org-linear--error (errback format-string &rest args)
  "Report FORMAT-STRING and ARGS to ERRBACK, or end the sync with them."
  (let ((text (apply #'format format-string args)))
    (if errback (funcall errback text) (org-linear--fail "%s" text))))

(defun org-linear--with-api-key (callback)
  "Call CALLBACK with the API key, reading it if this sync has not yet."
  (cond
   (org-linear--api-key-cache (funcall callback org-linear--api-key-cache))
   (org-linear-api-key-command
    (org-linear--note-progress "asked for the API key")
    (org-linear--run-process
     org-linear-api-key-command nil
     (lambda (code out err)
       (if (or (/= code 0) (string-blank-p out))
           (org-linear--fail "the API key command failed: %s" (string-trim err))
         (setq org-linear--api-key-cache (string-trim out))
         (funcall callback org-linear--api-key-cache)))))
   (t
    (let ((key (org-linear--api-key)))
      (if (not key)
          (org-linear--fail "no Linear API key: set `org-linear-api-key' or add one for api.linear.app to auth-source")
        (setq org-linear--api-key-cache key)
        (funcall callback key))))))

(defun org-linear--api-key ()
  "Return the API key from `org-linear-api-key' or auth-source, or nil."
  (cond
   ((stringp org-linear-api-key) org-linear-api-key)
   ((functionp org-linear-api-key) (funcall org-linear-api-key))
   (t (require 'auth-source)
      (when-let* ((found (car (auth-source-search :host "api.linear.app" :max 1)))
                  (secret (plist-get found :secret)))
        (if (functionp secret) (funcall secret) secret)))))

(defun org-linear--run-process (command input callback)
  "Run COMMAND asynchronously, feeding it INPUT if non-nil.
Call CALLBACK with the exit code, the output and the error output.  An
error in CALLBACK, or in other code that runs while the answer is read,
ends the sync instead of leaving it running: the sync of the profile
CALLBACK runs in, not that of the default profile.  COMMAND runs in the
temporary directory: a sync starts in whatever buffer is current, whose
own directory may no longer exist, and no process starts in a missing
one."
  (let* ((default-directory temporary-file-directory)
         (out (generate-new-buffer " *org-linear-out*"))
         (err (generate-new-buffer " *org-linear-err*"))
         (finish (org-linear--bound
                  (lambda (process)
                    (org-linear--ending-sync-on-failure
                      (unwind-protect
                          (org-linear--answer-process process out err command callback)
                        (org-linear--kill-process-buffers out err))))))
         (proc (make-process
                :name "org-linear"
                :buffer out
                :stderr err
                :command command
                :connection-type 'pipe
                :noquery t
                :sentinel
                (lambda (process _event)
                  (unless (process-live-p process)
                    (funcall finish process))))))
    (when input (process-send-string proc input))
    (process-send-eof proc)))

(defun org-linear--answer-process (process out err command callback)
  "Call CALLBACK with PROCESS's exit code and the text in buffers OUT and ERR.
COMMAND names the step for the progress record.  Reading the error
output, and killing the buffers, can run other processes' sentinels,
whose errors propagate here when `debug-on-error' is on; so the callback
runs before the buffers are killed, and the caller ends the sync if
anything signals (2026-12-02: a failed sentinel elsewhere stalled a sync
until it was ended by hand)."
  (when-let* ((stderr-proc (get-buffer-process err)))
    (accept-process-output stderr-proc 0.1))
  (let ((code (process-exit-status process))
        (stdout (with-current-buffer out (buffer-string)))
        (stderr (with-current-buffer err (buffer-string))))
    (org-linear--note-progress
     (format "%s answered" (file-name-nondirectory (car command))))
    (funcall callback code stdout stderr)))

(defun org-linear--kill-process-buffers (&rest buffers)
  "Kill BUFFERS, logging instead of signaling if killing one fails.
Killing a buffer can run other code, such as sentinels, that fails."
  (dolist (buffer buffers)
    (condition-case failure
        (kill-buffer buffer)
      (error (org-linear--log "Error while killing %s: %s"
                              (buffer-name buffer) (error-message-string failure))))))

;;;; Logging

(defun org-linear--log (format-string &rest args)
  "Add a line made from FORMAT-STRING and ARGS to the sync log."
  (with-current-buffer (get-buffer-create org-linear--log-buffer)
    (goto-char (point-max))
    (insert (format-time-string "%F %T  ") (apply #'format format-string args) "\n")))

(defun org-linear--conflict (task field lost kept)
  "Log that FIELD of TASK changed on both sides; LOST gave way to KEPT."
  (org-linear--count :conflicts)
  (if (eq org-linear-conflict-winner 'org)
      (org-linear--log "Conflict in %s %s: kept yours, %S; Linear's %S is replaced"
                       (alist-get 'identifier task)
                       (substring (symbol-name field) 1)
                       kept lost)
    (org-linear--log "Conflict in %s %s: kept Linear's %S; your %S is not sent"
                     (alist-get 'identifier task)
                     (substring (symbol-name field) 1)
                     kept lost)))

(defun org-linear--count (key)
  "Add one to the count KEY of the sync in progress."
  (plist-put org-linear--stats key (1+ (or (plist-get org-linear--stats key) 0))))

(provide 'org-linear)
;;; org-linear.el ends here
