(
(black-prioritised-tasks
 '("binding" "Title"
   ((tags-todo "TAGS=\":today:\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - today"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up)))))))

(white-prioritised-tasks
 '("binding" "Title"
   ((tags-todo "PRIORITY=\"A\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "New priorities for today"))
                (org-agenda-files
                 (\, files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up)))))))

(agenda
 '("binding" "Title"
   ((agenda ""
            ((org-agenda-ndays 7)
             (org-agenda-files
              (my-files)))))))

(agenda-section
 '(tags-todo "PATTERN"
             ((org-agenda-overriding-header
               (sbw/org-config--title "Section title"))
              (org-agenda-files
               (my-files))
              (org-agenda-todo-ignore-scheduled t)
              (org-agenda-sorting-strategy
               '(todo-state-down priority-down category-up alpha-up)))))

(prioritised-tasks
 '("binding" "Title"
   ((agenda ""
            ((org-agenda-overriding-header
              (sbw/org-config--title "Schedule for the day"))
             (org-agenda-span 1)
             (org-agenda-files
              (my-files))))
    (tags-todo "TAGS={:focus:}"
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - focus"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (tags-todo "TAGS={:attention:}"
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - attention"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (tags-todo "TAGS={:today:}-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - today"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (tags-todo "TAGS={:thisWeek:}-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - thisWeek"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (todo "BLOCKED"
          ((org-agenda-overriding-header
            (sbw/org-config--title "Waiting on others"))
           (org-agenda-files
            (my-files))
           (org-agenda-todo-ignore-scheduled t)
           (org-agenda-sorting-strategy
            '(todo-state-down priority-down category-up alpha-up))
           (org-agenda-skip-function
            (lambda nil
              (org-agenda-skip-entry-if 'scheduled 'deadline)))))
    (tags-todo "TAGS={:nextWeek:}-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - nextWeek"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (tags-todo "TAGS={:admin:}-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - admin"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (tags-todo "-TAGS={:focus:}-TAGS={:attention:}-TAGS={:today:}-TAGS={:thisWeek:}-TAGS={:nextWeek:}-TAGS={:admin:}-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Tags - to review"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))))
    (agenda ""
            ((org-agenda-overriding-header
              (sbw/org-config--title "Schedule for the week"))
             (org-agenda-span 7)
             (org-agenda-files
              (my-files))))
    (tags-todo "MATRIX=\"urgent-important\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Priority tasks - Do it"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))
                (org-agenda-skip-function 'sbw/skip-if-categorised)))
    (tags-todo "MATRIX=\"not-urgent-important\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Priority tasks - Schedule it"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))
                (org-agenda-skip-function 'sbw/skip-if-categorised)))
    (tags-todo "MATRIX=\"urgent-not-important\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Priority tasks - Delegate it"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))
                (org-agenda-skip-function 'sbw/skip-if-categorised)))
    (tags-todo "MATRIX=\"not-urgent-not-important\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "Priority tasks - De-clutter it"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))
                (org-agenda-skip-function 'sbw/skip-if-categorised)))
    (tags-todo "MATRIX=\"\""
               ((org-agenda-overriding-header
                 (sbw/org-config--title "To prioritise"))
                (org-agenda-files
                 (my-files))
                (org-agenda-todo-ignore-scheduled t)
                (org-agenda-sorting-strategy
                 '(todo-state-down priority-down category-up alpha-up))
                (org-agenda-skip-function 'sbw/skip-if-categorised)))
    (todo "DONE|CANCELLED"
          ((org-agenda-overriding-header
            (sbw/org-config--title "Completed tasks"))
           (org-agenda-files
            (my-files))
           (org-agenda-todo-ignore-scheduled t)
           (org-agenda-sorting-strategy
            '(todo-state-down priority-down category-up alpha-up))
           (org-agenda-skip-function
            (lambda nil
              (org-agenda-skip-entry-if 'scheduled 'deadline))))))))

)
