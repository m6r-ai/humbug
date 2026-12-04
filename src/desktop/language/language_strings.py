"""Base language strings class."""

from dataclasses import dataclass


@dataclass
class LanguageStrings:
    """Strings for UI elements in different languages."""
    # Window titles
    about_title: str

    # Welcome widget
    welcome_message: str
    welcome_button: str

    # Menu names
    humbug_menu: str
    file_menu: str
    mindspace_menu: str
    edit_menu: str
    view_menu: str

    # Menu items
    about_humbug: str
    quit_humbug: str
    new_mindspace: str
    new_conversation: str
    new_file: str
    new_terminal: str
    open_mindspace: str
    open_conversation: str
    open_file: str
    open_preview: str
    open_diff: str
    save: str
    save_as: str
    close_mindspace: str
    close_tab: str
    settings: str
    recent_mindspaces: str
    take_tour: str

    # Tab bar context menu items
    close_tabs_to_left: str
    close_tabs_to_right: str
    close_other_tabs: str
    close_column: str
    move_tab_to_left_column: str
    move_tab_to_right_column: str
    move_tab_to_new_column: str
    move_tab_left: str
    move_tab_right: str
    move_tab_to_start: str
    move_tab_to_end: str

    # Edit menu items
    submit_message: str
    undo: str
    redo: str
    cut: str
    copy: str
    paste: str
    select_all: str
    find: str
    find_replace: str
    goto_line: str
    mindspace_search: str
    quick_switcher: str
    quick_switcher_placeholder: str
    quick_switcher_prefix_hint: str
    quick_switcher_goto_line: str
    quick_switcher_limited: str  # Format: "Limited to the first {0} files"
    mindspace_settings: str
    conversation_settings: str

    # View menu items
    display_theme: str
    zoom_in: str
    zoom_out: str
    reset_zoom: str
    open_mindspace_log: str
    open_humbug_shell: str
    open_token_usage: str
    show_tab_overview: str
    show_tab_carousel: str
    show_all_columns: str
    split_column_left: str
    split_column_right: str
    merge_column_left: str
    merge_column_right: str
    swap_column_left: str
    swap_column_right: str
    next_message: str
    previous_message: str
    next_hunk: str
    previous_hunk: str
    prompt_markers: str

    # Message roles and labels
    role_you: str
    role_you_queued: str
    role_connected: str
    role_assistant: str
    role_reasoning: str
    role_system: str
    role_tool_call: str
    role_tool_result: str

    # Conversation labels
    highlighting: str

    # Find widget
    find_placeholder: str
    find_no_matches: str
    find_match_count: str  # Format: "{current} of {total}"
    find_match_case: str
    find_use_whole_word: str
    find_use_regexp: str
    find_invalid_regexp: str
    replace_placeholder: str
    replace_button: str
    replace_all_button: str
    replace_count: str  # Format: "{count} replaced"

    # Go to line dialog
    goto_line_title: str
    goto_line_label: str

    # Input widget
    processing_message: str
    input_prompt: str  # Format: "Chat with {model}... ({key} to submit)"
    command_prompt: str  # Format: "Command... (Enter or {key} to submit)"
    editing_message: str  # Format: "Editing message — submitting will remove this and all following messages ({key} to submit)"

    # AI thinking message
    ai_thinking: str

    # Dialog and settings
    cancel: str
    ok: str
    apply: str
    discard: str
    yes: str
    no: str

    # User Settings dialog - AI backends section
    display_settings: str
    ai_backend_config: str
    enable_backend: str
    api_key: str
    api_url: str
    anthropic_backend: str
    deepseek_backend: str
    google_backend: str
    zai_backend: str
    mistral_backend: str
    openai_backend: str
    ollama_backend: str
    ollama_cloud_backend: str
    xai_backend: str
    vllm_backend: str

    # User Settings dialog - other settings
    select_language: str
    font_size: str
    theme_system: str
    font_ligatures: str
    theme_dark: str
    theme_light: str
    theme_color_blind: str
    theme_ocean_light: str
    theme_light_default: str
    theme_custom: str
    theme_custom_manually: str
    customize_colors: str
    file_sort_order: str
    sort_directories_first: str
    sort_alphabetical: str

    # User Settings dialog - external file access
    external_file_access: str
    allow_external_file_access: str
    external_file_allowlist: str
    external_file_denylist: str

    # User Settings dialog - external HTTP access
    settings_network_access: str
    external_http_access: str
    allow_external_http_access: str
    external_http_allowlist: str
    external_http_denylist: str

    # Mindspace tree
    mindspace_label_none: str
    window_title: str
    mindspace_name_tooltip: str
    mindspace_files: str
    mindspace_vcs: str
    mindspace_vcs_no_repo: str
    mindspace_vcs_root: str
    mindspace_conversations: str
    mindspace_missions: str
    mindspace_missions_empty: str
    mindspace_mission_open: str
    pinned_section: str
    mindspace_preview: str
    mindspace_expand_sidebar: str
    mindspace_collapse_sidebar: str
    mindspace_search_placeholder: str
    mindspace_search_options: str
    mindspace_search_whole_word: str
    mindspace_search_empty_state: str
    mindspace_search_no_results: str
    mindspace_search_path_match: str
    mindspace_search_results: str
    mindspace_search_results_limited: str
    mindspace_search_include_hidden: str

    # Mindspace folders dialog
    mindspace_folders_title: str
    mindspace_path: str
    humbug_folder: str
    menai_lib_folder: str
    src_folder: str

    # Mindspace settings
    model_settings: str
    editor_settings: str
    use_soft_tabs: str
    tab_size: str
    backup_settings: str
    auto_backup: str
    backup_interval: str
    terminal_settings: str
    terminal_settings_description: str
    terminal_fixed_width_enabled: str
    terminal_fixed_width: str
    terminal_scrollback_enabled: str
    terminal_scrollback_lines: str
    terminal_close_on_exit: str
    tool_settings: str
    tools_description: str
    diff_settings: str
    diff_view_mode: str
    diff_view_inline: str
    diff_view_side_by_side: str
    diff_show_side_by_side: str
    diff_show_inline: str

    # Unified settings dialog
    settings_all_mindspaces: str
    settings_this_mindspace: str
    settings_display: str
    settings_file_access: str
    settings_ai_backends: str
    settings_ai_model: str
    settings_ai_tools: str
    settings_editor: str
    settings_diff: str
    settings_terminal: str
    settings_tabs: str
    settings_conversation: str
    settings_journal: str

    # Journal settings
    journal_settings: str
    journal_checkpoint_interval: str
    journal_watched_section: str
    journal_watched_section_description: str
    journal_pruned_paths: str

    # Conversation settings
    model_info: str
    settings_model_label: str
    settings_temp_label: str
    settings_context_label: str
    settings_max_output_label: str
    settings_tokens_label: str
    settings_reasoning_label: str
    settings_no_reasoning: str
    settings_hidden_reasoning: str
    settings_visible_reasoning: str
    settings_reasoning_effort_label: str
    settings_effort_none: str
    settings_effort_minimal: str
    settings_effort_low: str
    settings_effort_medium: str
    settings_effort_high: str
    settings_effort_xhigh: str
    settings_effort_max: str
    settings_apply_to_all_conversations: str
    settings_apply_to_open_conversations: str
    settings_applied_to_all_conversations: str
    settings_apply_to_all_confirm_title: str
    settings_apply_to_all_confirm_message: str

    # File dialog titles
    file_dialog_open_conversation: str
    file_dialog_open_file: str
    file_dialog_save_file: str
    file_dialog_new_mindspace: str
    file_dialog_open_mindspace: str
    file_dialog_attach_file: str

    # File dialog filters
    file_filter_all: str
    file_filter_conversation: str

    # Dialog titles
    mindspace_error_title: str
    conversation_error_title: str
    settings_error_title: str
    error_opening_file_title: str
    error_saving_file_title: str
    save_changes_title: str
    confirm_delete_title: str
    file_error_title: str
    preview_error_title: str
    cancel_conversation_title: str

    # Messages
    confirm_delete_message: str
    delete_warning_detail: str
    delete_recorded_warning_detail: str
    error_deleting_file: str
    error_title_rename: str
    error_rename_exists: str
    error_rename_failed: str
    unsaved_changes: str
    mindspace_exists_error: str
    mindspace_already_open_error: str
    close_button: str
    confirm_close: str
    could_not_open: str
    could_not_save: str
    error_creating_mindspace: str
    error_opening_mindspace: str
    error_restoring_mindspace: str
    error_saving_mindspace: str
    error_creating_conversation: str
    error_opening_conversation: str
    error_forking_conversation: str
    error_opening_preview: str
    error_saving_mindspace_settings: str
    error_saving_user_settings: str
    cancel_conversation: str

    # Initializing a folder that is not yet a mindspace
    initialize_mindspace_title: str
    initialize_mindspace_message: str

    # Opening a mindspace in a new window
    open_in_new_window: str
    open_in_new_window_title: str
    open_in_new_window_already_open: str
    open_in_new_window_already_here: str
    open_in_new_window_failed: str
    open_in_new_window_choose_folder: str
    mindspace_open_elsewhere_tooltip: str

    # Status bar
    editor_status: str
    conversation_status: str
    conversation_status_temperature: str
    conversation_status_no_temperature: str
    conversation_status_reasoning: str
    conversation_status_no_reasoning: str
    conversation_status_rate_limited: str
    terminal_status: str
    system_status: str
    log_status: str
    log_status_entries: str
    preview_status: str
    diff_status: str

    # Mindspace File Tree Edit Menu Errors and Options
    pin: str
    unpin: str
    rename: str
    delete: str
    open_in_editor: str
    open_in_preview: str
    open_in_diff: str
    open_in_conversation: str
    duplicate: str
    sort_by: str
    sort_by_name: str
    sort_by_creation_time: str
    file_name: str
    rename_error_exists: str
    rename_error_generic: str
    file_creation_error_title: str
    file_creation_error: str

    # File and folder creation
    new_folder: str
    new_folder_title: str
    folder_name: str
    new_file_title: str
    confirm_delete_item_message: str  # Generic message for file/folder deletion
    error_folder_not_empty: str
    error_creating_folder: str

    # Trash operations
    trash: str
    trash_empty_message: str
    trash_no_mindspace_message: str
    trash_unknown_location: str
    trash_restore: str
    trash_delete_forever: str
    trash_empty_trash_action: str
    trash_confirm_delete_forever_title: str
    trash_confirm_delete_forever_message: str
    trash_confirm_empty_title: str
    trash_confirm_empty_message: str
    trash_restore_failed_title: str
    trash_restore_failed_message: str
    trash_time_just_now: str
    trash_time_minutes_ago: str
    trash_time_hours_ago: str
    trash_time_days_ago: str

    # Journal panel
    journal: str
    changes_no_mindspace_message: str
    changes_empty_message: str
    changes_until: str
    changes_since_action: str
    changes_show_all_action: str
    changes_revert_file_action: str
    changes_restore_to_point_action: str
    changes_view_this_version_action: str
    changes_view_replaced_action: str
    changes_compare_action: str
    changes_version_unavailable: str
    changes_this_version_unavailable: str
    changes_revert_title: str
    changes_revert_confirm: str
    changes_revert_result: str
    changes_restore_to_point_confirm: str
    changes_bucket_today: str
    changes_bucket_earlier: str
    changes_older_not_shown: str
    changes_size_warning: str
    changes_forget_through_action: str
    changes_forget_all_action: str
    changes_forget_title: str
    changes_forget_confirm: str
    changes_forget_scope_through: str
    changes_forget_scope_all: str
    changes_forget_result: str
    editor_read_only_marker: str

    # Tool tips
    tooltip_copy_contents: str
    tooltip_save_contents: str
    tooltip_copy_message: str
    tooltip_save_message: str
    tooltip_fork_message: str
    tooltip_delete_from_message: str
    tooltip_edit_message: str
    tooltip_submit_message: str
    tooltip_stop_message: str
    tooltip_settings_message: str
    tooltip_attach_file: str
    tooltip_cancel_edit: str
    tooltip_expand_message: str
    tooltip_collapse_message: str
    warning_file_too_large: str
    tooltip_show_attachments: str
    tooltip_hide_attachments: str
    error_pdf_unsupported: str
    error_pdf_extraction_failed: str
    error_docx_unsupported: str
    error_docx_extraction_failed: str

    delete_from_here_title: str
    delete_from_here_message: str

    # Move operation strings
    move_file_title: str
    move_folder_title: str
    move_file_confirmation: str
    move_folder_confirmation: str
    move_from_label: str
    move_to_label: str
    move_button: str
    move_error_title: str
    move_error_exists: str
    move_error_failed: str
    move_error_protected: str

    # Inline editor validation errors
    error_empty_name: str
    error_invalid_characters: str
    error_validation_failed: str
    error_invalid_path: str
    error_title: str

    # File duplication errors
    error_duplicating_file: str

    # File extension change confirmation
    rename_change_extension_title: str
    rename_change_extension_message: str

    # Tool use
    approve_tool_call: str
    i_am_unsure_about_tool_call: str
    reject_tool_call: str
    auto_approve_file_changes: str
    interruptible_wait_message: str  # Format: "Waiting {duration} seconds..."
    finish_waiting_now: str
    retry_error: str

    # Update checker
    check_for_updates: str
    update_current_version: str  # Format: "Current version: {0}"
    update_checking: str
    update_up_to_date: str
    update_available_message: str  # Format: "Version {0} is available"
    update_check_failed: str
    update_tooltip: str  # Format: "Humbug {0} available"
    tab_overview_tooltip: str
    tab_carousel_tooltip: str
    check_for_updates_setting: str

    # Fetch-models error messages ({0} = HTTP status code or error text)
    fetch_error_invalid_key: str
    fetch_error_access_denied: str
    fetch_error_not_found: str
    fetch_error_rate_limited: str
    fetch_error_server_error: str
    fetch_error_connection: str
    fetch_error_timeout: str
    fetch_error_generic: str

    # AI streaming error messages
    stream_error_interrupted: str
    stream_error_no_backend: str
    stream_error_access_denied: str

    # Ollama pull model UI ({0} = model name or detail)
    ollama_pull_label: str
    ollama_pull_placeholder: str
    ollama_pull_button: str
    ollama_pull_pulling: str
    ollama_pull_success: str
    ollama_pull_model_not_found: str
    ollama_pull_not_running: str
    ollama_pull_error: str
    ollama_update_local_models: str

    # Settings dialog - AI model page
    settings_provider: str
    settings_all_providers: str

    # Settings dialog - AI backends page
    update_models: str
    remove_fetched_models: str
    fetching_models: str
    unknown_provider: str
    fetch_added_models: str  # Format: "Added {0} new model(s)."
    fetch_already_up_to_date: str
    test_connection: str
    testing_connection: str
    connection_successful: str
    ollama_no_installed_models: str
    ollama_added_models: str  # Format: "Added {0} model(s)."
    ollama_already_up_to_date: str

    # Fetched model manager dialog
    fetched_models_title: str  # Format: "Fetched Models — {0}"
    no_fetched_models: str
    fetched_models_close: str

    # Onboarding product tour
    tour_step_of: str  # Format: "Step {0} of {1}"
    tour_back_button: str
    tour_skip_button: str
    tour_next_button: str
    tour_finish_button: str
    tour_welcome_title: str
    tour_welcome_description: str
    tour_start_here_title: str
    tour_start_here_description: str
    tour_open_conversation_title: str
    tour_open_conversation_description: str
    tour_workspace_title: str
    tour_workspace_description: str
    tour_key_action_title: str
    tour_key_action_description: str  # Format: "... ({0}) ..." — {0} is the platform submit shortcut
    tour_output_title: str
    tour_output_description: str
    tour_missions_title: str
    tour_missions_description: str
    tour_navigation_title: str
    tour_navigation_description: str
    tour_help_title: str
    tour_help_description: str
    fetched_models_remove: str

    # Mission Control
    mission_control: str
    mission_subtitle: str
    mission_hero_title: str
    mission_hero_subtitle: str
    mission_examples_label: str
    mission_example_1: str
    mission_example_2: str
    mission_example_3: str
    mission_new: str
    mission_status_planning: str
    mission_status_running: str
    mission_status_needs_you: str
    mission_status_idle: str
    mission_status_completed: str
    mission_status_stopped: str
    mission_progress: str
    mission_stop: str
    mission_stat_completed: str
    mission_stat_in_progress: str
    mission_plan_title: str
    mission_plan_empty: str
    mission_task_pending: str
    mission_task_in_progress: str
    mission_task_completed: str
    mission_task_blocked: str
    mission_agents_title: str
    mission_lead_look: str
    mission_look_classic: str
    mission_look_rounded: str
    mission_lead_look_tip: str
    mission_agents_active: str
    mission_agents_empty: str
    mission_agent_lead: str
    mission_agent_delegate: str
    mission_agent_thinking: str
    mission_agent_working: str
    mission_agent_waiting: str
    mission_agent_idle: str
    mission_agent_error: str
    mission_inbox_title: str
    mission_approve: str
    mission_unsure: str
    mission_reject: str
    mission_destructive: str
    mission_decision_from: str
    mission_activity_title: str
    mission_activity_empty: str
    mission_activity_started: str
    mission_activity_plan_updated: str
    mission_activity_agent_joined: str
    mission_activity_turn_started: str
    mission_activity_turn_finished: str
    mission_activity_tool_used: str
    mission_activity_approval_requested: str
    mission_activity_approved: str
    mission_activity_rejected: str
    mission_activity_guidance: str
    mission_activity_stopped: str
    mission_activity_error: str
    mission_composer_new: str
    mission_composer_guidance: str
    mission_send: str
    mission_error_start: str
    mission_error_send: str
    mission_working_close_title: str
    mission_working_close: str
    mission_decision_stale: str
    mission_lead_message_title: str
    mission_lead_waiting: str
    mission_reply: str
    mission_composer_reply: str
    mission_composer_suggestion: str
    mission_task_progress: str
    mission_task_evidence: str
    mission_task_worked_by: str
    mission_task_no_update: str
    mission_task_open_agent: str
    mission_plan_hint: str
    mission_plan_filter_empty: str
    mission_activity_auto_continued: str
    mission_activity_auto_paused: str
    mission_status_interrupted: str
    mission_status_replied: str
    mission_status_failed: str
    mission_resume: str
    mission_interrupted_notice: str
    mission_auto_resume: str
    mission_milestone_step: str
    mission_milestone_round: str
    mission_milestone_next: str
    mission_milestone_planning: str
    mission_milestone_checks: str
    mission_milestone_follow_up: str
    mission_glance_asked: str
    mission_glance_now: str
    mission_glance_progress: str
    mission_glance_blocked_step: str
    mission_details_show: str
    mission_details_hide: str
    mission_working_on_message: str
    mission_reduce_motion: str
    mission_reduce_motion_tip: str
    mission_activity_resumed: str
    mission_error_resume: str
    mission_decision_target: str
    mission_decision_undoable: str
    mission_decision_not_undoable: str
    mission_review_request: str
    mission_status_paused: str
    mission_say_paused: str
    mission_pause: str
    mission_pause_tip: str
    mission_unpause: str
    mission_paused_notice: str
    mission_activity_paused: str
    mission_activity_unpaused: str
    mission_everything_banner: str
    mission_everything_turn_off: str
    mission_retry: str
    mission_activity_retried: str
    mission_error_retry: str
    mission_switch_to_autonomous: str
    mission_switch_to_classic: str
    mission_mode_autonomous: str
    mission_mode_classic: str
    mission_classic_title: str
    mission_classic_body: str
    mission_task_stop: str
    mission_task_stopped: str
    mission_activity_task_stopped: str
    mission_activity_mode_classic: str
    mission_activity_mode_autonomous: str
    mission_error_switch: str
    mission_error_stop_task: str
    mission_auto_approve: str
    mission_auto_approve_off: str
    mission_auto_approve_safe: str
    mission_auto_approve_all: str
    mission_auto_approve_tip: str
    mission_auto_approve_all_title: str
    mission_auto_approve_all_confirm: str
    mission_decision_reviewing: str
    mission_decision_review_note: str
    mission_activity_auto_approved: str
    mission_activity_review_deferred: str
    mission_auto_approve_note_classic: str
    mission_auto_approve_note_destructive: str
    mission_auto_approve_note_everything_paused: str
    mission_rename: str
    mission_rename_title: str
    mission_rename_label: str
    mission_delete: str
    mission_delete_title: str
    mission_delete_confirm: str
    mission_error_rename: str
    mission_plan_history: str
    mission_plan_history_tip: str
    mission_plan_history_title: str
    mission_plan_empty_next: str
    mission_phase_count: str
    mission_activity_plan_archived: str
    mission_say_reading: str
    mission_say_writing: str
    mission_say_editing: str
    mission_say_deleting: str
    mission_say_files: str
    mission_say_delegating: str
    mission_say_terminal: str
    mission_say_web: str
    mission_say_tool: str
    mission_say_task: str
    mission_say_thinking: str
    mission_say_planning: str
    mission_say_hello: str
    mission_say_approval: str
    mission_say_reviewing: str
    mission_say_done: str
    mission_say_reply: str
    mission_say_stopped: str
    mission_say_interrupted: str
    mission_say_helper_waiting: str
    mission_say_replied: str
    mission_say_ready: str
    mission_say_error: str
    mission_failed_notice: str
    mission_show_lead_conversation: str
    mission_say_sleeping: str
    mission_results_title: str
    mission_chat_title: str
    mission_chat_hint: str
    mission_chat_show_earlier: str
    mission_chat_you: str
    mission_chat_lead: str
    mission_results_hint: str
    mission_result_number: str
    mission_result_asked: str
    mission_result_no_report: str
    mission_say_after_reading: str
    mission_say_after_writing: str
    mission_say_after_editing: str
    mission_say_after_deleting: str
    mission_say_after_files: str
    mission_say_after_delegating: str
    mission_say_after_terminal: str
    mission_say_after_web: str
    mission_say_after_tool: str
    mission_say_progress: str
    mission_say_progress_one: str
    mission_finish_waiting: str
    mission_wait_left: str
    mission_activity_started_prompt: str
    mission_activity_guidance_prompt: str
    mission_composer_hint_enter: str
    mission_stage_asked: str
    mission_stage_planning: str
    mission_stage_working: str
    mission_stage_done: str
    mission_report_title: str
    mission_report_caption: str
    mission_report_back_to_top: str
    mission_status_recovering: str
    mission_status_stuck: str
    mission_activity_recovery_scheduled: str
    mission_activity_auto_retried: str
    mission_activity_recovery_gave_up: str
    mission_activity_loop_detected: str
    mission_say_reconnecting: str
    mission_say_stuck: str
    mission_retry_now: str
    mission_carry_on: str
    mission_stuck_no_progress: str
    mission_stuck_repeating: str
    mission_notify_decision: str
    mission_notify_completed: str
    mission_notify_replied: str
    mission_notify_failed: str
    mission_notify_stuck: str
    mission_steps_count: str
    mission_failed_key: str
    mission_failed_model: str
    mission_failed_request: str
    mission_failed_rate: str
    mission_failed_network: str
    mission_failed_server: str
    mission_failed_backend: str
    mission_failed_cut_short: str
    mission_guide_title: str
    mission_guide_dismiss: str
    mission_guide_link: str
    mission_status_out_of_tokens: str
    mission_say_out_of_tokens: str
    mission_notify_out_of_tokens: str
    mission_notify_file_unlocked: str
    mission_activity_file_locked: str
    mission_activity_file_unlocked: str
    mission_decision_locked: str
    mission_decision_unlocked: str
    mission_decision_locked_tip: str
    mission_token_limit_notice: str
    mission_token_limit_remove: str
    mission_token_limit_add: str
    mission_token_limit_amount: str
    mission_token_limit_amount_tip: str
    mission_tokens_of: str
    mission_activity_token_limit_reached: str
    mission_activity_token_limit_raised: str
    mission_activity_token_limit_removed: str
    mission_token_limit_option: str
    mission_option_chip_tokens: str
    mission_intro_replay: str
    mission_options_title: str
    mission_options_ai_settings: str
    mission_options_tip: str
    mission_option_chip_review: str
    mission_option_chip_level: str
    mission_option_chip_off: str
    mission_guide_subtitle: str
    mission_guide_footer: str
    mission_guide_1_title: str
    mission_guide_1: str
    mission_guide_2_title: str
    mission_guide_2: str
    mission_guide_3_title: str
    mission_guide_3: str
    mission_run_again: str
    mission_archive: str
    mission_unarchive: str
    mission_archived_count: str
    mission_search: str
    mission_search_none: str
    mission_report_save_word: str
    mission_report_save_pdf: str
    mission_report_copy_image: str
    mission_report_files: str
    mission_report_open_file: str
    mission_report_save_word_title: str
    mission_report_word_filter: str
    mission_report_save_pdf_title: str
    mission_report_pdf_filter: str
    mission_report_save_failed: str
    mission_files_title: str
    mission_files_hint: str
    mission_files_undo_all: str
    mission_files_created: str
    mission_files_changed: str
    mission_files_deleted: str
    mission_files_lines: str
    mission_file_lines: str
    mission_file_review: str
    mission_file_review_tip: str
    mission_file_diff_show: str
    mission_file_diff_gap: str
    mission_file_diff_more: str
    mission_file_diff_unavailable: str
    mission_file_diff_empty: str
    mission_checks_option: str
    mission_checks_placeholder: str
    mission_checks_explain: str
    mission_checks_title: str
    mission_checks_run_again: str
    mission_checks_run_again_tip: str
    mission_checks_hint: str
    mission_checks_count: str
    mission_check_passed: str
    mission_check_failed: str
    mission_check_pending: str
    mission_stuck_checks: str
    mission_activity_checks_requested: str
    mission_activity_checks_passed: str
    mission_activity_checks_failed: str
    mission_activity_files_undone: str
    mission_file_open: str
    mission_file_undo: str
    mission_file_open_tip: str
    mission_file_undo_tip: str
    mission_file_created: str
    mission_file_modified: str
    mission_file_deleted: str
    mission_file_times: str
    mission_file_undone: str
    mission_file_changed_since: str
    mission_files_undo_title: str
    mission_files_undo_confirm: str
    mission_files_undo_all_confirm: str
    mission_files_undo_failed: str
    mission_tokens_round: str
    mission_tokens: str
    mission_tokens_detail: str
    mission_working_for: str
    mission_working_just_now: str
    mission_started_at: str
    mission_inbox_keys: str
    mission_remember_level: str
    mission_remember_level_tip: str
    mission_status_plan_ready: str
    mission_say_plan_ready: str
    mission_say_plan_edited: str
    mission_say_paused_edited: str
    mission_step_skipped: str
    mission_step_skip: str
    mission_step_unskip: str
    mission_step_move_tip: str
    mission_plan_arrange_hint: str
    mission_plan_yes: str
    mission_plan_no: str
    mission_composer_plan_change: str
    mission_activity_plan_approved_edited: str
    mission_activity_plan_approved: str
    mission_start_work: str
    mission_plan_ready_notice: str
    mission_review_plan_option: str
    mission_review_plan_tip: str
    mission_notify_plan_ready: str
    mission_templates_label: str
    mission_template_save: str
    mission_template_save_tip: str
    mission_template_delete: str
    mission_template_name_title: str
    mission_template_name_prompt: str
    mission_report_copy: str
    mission_report_copied: str
    mission_report_show_steps: str
    mission_report_hide_steps: str
    mission_report_show_activity: str
    mission_report_hide_activity: str
    mission_plan_filter_all: str
    mission_inbox_clear: str
    mission_activity_tool_read: str
    mission_activity_tool_wrote: str
    mission_activity_tool_deleted: str
    mission_activity_tool_files: str
    mission_activity_tool_edited: str
    mission_activity_tool_delegated: str
    mission_activity_tool_ran: str
    mission_activity_tool_web: str
    mission_recovery_notice: str
    mission_report_stats: str
    mission_follow_up: str
    mission_next_steps: str
    mission_next_step_tooltip: str
    mission_activity_reversible_approved: str
    mission_activity_everything_approved: str
    mission_activity_user_message: str
    mission_say_waiting_helpers: str
    mission_read_more: str
    mission_activity_open_tip: str
    mission_attention: str
    mission_review_now: str
    mission_more_actions: str
    mission_agents_show_list: str
    mission_agents_hide_list: str
    mission_auto_approve_off_note: str
    mission_auto_approve_safe_note: str
    mission_auto_approve_all_note: str
    mission_waiting_elsewhere: str
    mission_waiting_elsewhere_many: str
    mission_go_to_waiting: str
