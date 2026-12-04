"""Delegate AI tool backend."""

import asyncio
import os
import json
import logging
from dataclasses import dataclass, field
from datetime import datetime, timezone
from typing import Any

from ai import (
    AIConversation, AIConversationEvent, AIConversationParent,
    AIConversationSettings, AIManager, AIMessageSource, AIReasoningCapability
)
from ai.ai_model import AIReasoningEffort
from ai_tool import (
    AIToolDefinition, AIToolParameter, AITool, AIToolExecutionError,
    AIToolAuthorizationDenied, AIToolAuthorizationCallback,
    AIToolResult, AIToolCall, AIToolOperationDefinition, AIToolApprovalKind
)
from ai_transcript_conversation import AITranscriptConversation
from conversation_dag import ConversationDag
from conversation_context.conversation_context import ConversationContext
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel


@dataclass
class _Helper:
    """A delegated conversation whose turn is under way, and the conversation it works for."""

    child: AIConversation

    # Hold a reference so the transcript handler's persistence callbacks remain
    # registered on the child for as long as it is working.
    transcript: AITranscriptConversation

    parent: AIConversation
    session_id: str
    task: str = ""
    watcher: asyncio.Task | None = field(default=None)


class DelegateAITool(AITool):
    """
    AI delegation tool for LLM interaction.

    Allows delegating cognitive tasks to specialized AI instances. Creates focused AI
    conversations for specific sub-tasks, expert analysis, or collaborative problem-solving.
    The delegated AI operates with controlled context optimized for the task, can use tools,
    and supports multi-turn collaboration through session persistence.

    A delegation either blocks the parent until the child's turn ends, or runs in the
    background.  Either way the parent and child can message each other: a message is read
    at the receiver's next step, and one sent to a child that has finished resumes it.
    """

    def __init__(
        self,
        mindspace: Mindspace,
    ) -> None:
        """
        Initialize the delegate AI tool.

        Args:
            mindspace: The active mindspace.
        """
        self._mindspace = mindspace
        self._ai_manager = AIManager()
        self._logger = logging.getLogger("DelegateAITool")
        self._context_ids: dict[str, str] = {}
        self._helpers: dict[str, _Helper] = {}
        self._watchers: set[asyncio.Task] = set()

    def get_definition(self) -> AIToolDefinition:
        """Get the tool definition."""
        return self._build_definition_from_operations(
            name="delegate_ai",
            description_prefix=(
                "The delegate_ai tool lets you (the parent AI) delegate tasks to specialized child AI instances "
                "by creating a focused AI conversation for a specific task. The delegated AI has access to the same tools as "
                "you and can engage in multi-turn collaboration with you if you provide it with a session_id returned from a "
                "previous delegated conversation. Each call creates a temporary UI tab that closes after the child finishes "
                "its turn\n\n"

                "Examples where delegation is useful:\n"
                "- You want to use AI capabilities from a different model, or with different settings\n"
                "- You want to Seek analysis from a different perspective (you must provide the perspective in the task_prompt)\n"
                "- You want to process a lot of context/tokens where you don't need all the context in your main conversation\n"
                "- You want to xplore multiple approaches to a problem before converging on a solution in your main conversation\n"
                "- You want a sounding board for ideas or to brainstorm with a different AI\n\n"

                "Important:\n"
                "- Never delegate a task to a child AI that is largely the same task you have been given."
                "- You MUST tell the child AI that it is a child AI instance that has been tasked using the delegate_ai tool\n"
                "- You MUST tell the child AI that if it creates any files, it must inform you (the parent AI) about them\n"
                "- Never use this tool to try to access any tools you do not have access to (if you cannot do "
                "something, neither can a child AI)\n"
                "- You must use the session_id parameter to continue a previous conversation\n"
                "- You must generate the task_prompt and that can be very expensive if you need to provide a lot of "
                "context in it. If you need to provide something that is already in the filesystem, tell the "
                "delegated AI where to read it and do not provide the contents in the task_prompt. If the content is not "
                "already in the filesystem, you must provide it in the task_prompt.\n"
                "- By default (`wait` true) you are blocked until the child AIs you delegate to complete their turns, "
                "and their replies are returned as the tool results. You cannot work in parallel with them\n"
                "- With `wait` false the delegate operation returns at once with the session_id, and the child works in "
                "the background while you carry on. When it finishes its turn, its reply arrives as a message from it. "
                "If you have nothing else to do until then, end your turn: you will be woken when a child reports\n"
                "- A child can ask you a question by finishing its turn with it, or tell you something while it keeps "
                "working with the message_parent operation. Answer it, redirect it, or give it more work with the "
                "message operation and its session_id: a child that is working reads your message at its next step, "
                "and one that has finished carries on with it\n"
                "- If you are a child AI, use message_parent for something the AI that delegated to you needs to know "
                "before you finish, such as a decision that affects its other work. Do not use it for your final answer: "
                "finishing your turn sends that\n"
                "- If you are a child AI, other AIs may be working for the same parent at the same time. The teammates "
                "operation lists them with their tasks, and message_teammate sends one of them a message it reads at "
                "its next step, so you can agree an interface or hand over something it needs without going through "
                "your parent. Tell your parent about any decision that changes its plan\n"
                "- Never delegate a task where a child AIs lack of context may give poor results\n"
                "Returns: for delegate with `wait` true, the delegated AI's response to the task_prompt; otherwise a "
                "confirmation with the session_id; or an error message if the operation fails"
            ),
            additional_parameters=[
                AIToolParameter(
                    name="task_prompt",
                    type="string",
                    description="The complete prompt to send to the AI instance, including any context, "
                        "specialization instructions, format requirements, etc.",
                    required=False
                ),
                AIToolParameter(
                    name="session_id",
                    type="string",
                    description="Session ID of a previous delegated conversation: to continue it (delegate) or to send "
                        "it a message (message). Omit to start a new session.",
                    required=False
                ),
                AIToolParameter(
                    name="wait",
                    type="boolean",
                    description="Whether to wait for the child to finish its turn (true, the default) or let it work "
                        "in the background while you carry on (false)",
                    required=False
                ),
                AIToolParameter(
                    name="message",
                    type="string",
                    description="The message to send",
                    required=False
                ),
                AIToolParameter(
                    name="model",
                    type="string",
                    description="AI model to use for the delegated task",
                    required=False
                ),
                AIToolParameter(
                    name="provider",
                    type="string",
                    description="Provider to use for the delegated task. Required when the model name "
                        "is offered by more than one provider",
                    required=False
                ),
                AIToolParameter(
                    name="temperature",
                    type="number",
                    description="Temperature setting 0.0-1.0 for creativity vs precision",
                    required=False
                ),
                AIToolParameter(
                    name="reasoning_effort",
                    type="string",
                    description="Reasoning effort level for models that support it. "
                        f"One of: {', '.join(AIReasoningEffort.values())}. "
                        "Only valid for models with variable reasoning effort support.",
                    required=False
                )
            ]
        )

    def get_brief_description(self) -> str:
        """Get brief one-line description for system prompt."""
        return "Delegate tasks to specialized child AI instances for parallel or focused work, and message them."

    def get_operation_definitions(self) -> dict[str, AIToolOperationDefinition]:
        """Get operation definitions for this tool."""
        return {
            "delegate": AIToolOperationDefinition(
                name="delegate",
                handler=self._delegate,
                extract_context=None,
                allowed_parameters={
                    "task_prompt", "session_id", "wait", "model", "provider", "temperature", "reasoning_effort"
                },
                required_parameters={"task_prompt"},
                description="Delegate a task to a specialized child AI instance"
            ),
            "message": AIToolOperationDefinition(
                name="message",
                handler=self._message,
                extract_context=None,
                allowed_parameters={"session_id", "message"},
                required_parameters={"session_id", "message"},
                description="Send a message to a child AI you delegated to: one that is working reads it at its "
                    "next step, and one that has finished carries on with it in the background"
            ),
            "message_parent": AIToolOperationDefinition(
                name="message_parent",
                handler=self._message_parent,
                extract_context=None,
                allowed_parameters={"message"},
                required_parameters={"message"},
                description="Send a message to the AI that delegated your task to you, while you carry on working"
            ),
            "teammates": AIToolOperationDefinition(
                name="teammates",
                handler=self._teammates,
                extract_context=None,
                allowed_parameters=set(),
                required_parameters=set(),
                description="List the other AIs working for the AI that delegated your task to you, with their tasks"
            ),
            "message_teammate": AIToolOperationDefinition(
                name="message_teammate",
                handler=self._message_teammate,
                extract_context=None,
                allowed_parameters={"session_id", "message"},
                required_parameters={"session_id", "message"},
                description="Send a message to another AI working for the same parent as you, which it reads at its "
                    "next step"
            )
        }

    async def _delegate(
        self,
        tool_call: AIToolCall,
        requester_ref: AIConversation,
        request_authorization: AIToolAuthorizationCallback
    ) -> AIToolResult:
        """
        Delegate a task to a specialized child AI instance.

        Args:
            tool_call: Tool call containing task prompt and arguments
            requester_ref: The parent AIConversation making the request
            request_authorization: Callback for requesting user authorization

        Returns:
            AIToolResult with a continuation that resolves when the child finishes, or, for a
            delegation that does not wait, a confirmation that the child has started

        Raises:
            AIToolExecutionError: If operation fails
            AIToolAuthorizationDenied: If user denies authorization
        """
        arguments = tool_call.arguments
        task_prompt = self._get_required_str_value("task_prompt", arguments)
        session_id_arg = self._get_optional_str_value("session_id", arguments)
        wait = self._get_optional_bool_value("wait", arguments, default=True)
        model = self._get_optional_str_value("model", arguments)
        provider = self._get_optional_str_value("provider", arguments)
        temperature = arguments.get("temperature")
        reasoning_effort_arg = self._get_optional_str_value("reasoning_effort", arguments)

        # Resolve session_id
        session_path: str | None = None
        if session_id_arg:
            session_path = self._resolve_session_path(session_id_arg, requester_ref)
            if self._working_helper(session_path) is not None:
                raise AIToolExecutionError(
                    f"The delegated conversation {session_id_arg} is still working: use the message operation "
                    "to send it more instructions"
                )

        # Validate temperature
        if temperature is not None:
            if not isinstance(temperature, (int, float)):
                raise AIToolExecutionError("'temperature' must be a number")

            if not 0.0 <= temperature <= 1.0:
                raise AIToolExecutionError("'temperature' must be between 0.0 and 1.0")

        # Resolve model and provider
        reasoning = AIReasoningCapability.NO_REASONING
        reasoning_effort: str | None = None
        effective_model: str = ""
        effective_provider: str = ""

        if provider and not model:
            raise AIToolExecutionError("'provider' requires 'model' to also be specified")

        if model:
            ai_backends = self._ai_manager.get_backends()
            available_keys = list(AIConversationSettings.iter_models_by_backends(ai_backends))
            candidate_keys = [
                k for k in available_keys if AIConversationSettings.get_display_name(k[0], k[1]) == model
            ]
            if provider:
                candidate_keys = [k for k in candidate_keys if k[1] == provider]

            if not candidate_keys:
                available_display = [
                    AIConversationSettings.get_display_name(m, p) for (m, p) in available_keys
                ]
                raise AIToolExecutionError(
                    f"Model '{model}'"
                    + (f" with provider '{provider}'" if provider else "")
                    + f" is not available. Available models: {', '.join(available_display)}"
                )

            if len(candidate_keys) > 1:
                providers = [k[1] for k in candidate_keys]
                raise AIToolExecutionError(
                    f"Model '{model}' is available from multiple providers: {', '.join(providers)}. "
                    f"Specify the 'provider' parameter to disambiguate."
                )

            effective_model, effective_provider = candidate_keys[0]
            model_config = AIConversationSettings.MODELS.get(candidate_keys[0])
            if model_config:
                reasoning = model_config.reasoning_capabilities

        # Validate reasoning_effort
        if reasoning_effort_arg is not None:
            if not AIReasoningEffort.is_valid(reasoning_effort_arg):
                raise AIToolExecutionError(
                    f"'reasoning_effort' must be one of: {', '.join(AIReasoningEffort.values())}"
                )

            if not effective_model and hasattr(requester_ref, "conversation_settings"):
                ref_settings = requester_ref.conversation_settings()
                effective_model = ref_settings.model
                effective_provider = ref_settings.provider

            if effective_model and effective_provider:
                supported = AIConversationSettings.get_supported_reasoning_efforts(
                    effective_model, effective_provider
                )
                if supported and reasoning_effort_arg not in supported:
                    raise AIToolExecutionError(
                        f"Model '{effective_model}' does not support reasoning_effort '{reasoning_effort_arg}'. "
                        f"Supported efforts: {', '.join(supported)}"
                    )

            reasoning_effort = reasoning_effort_arg

        self._logger.info("AI delegation requested with task: %s", task_prompt[:100])

        # Request user authorization
        session_info = "continue an existing session" if session_path else "start a new session"
        model_info = f" using model '{model}'" + (f" ({provider})" if provider else "") \
            if model else " using the default model"

        temp_info = f" with temperature {temperature}" if temperature is not None else ""
        effort_info = f" with reasoning effort '{reasoning_effort}'" if reasoning_effort else ""
        wait_info = "" if wait else ", working in the background while the parent carries on"
        context = (
            f"The AI wants to delegate a task to a child AI instance.\n\n"
            f"Session: {session_info}{model_info}{temp_info}{effort_info}{wait_info}\n\n"
            f"Task prompt:\n{task_prompt[:500]}{'...' if len(task_prompt) > 500 else ''}"
        )

        authorized = await request_authorization(
            "delegate_ai", arguments, context, None, False, AIToolApprovalKind.STANDARD
        )
        if not authorized:
            raise AIToolAuthorizationDenied("User denied permission to delegate AI task")

        # Fall back to parent model/provider if not specified
        parent_ai_conversation: AIConversation = requester_ref
        if not effective_model:
            ref_settings = parent_ai_conversation.conversation_settings()
            effective_model = ref_settings.model
            effective_provider = ref_settings.provider

        # Fall back to default temperature if not specified
        if temperature is None:
            temperature = self._get_default_temperature()

        try:
            return await self._run_delegation(
                tool_call, parent_ai_conversation, task_prompt, session_path,
                effective_model, effective_provider,
                temperature, reasoning, reasoning_effort, wait
            )

        except (AIToolExecutionError, AIToolAuthorizationDenied):
            raise

        except Exception as e:
            self._logger.error("Unexpected error in AI delegation: %s", str(e), exc_info=True)
            raise AIToolExecutionError(f"AI delegation failed: {str(e)}") from e

    async def _message(
        self,
        tool_call: AIToolCall,
        requester_ref: AIConversation,
        _request_authorization: AIToolAuthorizationCallback
    ) -> AIToolResult:
        """
        Send a message to a conversation the requester delegated to.

        A child that is working reads the message at its next step.  One that has finished
        its turn is resumed with it in the background, and its reply arrives as a message.
        Neither needs the user's approval: the delegation was approved, and anything the
        child then does with its tools asks as it always does.

        Args:
            tool_call: Tool call containing the session_id and the message
            requester_ref: The conversation sending the message
            _request_authorization: Unused, as a message needs no approval

        Returns:
            AIToolResult confirming the message was sent

        Raises:
            AIToolExecutionError: If the session is not one the requester delegated to
        """
        arguments = tool_call.arguments
        session_id_arg = self._get_required_str_value("session_id", arguments)
        text = self._get_required_str_value("message", arguments)
        session_path = self._resolve_session_path(session_id_arg, requester_ref)
        content = f"Message from the AI that delegated your task to you:\n\n{text}"

        helper = self._working_helper(session_path)
        if helper is not None:
            await helper.child.submit_message(self._display_name(requester_ref), content, interrupts=False)
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO,
                f"AI sent a message to a delegated AI\nsession ID: {helper.session_id}\nmessage: '{text[:50]}...'",
                context=self._mindspace.conversation_log_context(requester_ref)
            )
            return AIToolResult(
                id=tool_call.id,
                name="delegate_ai",
                content=f"Message sent to {helper.session_id}, which is working and will read it at its next step"
            )

        settings = requester_ref.conversation_settings()
        return await self._run_delegation(
            tool_call, requester_ref, content, session_path, settings.model, settings.provider,
            self._get_default_temperature(), AIReasoningCapability.NO_REASONING, None, False
        )

    async def _message_parent(
        self,
        tool_call: AIToolCall,
        requester_ref: AIConversation,
        _request_authorization: AIToolAuthorizationCallback
    ) -> AIToolResult:
        """
        Send a message from a working child to the conversation that delegated its task.

        Args:
            tool_call: Tool call containing the message
            requester_ref: The child conversation sending the message
            _request_authorization: Unused, as a message needs no approval

        Returns:
            AIToolResult confirming the message was sent

        Raises:
            AIToolExecutionError: If the requester is not working on a delegated task, or the
                conversation that delegated it is no longer open
        """
        text = self._get_required_str_value("message", tool_call.arguments)
        helper = next((h for h in self._helpers.values() if h.child is requester_ref), None)
        if helper is None:
            raise AIToolExecutionError("This conversation is not working on a task delegated to it, so it has no parent")

        if helper.parent.is_closed():
            raise AIToolExecutionError("The AI that delegated your task has been closed")

        await helper.parent.submit_message(
            self._display_name(helper.child),
            f"Message from delegated AI {helper.session_id}, which is still working:\n\n{text}",
            interrupts=False
        )
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Delegated AI sent a message to its parent\nsession ID: {helper.session_id}\nmessage: '{text[:50]}...'",
            context=self._mindspace.conversation_log_context(helper.parent)
        )
        return AIToolResult(
            id=tool_call.id,
            name="delegate_ai",
            content="Message sent: the AI that delegated your task to you will read it at its next step"
        )

    def _requesting_helper(self, requester_ref: AIConversation) -> _Helper:
        """
        Return the delegated task a conversation is working on.

        Raises:
            AIToolExecutionError: If the conversation is not working on a delegated task
        """
        helper = next((h for h in self._helpers.values() if h.child is requester_ref), None)
        if helper is None:
            raise AIToolExecutionError("This conversation is not working on a task delegated to it, so it has no team")

        return helper

    def _teammates_of(self, helper: _Helper) -> list[_Helper]:
        """Return the other conversations working on tasks delegated by the same parent."""
        return [h for h in self._helpers.values() if h.parent is helper.parent and h is not helper]

    async def _teammates(
        self,
        tool_call: AIToolCall,
        requester_ref: AIConversation,
        _request_authorization: AIToolAuthorizationCallback
    ) -> AIToolResult:
        """
        List the other conversations working for the requester's parent, with their tasks.

        Args:
            tool_call: The tool call
            requester_ref: The delegated conversation asking
            _request_authorization: Unused, as listing needs no approval

        Returns:
            AIToolResult with one line for each teammate, or saying there are none

        Raises:
            AIToolExecutionError: If the requester is not working on a delegated task
        """
        teammates = self._teammates_of(self._requesting_helper(requester_ref))
        content = "\n".join(
            f"session_id: {h.session_id}, task: {h.task}" for h in teammates
        ) or "No other AI is working for the AI that delegated your task to you right now"
        return AIToolResult(id=tool_call.id, name="delegate_ai", content=content)

    async def _message_teammate(
        self,
        tool_call: AIToolCall,
        requester_ref: AIConversation,
        _request_authorization: AIToolAuthorizationCallback
    ) -> AIToolResult:
        """
        Send a message from one delegated conversation to another working for the same parent.

        Neither asks the user, as with messages between a parent and its children: each acts
        only through its own tools, which ask as they always do.

        Args:
            tool_call: Tool call containing the teammate's session_id and the message
            requester_ref: The delegated conversation sending the message
            _request_authorization: Unused, as a message needs no approval

        Returns:
            AIToolResult confirming the message was sent

        Raises:
            AIToolExecutionError: If the requester is not working on a delegated task, or the
                session named is not a teammate that is working
        """
        sender = self._requesting_helper(requester_ref)
        session_id = os.path.normpath(self._get_required_str_value("session_id", tool_call.arguments))
        text = self._get_required_str_value("message", tool_call.arguments)
        target = next(
            (h for h in self._teammates_of(sender) if os.path.normpath(h.session_id) == session_id), None
        )
        if target is None:
            raise AIToolExecutionError(
                f"{session_id} is not another AI working for your parent right now: use the teammates operation to "
                "see who is, or message_parent to reach the AI that delegated your task"
            )

        await target.child.submit_message(
            self._display_name(sender.child),
            f"Message from {sender.session_id}, another delegated AI working for the same parent as you:\n\n{text}",
            interrupts=False
        )
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Delegated AI sent a message to a teammate\nfrom: {sender.session_id}\nto: {target.session_id}\n"
            f"message: '{text[:50]}...'",
            context=self._mindspace.conversation_log_context(sender.parent)
        )
        return AIToolResult(
            id=tool_call.id,
            name="delegate_ai",
            content=f"Message sent: {target.session_id} will read it at its next step"
        )

    @staticmethod
    def _task_line(task_prompt: str) -> str:
        """Return the first line of a task's brief, shortened, to say what the task is."""
        line = next((part.strip() for part in task_prompt.splitlines() if part.strip()), "")
        return line if len(line) <= 160 else f"{line[:159].rstrip()}…"

    async def _run_delegation(
        self,
        tool_call: AIToolCall,
        parent_ai_conversation: AIConversation,
        task_prompt: str,
        session_path: str | None,
        model: str,
        provider: str,
        temperature: float | None,
        reasoning_capability: AIReasoningCapability,
        reasoning_effort: str | None,
        wait: bool
    ) -> AIToolResult:
        """
        Create the child conversation, notify the listener, and submit the prompt.

        Args:
            tool_call: The originating tool call
            parent_ai_conversation: The parent AIConversation
            task_prompt: Prompt to send to the child
            session_path: Absolute path to an existing transcript to resume, or None for a fresh session
            model: Model name to use
            provider: Provider name to use
            temperature: Temperature setting (None to use model default)
            reasoning_capability: Reasoning capability for the model
            reasoning_effort: Reasoning effort level (None for model default)
            wait: Whether the parent waits for the child's turn to end

        Returns:
            AIToolResult with a continuation task if the parent waits, or a confirmation that
            the child has started if it does not

        Raises:
            AIToolExecutionError: If conversation setup fails
        """
        child_settings = AIConversationSettings(
            model=model,
            provider=provider,
            temperature=temperature if AIConversationSettings.supports_temperature(
                model, provider, reasoning_effort
            ) else None,
            reasoning=reasoning_capability,
            reasoning_effort=reasoning_effort,
        )

        child_ai_conversation = AIConversation()
        child_ai_conversation.update_conversation_settings(child_settings)

        # Establish parent/child relationship in the transcript metadata
        self._set_child_parent_metadata(child_ai_conversation, parent_ai_conversation, tool_call)

        # Generate the transcript path and wrap in a persistent conversation.
        # For a resumed session we use the existing path; for a new session we generate one.
        if session_path:
            transcript_path = session_path

        else:
            transcript_path = self._new_conversation_path()

        ai_transcript_conversation = AITranscriptConversation(transcript_path, child_ai_conversation)

        relative_session_id = self._mindspace.get_mindspace_relative_path(transcript_path) or transcript_path

        # Notify the listener synchronously so it can attach display callbacks
        # before we submit the prompt (and events start firing).
        self._open_conversation_context(
            ai_transcript_conversation,
            relative_session_id,
            parent_ai_conversation
        )

        helper = _Helper(
            child=child_ai_conversation,
            transcript=ai_transcript_conversation,
            parent=parent_ai_conversation,
            session_id=relative_session_id,
            task=self._task_line(task_prompt)
        )
        self._helpers[relative_session_id] = helper

        # Listen before submitting, so the end of the turn cannot be missed.
        turn_end = self._turn_end(child_ai_conversation)

        # Now submit the prompt
        await child_ai_conversation.submit_message(self._display_name(parent_ai_conversation), task_prompt)

        session_info = "resuming session" if session_path else "new session"
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"AI delegated task ({session_info})\nsession ID: {relative_session_id}\n"
            f"prompt: '{task_prompt[:50]}...'",
            context=self._mindspace.conversation_log_context(parent_ai_conversation)
        )

        if not wait:
            helper.watcher = asyncio.create_task(self._report_when_done(helper, turn_end))
            self._watchers.add(helper.watcher)
            helper.watcher.add_done_callback(self._watchers.discard)
            return AIToolResult(
                id=tool_call.id,
                name="delegate_ai",
                content=f"Delegated task to AI ({session_info}), session_id: {relative_session_id}. It is working "
                    "in the background: its reply will arrive as a message from it when it finishes its turn"
            )

        continuation_task = asyncio.create_task(self._wait_for_completion(helper, turn_end, tool_call))
        helper.watcher = continuation_task

        return AIToolResult(
            id=tool_call.id,
            name="delegate_ai",
            content=f"Delegated task to AI ({session_info}), session_id: {relative_session_id}",
            continuation=continuation_task
        )

    def _turn_end(self, child_ai_conversation: AIConversation) -> asyncio.Future[None]:
        """
        Return a future that resolves when the child's turn ends.

        A turn that is about to carry on with a message queued for it has not ended, and
        nor has one that failed and will be retried.  The callbacks are removed once the
        future is done, which happens after the event that resolved it has been handled.

        Args:
            child_ai_conversation: The child AIConversation

        Returns:
            Future resolved when the turn ends
        """
        turn_end: asyncio.Future[None] = asyncio.get_running_loop().create_future()

        async def on_completed() -> None:
            if not turn_end.done() and not child_ai_conversation.has_queued_messages():
                turn_end.set_result(None)

        async def on_error(retries_exhausted: bool, _message: Any) -> None:
            if retries_exhausted and not turn_end.done():
                turn_end.set_result(None)

        child_ai_conversation.register_callback(AIConversationEvent.COMPLETED, on_completed)
        child_ai_conversation.register_callback(AIConversationEvent.ERROR, on_error)

        def stop_listening(_future: asyncio.Future[None]) -> None:
            child_ai_conversation.unregister_callback(AIConversationEvent.COMPLETED, on_completed)
            child_ai_conversation.unregister_callback(AIConversationEvent.ERROR, on_error)

        turn_end.add_done_callback(stop_listening)
        return turn_end

    async def _wait_for_completion(
        self,
        helper: _Helper,
        turn_end: asyncio.Future[None],
        tool_call: AIToolCall
    ) -> AIToolResult:
        """
        Wait for the child conversation to finish and return the formatted result.

        Args:
            helper: The child at work and the conversation that delegated to it
            turn_end: Future resolved when the child's turn ends
            tool_call: The originating tool call

        Returns:
            AIToolResult containing the child's final response or error information
        """
        await turn_end
        self._finish(helper)

        response_content, error_msg, usage_info = self._turn_outcome(helper)
        if error_msg:
            return AIToolResult(
                id=tool_call.id,
                name="delegate_ai",
                content="",
                error=f"Delegated AI task failed, session_id: {helper.session_id}: error: {error_msg}",
                context="text"
            )

        result_object = {
            "session_id": helper.session_id,
            "status": "completed",
            "response": response_content,
            "usage": usage_info
        }

        return AIToolResult(
            id=tool_call.id,
            name="delegate_ai",
            content=json.dumps(result_object, indent=2),
            context="json"
        )

    async def _report_when_done(self, helper: _Helper, turn_end: asyncio.Future[None]) -> None:
        """
        Wait for a child working in the background to finish its turn, and send its reply to its parent.

        Args:
            helper: The child at work and the conversation that delegated to it
            turn_end: Future resolved when the child's turn ends
        """
        await turn_end
        self._finish(helper)

        response_content, error_msg, _usage = self._turn_outcome(helper)
        if error_msg:
            report = (
                f"Delegated AI {helper.session_id} stopped without finishing: {error_msg}\n\n"
                "Send it a message to have it try again, or carry on without it."
            )

        else:
            report = (
                f"Delegated AI {helper.session_id} has finished its turn. Its reply:\n\n{response_content}\n\n"
                "To answer it or give it more work, use the delegate_ai tool's message operation with this session_id."
            )

        if helper.parent.is_closed():
            self._mindspace.add_interaction(
                MindspaceLogLevel.WARN,
                f"Delegated AI could not report back: the AI that delegated to it has been closed\n"
                f"session ID: {helper.session_id}",
                context=self._mindspace.conversation_log_context(helper.parent)
            )
            return

        try:
            await helper.parent.submit_message(self._display_name(helper.child), report, interrupts=False)

        except Exception:
            self._logger.exception("Could not deliver the report of delegated AI %s", helper.session_id)

    def _finish(self, helper: _Helper) -> None:
        """
        Forget a child whose turn has ended and close its tab.

        Args:
            helper: The child whose turn ended
        """
        if self._helpers.get(helper.session_id) is helper:
            del self._helpers[helper.session_id]

        # Notify the listener that this session is done
        self._close_conversation_context(helper.session_id)

    def _turn_outcome(self, helper: _Helper) -> tuple[str, str, dict | None]:
        """
        Return what a child's finished turn produced, recording it in the mindspace log.

        Args:
            helper: The child whose turn ended

        Returns:
            The child's reply, an error message ("" if it succeeded), and its token usage
        """
        # Build the result from the child's message history
        messages = helper.child.get_conversation_history().get_messages()
        last_message = messages[-1] if messages else None

        error_msg = ""
        if not last_message or not last_message.completed:
            error_msg = "AI response was terminated early" if last_message else "No messages in conversation"

        elif last_message.source == AIMessageSource.SYSTEM:
            error_msg = last_message.content

        if error_msg or last_message is None:
            self._logger.warning("Delegated AI task failed: %s", error_msg)
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO,
                f"Delegated AI task failed\nsession ID: {helper.session_id}\nerror: {error_msg}",
                context=self._mindspace.conversation_log_context(helper.parent)
            )
            return "", error_msg, None

        response_content = last_message.content
        usage_info = last_message.usage.to_dict() if last_message.usage else None

        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Delegated AI task completed\nsession ID: {helper.session_id}\n"
            f"response: {response_content[:50]}...",
            context=self._mindspace.conversation_log_context(helper.parent)
        )
        return response_content, "", usage_info

    def _working_helper(self, session_path: str) -> _Helper | None:
        """
        Return the child at work in a session, if its turn is under way and it has not been closed.

        A child whose tab was closed is forgotten, so the session can be resumed afresh.

        Args:
            session_path: Absolute path to the child's transcript
        """
        session_id = self._mindspace.get_mindspace_relative_path(session_path) or session_path
        helper = self._helpers.get(session_id)
        if helper is None:
            return None

        if helper.child.is_closed():
            del self._helpers[session_id]
            if helper.watcher is not None:
                helper.watcher.cancel()

            return None

        return helper

    @staticmethod
    def _display_name(conversation: AIConversation) -> str:
        """Return the display name of the model a conversation runs on, to name it as a message's sender."""
        settings = conversation.conversation_settings()
        return AIConversationSettings.get_display_name(settings.model, settings.provider)

    def _set_child_parent_metadata(
        self,
        child_ai_conversation: AIConversation,
        parent_ai_conversation: AIConversation,
        tool_call: AIToolCall
    ) -> None:
        """
        Record the parent/child relationship on the child conversation history.

        Finds the parent ai_response message that contains the triggering tool
        call, then sets its ID and the tool call ID on the child history so the
        relationship is written to the transcript on the child's first message.

        Args:
            child_ai_conversation: The child AIConversation to update
            parent_ai_conversation: The parent AIConversation making the delegation
            tool_call: The tool call that triggered this delegation
        """
        parent_message_id = None
        for message in parent_ai_conversation.get_conversation_history().get_messages():
            if message.tool_calls:
                for tc in message.tool_calls:
                    if tc.id == tool_call.id:
                        parent_message_id = message.id
                        break

            if parent_message_id:
                break

        if parent_message_id is None:
            self._logger.warning(
                "Could not find parent message for tool_call_id %s", tool_call.id
            )
            return

        child_ai_conversation.get_conversation_history().set_parent(
            AIConversationParent(message_id=parent_message_id, tool_call_id=tool_call.id)
        )

    def _resolve_session_path(self, session_id: str, requester_ref: AIConversation) -> str:
        """
        Validate a mindspace-relative session_id and return its absolute path.

        Args:
            session_id: Mindspace-relative path to an existing transcript file.
            requester_ref: The parent AIConversation making the request.

        Returns:
            Absolute path to the transcript file.

        Raises:
            AIToolExecutionError: If the session_id is invalid, attempts path traversal,
                does not refer to an existing file within the mindspace, or refers to a
                conversation that was not delegated by the requesting conversation.
        """
        if not session_id:
            raise AIToolExecutionError("session_id must not be empty")

        if session_id.startswith("/") or session_id.startswith(os.sep):
            session_id = session_id[1:]

        normalized = os.path.normpath(session_id)
        if normalized.startswith(".."):
            raise AIToolExecutionError(f"session_id attempts path traversal: {session_id}")

        abs_path = self._mindspace.get_absolute_path(normalized)
        relative = self._mindspace.get_mindspace_relative_path(abs_path)
        if relative is None:
            raise AIToolExecutionError(f"session_id is outside mindspace boundaries: {session_id}")

        if not os.path.isfile(abs_path):
            raise AIToolExecutionError(f"session_id does not refer to an existing file: {session_id}")

        if not self._is_delegated_by(abs_path, requester_ref):
            raise AIToolExecutionError(
                f"session_id refers to a conversation that was not delegated by this conversation: {session_id}"
            )

        return abs_path

    def _is_delegated_by(self, session_path: str, requester_ref: AIConversation) -> bool:
        """
        Check whether a conversation was delegated by the requesting conversation.

        Resolves the delegation parents of the target conversation from the
        mindspace conversation DAG and reports whether the requester is one of
        them.  Fails closed: a requester with no conversation identity, or a
        target with no resolvable parent, is not considered delegated.

        Args:
            session_path: Absolute path to the target transcript file.
            requester_ref: The parent AIConversation making the request.

        Returns:
            True if the target was delegated by the requester, False otherwise.
        """
        requester_id = requester_ref.conversation_id()
        if not requester_id:
            return False

        conversations_dir = self._mindspace.get_absolute_path(
            self._mindspace.conversations_rel_path()
        )
        dag = ConversationDag(conversations_dir)

        requester_norm = os.path.normpath(requester_id)
        parent_paths = dag.get_parent_paths(session_path)
        return any(os.path.normpath(parent) == requester_norm for parent in parent_paths)

    def _new_conversation_path(self) -> str:
        """
        Generate a unique absolute path for a new child conversation transcript.

        Returns:
            Absolute path for the new transcript file.
        """
        timestamp = datetime.now(timezone.utc)
        title = "dAI-" + timestamp.strftime("%Y-%m-%d-%H-%M-%S-%f")[:23]
        filename = os.path.join(self._mindspace.conversations_rel_path(), f"{title}.conv")
        self._mindspace.ensure_mindspace_dir(self._mindspace.conversations_rel_path())
        return self._mindspace.get_absolute_path(filename)

    def _get_default_temperature(self) -> float | None:
        """
        Return the default temperature from the current mindspace settings.

        Returns:
            Temperature value, or None if no mindspace settings are available.
        """
        settings = self._mindspace.settings()
        return settings.temperature if settings is not None else None

    def _open_conversation_context(
        self,
        child_transcript: AITranscriptConversation,
        session_id: str,
        parent_conversation: AIConversation
    ) -> None:
        """
        Open a context for the child conversation and record its context_id.

        Args:
            child_transcript: The child transcript conversation.
            session_id: Mindspace-relative session identifier.
            parent_conversation: The parent AIConversation.
        """
        parent_context_id: str | None = None
        for info in self._mindspace.contexts().list_all():
            model = self._mindspace.contexts().get_model(info.context_id, ConversationContext)
            if model is not None and model.ai_transcript_conversation().inner_conversation() is parent_conversation:
                parent_context_id = info.context_id
                break

        try:
            title = os.path.splitext(os.path.basename(child_transcript.path()))[0]
            context_id = self._mindspace.contexts().open(
                context_type="conversation",
                path=child_transcript.path(),
                title=title,
                initial_model=child_transcript,
                requester_id=parent_context_id or parent_conversation.conversation_id(),
            )
            self._context_ids[session_id] = context_id

        except Exception:
            pass

    def _close_conversation_context(self, session_id: str) -> None:
        """
        Close the context opened for a completed child conversation.

        Args:
            session_id: Mindspace-relative session identifier.
        """
        context_id = self._context_ids.pop(session_id, None)
        if context_id:
            self._mindspace.contexts().close(context_id)
