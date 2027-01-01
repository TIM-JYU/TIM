import type {IAnswerBrowserSettings} from "tim/plugin/attributes";
import * as t from "io-ts";
import type {ITemplateButton} from "../../../../modules/cs/js/csPlugin";

export type MeetingDateEntry = [string, string, string];

export interface ITimeLeftSettings {
    low_time_threshold: number;
    low_time_glow_period: number;
    low_time_glow_duration: number;
    sync_interval_deviation: number;
    sync_interval: number;
    low_time_sync_interval: number;
    low_time_sync_deviation: number;
}

export interface ILoginHideSettings {
    hakaLogin?: boolean;
    emailLogin?: boolean;
    signup?: boolean;
    passwordRecovery?: boolean;
}

export interface ILoginSettings {
    hide?: ILoginHideSettings;
}

/**
 * Edit button definitions for chat functionality
 * text: text for button
 * action: button handler name
 * deleteText: text to replace chat paragraph content for delete button
 * place: where add_below puts the new block: "below" (the default) is right
 *   after the message, "level_last" after all the replies to the message
 * level_class: the start of the class that tells the level of a reply when a
 *   number is added to it, by default chatReply
 * classes: classes that add_below adds to the new block, separated by spaces
 * remove_minutes: how long an own message without replies is deleted without
 *   a mark, by default 5. 0: a mark is always left, -1: there is no limit.
 */
export const EditButton = t.intersection([
    t.type({
        text: t.string,
        action: t.string,
    }),
    t.partial({
        deleteText: t.string,
        place: t.string,
        level_class: t.string,
        classes: t.string,
        remove_minutes: t.number,
    }),
]);

export interface IEditButton extends t.TypeOf<typeof EditButton> {}

export interface IDocSettings {
    show_velps?: boolean;
    show_task_summary?: boolean;
    force_velps?: boolean;
    autocounters?: Record<string, string>;
    custom_stamp_model?: string;
    course_main?: string;
    form_mode?: boolean;
    hideBrowser?: boolean;
    login?: ILoginSettings;
    timeLeft?: ITimeLeftSettings;
    saveTeacher?: boolean;
    show_scoreboard?: boolean;
    exam_mode?: string;
    sidemenu_initial_state?: string;
    displayViewInitialState?: boolean;
    cache?: boolean;
    peer_review?: boolean;
    peer_review_start?: string;
    peer_review_stop?: string;
    peer_review_allow_invalid?: boolean;
    max_uncollapsed_toc_items?: number;
    description?: string;
    translator?: string;
    sync_answerbrowsers?: boolean;
    answerBrowser?: IAnswerBrowserSettings;
    buttons?: string;
    mdButtons?: ITemplateButton[];
    lazyAnswers?: boolean;
    parAuthorOnlyEdit?: boolean | string | string[];
    pollDocumentViewInfo?: number;
    pollDocumentViewInfoJitter?: number;
    redirectAnonymousNoRight?: string;
    disable_answer?: string;
    nonAnswerAnnotationsDisabled?: string;
    showFullLanguageNames?: boolean;
    edit_buttons?: IEditButton[];
}

export interface ISlideDocSettings extends IDocSettings {
    slide_revealjs_options?: Record<string, string>;
}
