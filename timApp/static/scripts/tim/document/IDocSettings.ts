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
 * A button that is shown in the blocks that have a class, such as the messages
 * of a chat.
 * action: add_below, edit or delete
 * text: the text of the button, by default the usual one for the action
 * deleteText: the text that is left of a deleted block
 * remove_minutes: how long an own block without replies is deleted without
 *   a mark, by default 5. 0: a mark is always left, -1: there is no limit.
 * place: where add_below puts the new block: "below" (the default) is right
 *   after the block, "level_last" after all the replies to the block
 * level_class: the start of the class that tells the level of a reply when a
 *   number is added to it, by default the class of the blocks and Reply
 * classes: classes that add_below adds to the new block, separated by spaces
 */
export const EditButton = t.intersection([
    t.type({
        action: t.string,
    }),
    t.partial({
        text: t.string,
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
    edit_buttons?: Record<string, IEditButton[] | "default">; // by the class of the blocks
}

export interface ISlideDocSettings extends IDocSettings {
    slide_revealjs_options?: Record<string, string>;
}
