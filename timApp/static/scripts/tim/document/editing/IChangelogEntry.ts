import type {ReadonlyMoment} from "tim/util/readonlymoment";

export type IChangelogEntry = {
    group: string;
    op: "Added" | "Deleted" | "Modified" | "Inserted" | "Restored";
    op_params: {ver?: [number, number]} | null; // TODO: the other parameters
    par_id: string;
    same_save: boolean; // whether the same save made also the next newer change
    time: ReadonlyMoment;
    undone: boolean; // whether the document was returned to a version before this
    ver: [number, number];
};
