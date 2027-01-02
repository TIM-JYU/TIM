import type {OnDestroy, OnInit} from "@angular/core";
import {
    Component,
    EventEmitter,
    Input,
    Output,
    TemplateRef,
} from "@angular/core";
import {AlertSeverity} from "tim/ui/formErrorMessage";

@Component({
    selector: "bootstrap-panel",
    template: `
        <ng-template #heading>
            <ng-container *ngIf="title">{{ title }}</ng-container>
            <ng-container *ngIf="titleTemplate">
                <ng-container *ngTemplateOutlet="titleTemplate"></ng-container>
            </ng-container>
            <a *ngIf="showClose">
                <tim-close-button (click)="close()"></tim-close-button>
            </a>
            <span class="headerlink" *ngIf="showHeadingAnchors && anchorId">
                <a href="#{{ anchorId }}" title="Permanent link to paragraph" class="">
                    <span class="header-anchor">#</span>
                </a>
            </span>
        </ng-template>
        <ng-template #body>
            <div class="panel-body">
                <ng-content></ng-content>
            </div>
        </ng-template>
        <details *ngIf="collapsible; else always" class="panel panel-{{ severity ? severity : 'default' }}"
                 [hidden]="show === false" [open]="open" (toggle)="onToggle($event)">
            <summary class="panel-heading" [attr.id]="anchorId">
                <ng-container *ngTemplateOutlet="heading"></ng-container>
            </summary>
            <ng-container *ngTemplateOutlet="body"></ng-container>
        </details>
        <ng-template #always>
            <div class="panel panel-{{ severity ? severity : 'default' }}" [hidden]="show === false">
                <div class="panel-heading" [attr.id]="anchorId">
                    <ng-container *ngTemplateOutlet="heading"></ng-container>
                </div>
                <ng-container *ngTemplateOutlet="body"></ng-container>
            </div>
        </ng-template>
    `,
    styles: [
        `
        /* The marker of HTML5 tells that the panel opens and closes;
           Bootstrap's display: block would hide it. */
        summary {
            display: list-item;
            list-style: inside disclosure-closed;
            cursor: pointer;
        }
        summary:hover {
            text-decoration: underline;
        }
        details[open] > summary {
            list-style-type: disclosure-open;
        }
        `,
    ],
})
export class BootstrapPanelComponent implements OnInit, OnDestroy {
    @Input() severity?: AlertSeverity;
    @Output() closed = new EventEmitter<void>();
    @Input() show?: boolean;
    @Input() showClose?: boolean;
    @Input() title?: string;
    @Input() titleTemplate?: TemplateRef<unknown>;
    @Input() anchorId?: string;
    @Input() showHeadingAnchors?: boolean = false;
    /** Whether the panel opens and closes from its heading. */
    @Input() collapsible = false;
    /** Whether a collapsible panel is open. */
    @Input() open = false;
    @Output() openChange = new EventEmitter<boolean>();

    ngOnInit() {
        this.openOnHash();
        window.addEventListener("hashchange", this.openOnHash);
    }

    ngOnDestroy() {
        window.removeEventListener("hashchange", this.openOnHash);
    }

    /** Open the panel when the address has a link to it. */
    private openOnHash = () => {
        if (this.anchorId && location.hash === `#${this.anchorId}`) {
            this.open = true;
        }
    };

    /**
     * Keep the state of the panel and tell it to the parent.
     *
     * @param event Toggle event of the panel.
     */
    onToggle(event: Event) {
        this.open = (event.target as HTMLDetailsElement).open;
        this.openChange.emit(this.open);
    }

    close() {
        this.show = false;
        this.closed.emit();
    }
}

@Component({
    selector: "bootstrap-form-panel",
    template: `
        <bootstrap-panel [severity]="severity" [show]="show" [showClose]="showClose" [title]="title"
                         [titleTemplate]="titleTemplate" (closed)="closed.emit($event)" [anchorId]="anchorId"
                         [showHeadingAnchors]="showHeadingAnchors" [collapsible]="collapsible"
                         [open]="open" (openChange)="openChange.emit($event)">
            <form>
                <fieldset [disabled]="disabled">
                    <ng-content></ng-content>
                </fieldset>
            </form>
        </bootstrap-panel>
    `,
    styles: [` :host { display: block; } `],
})
export class BootstrapFormPanelComponent {
    @Input() disabled: boolean = false;
    @Input() severity?: AlertSeverity;
    @Output() closed = new EventEmitter<void>();
    @Input() show?: boolean;
    @Input() showClose?: boolean;
    @Input() title?: string;
    @Input() titleTemplate?: TemplateRef<unknown>;
    @Input() anchorId?: string;
    @Input() showHeadingAnchors?: boolean = false;
    @Input() collapsible = false;
    @Input() open = false;
    @Output() openChange = new EventEmitter<boolean>();
}
