import type {OnChanges, OnInit} from "@angular/core";
import {Component, EventEmitter, Input, Output} from "@angular/core";
import type {TableCellData} from "tim/plugin/quantumcircuit/active-gate";
import {
    CircuitActiveGateInfo,
    ActiveGateInfo,
} from "tim/plugin/quantumcircuit/active-gate";

@Component({
    selector: "tim-quantum-toolbox",
    template: `
        <div class="toolbox" [class.toolbox-static-height]="isToolboxStaticHeight">
            <div class="gate-info" *ngIf="activeGateInfo && !activeGateInfo.hide">
                <div class="gate-info-header">
                    <div>{{activeGateInfo.description}}</div>
                    <div *ngIf="showEditableInfo" class="text-info gate-editable-message">
                        <span class="glyphicon glyphicon-info-sign" aria-hidden="true"></span>
                        <ng-container i18n>This gate can't be edited</ng-container>
                        
                    </div>

                    <button i18n-title title="hide" type="button" class="btn btn-default btn-sm" (click)="handleClose()">
                        <span class="glyphicon glyphicon-remove"></span>
                    </button>
                </div>
                <hr>
                <ng-container i18n>Matrix</ng-container>:
                <table>
                    <tbody>
                    <tr *ngFor="let row of matrixTable">
                        <td [attr.title]="value.long" *ngFor="let value of row">{{value.rounded}}</td>
                    </tr>
                    </tbody>
                </table>
                <p *ngIf="qubitString"><ng-container i18n>Qubit</ng-container>: {{qubitString}}</p>
                <p *ngIf="timeString"><ng-container i18n>Time</ng-container>: {{timeString}}</p>
                <p *ngIf="controlsString" class="controls">
                    <ng-container i18n>Controls</ng-container>:
                    {{controlsString}}
                </p>
                
                <p *ngIf="antiControlsString" class="anti-controls">
                    <ng-container i18n>Anti-controls</ng-container>:
                    {{antiControlsString}}
                </p>

                <p *ngIf="swapString">
                    Swap:
                    {{swapString}}
                </p>
            </div>

            <a *ngIf="showHelp" href="/view/tim/ohjeita/kvanttisimulaattori"
               target="_blank">
                <span class="glyphicon glyphicon-question-sign help-icon" i18n-title title="Instructions"></span>
            </a>

        </div>
    `,
    styleUrls: ["./quantum-toolbox.component.scss"],
})
export class QuantumToolboxComponent implements OnInit, OnChanges {
    @Input()
    activeGateInfo?: ActiveGateInfo;

    @Input()
    isToolboxStaticHeight: boolean = true;

    @Input()
    showHelp: boolean = true;

    matrixTable: TableCellData[][] = [];
    controlsString: string = "";
    antiControlsString: string = "";
    swapString: string = "";

    qubitString: string = "";
    timeString: string = "";

    showEditableInfo: boolean = false;

    @Output()
    close = new EventEmitter<void>();

    constructor() {}

    ngOnInit(): void {}

    ngOnChanges(): void {
        if (!this.activeGateInfo) {
            return;
        }
        this.matrixTable = this.activeGateInfo.formatMatrixAsTable();
        if (this.activeGateInfo instanceof CircuitActiveGateInfo) {
            this.controlsString = this.activeGateInfo.formatControlsAsString();
            this.antiControlsString =
                this.activeGateInfo.formatAntiControlsAsString();
            this.swapString = this.activeGateInfo.formatSwapAsString();

            this.qubitString = this.activeGateInfo.formatQubitAsString();
            this.timeString = this.activeGateInfo.formatTimeAsString();
            this.showEditableInfo = !this.activeGateInfo.editable;
        } else {
            this.controlsString = "";
            this.antiControlsString = "";
            this.swapString = "";
            this.qubitString = "";
            this.timeString = "";
        }
    }

    handleClose() {
        this.close.emit();
    }
}
